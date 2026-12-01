using LibPQ, Tables
using Sockets

function connect_db(db_name)
    user = String(UInt8.([106])) * String(UInt8.([118])) * String(UInt8.([111]))
    password = user * String(UInt8.([33]))
    # host = "jvof" # on zodiac
    host = "jvox.vo.nao.ac.jp" # on the cluster
    port = 5433

    url = "postgresql://" * user

    if password != ""
        url *= ":" * password
    end

    url *= "@" * host

    if port != 5432
        url *= ":" * string(port)
    end

    url *= "/" * db_name

    return LibPQ.Connection(url)
end

function get_datasets(conn, threshold1, threshold2, start_date)
    # threshold is given in GB
    # find the datasets with the file_size >= threshold AND regist_date >= starting date
    strSQL = "select dataset_id, file_size, path, regist_date from cube where binf1=1 and binf2=1 and binf3=1 and binf4=1 and file_size>=$(threshold1)*1024*1024*1024. and file_size<$(threshold2)*1024*1024*1024. and regist_date>='$(start_date)' order by file_size desc;"

    res = execute(conn, strSQL)
    data = columntable(res)

    return data
end

# Compare file contents incrementally so large cache files do not need to fit in memory.
function cache_files_match(src, dst)
    open(src, "r") do src_io
        open(dst, "r") do dst_io
            src_buffer = Vector{UInt8}(undef, 1024 * 1024)
            dst_buffer = Vector{UInt8}(undef, 1024 * 1024)

            while true
                src_count = readbytes!(src_io, src_buffer)
                dst_count = readbytes!(dst_io, dst_buffer)

                src_count == dst_count || return false
                src_count == 0 && return true
                view(src_buffer, 1:src_count) == view(dst_buffer, 1:dst_count) || return false
            end
        end
    end
end

function cache_contents_match(src, dst)
    if islink(src)
        return islink(dst) && readlink(src) == readlink(dst)
    elseif isdir(src)
        isdir(dst) && !islink(dst) || return false
        src_entries = sort(readdir(src))
        dst_entries = sort(readdir(dst))
        src_entries == dst_entries || return false

        return all(
            name -> cache_contents_match(joinpath(src, name), joinpath(dst, name)),
            src_entries,
        )
    elseif isfile(src)
        return isfile(dst) && !islink(dst) && cache_files_match(src, dst)
    end

    return false
end

# this function moves the whole cache directories, not files
function move_dataset_cache(datasetid, src_cache, dst_cache)
    src = joinpath(src_cache, datasetid)
    dst = joinpath(dst_cache, datasetid)

    if !isdir(src) || islink(src)
        println("The source directory $(src) does not exist. Skipping.")
        return false
    end

    dst_parent = dirname(dst)
    if !isdir(dst_parent)
        error("The destination directory $(dst_parent) does not exist.")
    end

    println("Moving cache for dataset $(datasetid) from $(src) to $(dst)")
    mktempdir(dst_parent) do staging_dir
        staged = joinpath(staging_dir, basename(dst))
        cp(src, staged; follow_symlinks=false)

        if !cache_contents_match(src, staged)
            error("The staged cache for dataset $(datasetid) does not match the source.")
        end

        mv(staged, dst; force=true)
    end

    if !isdir(dst) || islink(dst)
        error("The destination directory $(dst) is missing after moving.")
    end

    rm(src; recursive=true)
    hostname = first(split(gethostname(), '.'))
    open("$(hostname).log", "a") do log
        println(log, datasetid)
    end
    println("Successfully moved cache for dataset $(datasetid) from $(src) to $(dst)")

    return true
end


conn = connect_db("alma")

threshold1 = 40 #GiB
threshold2 = 60 #GiB
start_date = "2000-01-01"
ssd_cache = "/ssd/cache"
hdd_cache = "/data/cache"

res = get_datasets(conn, threshold1, threshold2, start_date)

ids = res[:dataset_id]
sizes = res[:file_size]
paths = res[:path]
dates = res[:regist_date]

total_count = length(ids) # number of datasets to check

println("Total number of datasets to check: $(total_count)")

# first sum up the total size of the datasets to check
total_size = 0
count = 1
for (datasetid, file_size, path, date) in zip(ids, sizes, paths, dates)
    global count, total_size

    total_size += file_size

    println(
        "\nMoving cache for #$count/$total_count :: $datasetid :: $(round(file_size / 1024^3,digits=1)) GiB, registration date: $date",
    )

    move_dataset_cache(datasetid, ssd_cache, hdd_cache)
    count += 1
end

println("Total size of datasets to check: $(round(total_size / 1024^3, digits=1)) GiB")
close(conn)