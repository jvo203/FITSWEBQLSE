using LibPQ, Tables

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

conn = connect_db("alma")

threshold1 = 40 #GB
threshold2 = 60 #GB
start_date = "2000-01-01"

res = get_datasets(conn, threshold1, threshold2, start_date)

ids = res[:dataset_id]
sizes = res[:file_size]
paths = res[:path]
dates = res[:regist_date]

total_count = length(ids) # number of datasets to check

println("Total number of datasets to check: $(total_count)")

# first sum up the total size of the datasets to check
total_size = 0
for (datasetid, file_size, path, date) in zip(ids, sizes, paths, dates)
    global total_size

    total_size += file_size

    println(
        "\nMoving cache for #$count/$total_count :: $datasetid :: $(round(file_size / 1024^3,digits=1)) GB, registration date: $date",
    )

    #verify_dataset(datasetid, file_size, path)
end

println("Total size of datasets to check: $(round(total_size / 1024^3, digits=1)) GB")
close(conn)