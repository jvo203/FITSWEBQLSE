#include <stdio.h>
#include <errno.h>
#include <sys/stat.h>
#include <fcntl.h>
#include <pthread.h>
#include <string.h>
#include <unistd.h>

#include "hash_table.h"

static GHashTable *datasets;
pthread_mutex_t datasets_mtx;

#include "http.h"
extern options_t options; // <options> is defined in main.c

// FILE_CHUNK 256KB
#define FILE_CHUNK 262144

extern int get_error_status(void *item);
extern int get_cluster_size(); // defined in cluster.c

// give up on a silent cluster node after 10s
#define CACHE_VOTE_TIMEOUT (10 * G_USEC_PER_SEC)

// datasets removed from the hash table whose cache may still be being written
struct cache_writer
{
    char *id;
    void *item;
};

struct cache_vote_node
{
    int count;
    uint64_t token;   // identifies one loading attempt, so that a repeated request gets the same answer
    gint64 last_seen; // [us]
    bool answered;    // the final decision has been sent
    bool counted;     // the channels are a part of the CACHE_USE decision
};

struct cache_vote
{
    void *item; // the owner
    int decision;
    GHashTable *nodes; // node address -> struct cache_vote_node
};

// guards both <writers> and <votes>; may be taken while holding datasets_mtx, never the other way round
static pthread_mutex_t cache_mtx = PTHREAD_MUTEX_INITIALIZER;
static GSList *writers = NULL;

// set while the current thread is releasing a dataset it has removed from the hash table
static __thread bool expiring = false;

static void free_expired_data(gpointer item);
static GHashTable *votes = NULL;

static void free_cache_vote(gpointer ptr)
{
    struct cache_vote *vote = (struct cache_vote *)ptr;

    g_hash_table_destroy(vote->nodes);
    g_free(vote);
}

// has to be called with datasets_mtx locked, together with removing the dataset from the hash table: a node re-opening
// the dataset must find either the dataset itself or this entry
static void cache_write_begin(const char *datasetid, void *item)
{
    if (item == NULL)
        return;

    struct cache_writer *writer = g_new(struct cache_writer, 1);
    writer->id = g_strdup(datasetid);
    writer->item = item;

    pthread_mutex_lock(&cache_mtx);
    writers = g_slist_prepend(writers, writer);
    pthread_mutex_unlock(&cache_mtx);
}

int cache_write_in_progress(const char *datasetid, int len)
{
    char *id = g_strndup(datasetid, len);
    int found = 0;

    pthread_mutex_lock(&cache_mtx);

    for (GSList *it = writers; it != NULL && !found; it = it->next)
        found = strcmp(((struct cache_writer *)it->data)->id, id) == 0;

    pthread_mutex_unlock(&cache_mtx);

    g_free(id);

    return found;
}

// has to be called with cache_mtx locked
static bool remove_cache_writer(void *item)
{
    for (GSList *it = writers; it != NULL; it = it->next)
    {
        struct cache_writer *writer = (struct cache_writer *)it->data;

        if (writer->item == item)
        {
            writers = g_slist_delete_link(writers, it);
            g_free(writer->id);
            g_free(writer);
            return true;
        }
    }

    return false;
}

// called by FORTRAN when a dataset is still being referenced after a release. If this is the release that follows its
// removal from the hash table, somebody else (i.e. an idle WebSocket session) is holding the dataset and nobody should
// wait for its cache, it might take hours. Returns 1 if that is the case, 0 for all the other (ordinary) releases.
int cache_write_deferred(void *item)
{
    if (!expiring)
        return 0;

    pthread_mutex_lock(&cache_mtx);
    bool found = remove_cache_writer(item);
    pthread_mutex_unlock(&cache_mtx);

    return found ? 1 : 0;
}

// called by FORTRAN when a dataset is really gone and its cache (if any) has been written
void dataset_deleted(void *item)
{
    pthread_mutex_lock(&cache_mtx);

    remove_cache_writer(item);

    if (votes != NULL)
    {
        GHashTableIter iter;
        gpointer value;

        // the same dataset might have been re-opened in the meantime, only remove the vote owned by this <item>
        g_hash_table_iter_init(&iter, votes);
        while (g_hash_table_iter_next(&iter, NULL, &value))
            if (((struct cache_vote *)value)->item == item)
            {
                g_hash_table_iter_remove(&iter);
                break;
            }
    }

    pthread_mutex_unlock(&cache_mtx);
}

// the root node: has to be called before the dataset becomes visible in the hash table
void cache_vote_begin(const char *datasetid, int len, void *item)
{
    struct cache_vote *vote = g_new0(struct cache_vote, 1);
    vote->item = item;
    vote->decision = CACHE_PENDING;
    vote->nodes = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, g_free);

    pthread_mutex_lock(&cache_mtx);

    if (votes == NULL)
        votes = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, free_cache_vote);

    g_hash_table_replace(votes, g_strndup(datasetid, len), vote);

    pthread_mutex_unlock(&cache_mtx);
}

// the root node: a report from a cluster node
int cache_vote_submit(const char *datasetid, const char *node_id, uint64_t token, int count)
{
    int decision;

    pthread_mutex_lock(&cache_mtx);

    struct cache_vote *vote = (votes != NULL) ? g_hash_table_lookup(votes, datasetid) : NULL;

    if (vote == NULL || vote->decision == CACHE_INDEPENDENT)
    {
        pthread_mutex_unlock(&cache_mtx);
        return CACHE_INDEPENDENT;
    }

    struct cache_vote_node *node = g_hash_table_lookup(vote->nodes, node_id);

    if (node == NULL)
    {
        node = g_new0(struct cache_vote_node, 1);
        g_hash_table_insert(vote->nodes, g_strdup(node_id), node);
    }

    if (node->answered && node->token != token)
    {
        // the root still holds the dataset, this node has loaded it before: its channels have already been counted
        if (count == CACHE_VOTE_BUSY)
            decision = CACHE_PENDING;
        else
            decision = (count >= 0) ? CACHE_KEEP : CACHE_ERROR;
    }
    else
    {
        node->token = token;
        node->last_seen = g_get_monotonic_time();

        // the counts must not change after the decision
        if (vote->decision == CACHE_PENDING)
            node->count = count;

        if (vote->decision == CACHE_PENDING || count == CACHE_VOTE_BUSY)
            decision = CACHE_PENDING;
        else
        {
            node->answered = true;
            decision = vote->decision;

            // a node unknown at the time of the decision
            if (decision == CACHE_USE && !node->counted)
                decision = CACHE_ERROR;
        }
    }

    pthread_mutex_unlock(&cache_mtx);

    return decision;
}

// the root node: wait for the other nodes, then decide for everyone
int cache_vote_root(const char *datasetid, int len, int count, int depth)
{
    char *id = g_strndup(datasetid, len);
    gint64 start = g_get_monotonic_time();
    int decision = CACHE_PENDING;

    while (decision == CACHE_PENDING)
    {
        int cluster_size = get_cluster_size();

        pthread_mutex_lock(&cache_mtx);

        struct cache_vote *vote = (votes != NULL) ? g_hash_table_lookup(votes, id) : NULL;

        if (vote == NULL)
            decision = CACHE_INDEPENDENT; // cannot happen
        else if (count == CACHE_VOTE_NOT_CUBE)
            decision = CACHE_INDEPENDENT;
        else if (count < 0)
            decision = CACHE_DISCARD;
        else
        {
            gint64 now = g_get_monotonic_time();
            gint64 total = count;
            int busy = 0;
            GHashTableIter iter;
            gpointer key, value;

            g_hash_table_iter_init(&iter, vote->nodes);
            while (g_hash_table_iter_next(&iter, &key, &value))
            {
                struct cache_vote_node *node = (struct cache_vote_node *)value;

                if (node->count >= 0)
                    total += node->count;
                else if (node->count == CACHE_VOTE_BUSY && now - node->last_seen < CACHE_VOTE_TIMEOUT)
                    busy++;
                else
                {
                    printf("[C] '%s': no cache on the cluster node %s.\n", id, (char *)key);
                    decision = CACHE_DISCARD;
                }
            }

            int voters = g_hash_table_size(vote->nodes);

            if (decision == CACHE_PENDING && voters < cluster_size && now - start > CACHE_VOTE_TIMEOUT)
            {
                printf("[C] '%s': only %d out of %d cluster nodes have replied.\n", id, voters, cluster_size);
                decision = CACHE_DISCARD;
            }

            if (decision == CACHE_PENDING && voters >= cluster_size && busy == 0)
            {
                decision = (total == depth) ? CACHE_USE : CACHE_DISCARD;

                if (decision == CACHE_DISCARD)
                    printf("[C] '%s': the cluster nodes hold %" G_GINT64_FORMAT " channels in total, expected %d.\n", id, total, depth);
            }
        }

        if (vote != NULL && decision != CACHE_PENDING)
        {
            vote->decision = decision;

            if (decision == CACHE_USE)
            {
                GHashTableIter iter;
                gpointer value;

                g_hash_table_iter_init(&iter, vote->nodes);
                while (g_hash_table_iter_next(&iter, NULL, &value))
                    ((struct cache_vote_node *)value)->counted = true;
            }
        }

        pthread_mutex_unlock(&cache_mtx);

        if (decision == CACHE_PENDING)
            usleep(50000); // 50 ms
    }

    printf("[C] '%s': the cluster cache decision: %s.\n", id, decision == CACHE_USE ? "use" : (decision == CACHE_DISCARD ? "discard" : "independent"));

    g_free(id);

    return decision;
}
extern size_t chunked_write_with_chunk(int fd, const char *src, size_t n, size_t chunk); // defined in http.c
extern size_t chunked_read_with_chunk(int fd, const char *src, size_t n, size_t chunk);  // defined in http.c

void init_hash_table()
{
    if (pthread_mutex_init(&datasets_mtx, NULL) != 0)
    {
        perror("datasets mutex_init error");
        exit(1);
    }

    datasets = g_hash_table_new_full(g_str_hash, g_str_equal, free, free_hash_data);
}

void delete_hash_table()
{
    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        g_hash_table_destroy(datasets);
        pthread_mutex_unlock(&datasets_mtx);
    }

    pthread_mutex_destroy(&datasets_mtx);
}

void garbage_collect()
{
    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        g_hash_table_foreach(datasets, garbage_collect_hash_data, NULL);
        pthread_mutex_unlock(&datasets_mtx);
    }
}

void garbage_collect_hash_data(gpointer id, gpointer item, gpointer userdata)
{
    (void)userdata; // ignore user data

    // check if a dataset has exceeded the timeout
    if (dataset_timeout(item, options.timeout))
    {
        pthread_t tid;
        pthread_attr_t attr; // thread's attribute
        int rc;              // return code

        printf("[C] marking %s for garbage collection.\n", (char *)id);

        rc = pthread_attr_init(&attr);

        if (rc == 0)
        {
            rc = pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);

            if (rc == 0)
            {
                // strdup((char *)id), launch a 'delete' pthread in a detached state
                char *key = strdup((char *)id);

                rc = pthread_create(&tid, &attr, delete_hash_data, key);

                if (rc != 0)
                    free(key);
            }

            pthread_attr_destroy(&attr);
        }
    }
}

void *delete_hash_data(void *arg)
{
    if (arg == NULL)
        pthread_exit(NULL);

    gpointer id = (gpointer)arg;

    void *item = NULL;
    gboolean steal = false;
    gpointer stolen_key = NULL;
    gpointer stolen_value = NULL;
    int timeout = 0;
    int error = 0;

    // lock the hash table
    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        // get the item from the hash table
        item = g_hash_table_lookup(datasets, (gconstpointer)id);

        if (item != NULL)
        {
            // re-confirm the timeout
            timeout = dataset_timeout(item, options.timeout);
            error = get_error_status(item);

            // remove (steal) the item from the hash table
            if (timeout)
            {
                steal = g_hash_table_steal_extended(datasets, (gconstpointer)id, &stolen_key, &stolen_value);
                cache_write_begin((const char *)id, item);
            }
        }

        // unlock the hash table
        pthread_mutex_unlock(&datasets_mtx);

        // destruct the item
        if (timeout && steal)
        {
            // notify the cluster nodes
            pthread_t tid;
            pthread_attr_t attr; // thread's attribute
            int rc;              // return code

            rc = pthread_attr_init(&attr);

            if (rc == 0)
            {
                rc = pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);

                if (rc == 0)
                {
                    // launch a 'delete' pthread in a detached state with the stolen_key
                    // stolen_key will be freeded inside the thread

                    struct timeout_arg *arg = (struct timeout_arg *)malloc(sizeof(struct timeout_arg));

                    if (arg != NULL)
                    {
                        arg->ptr = stolen_key;
                        arg->error = error;

                        rc = pthread_create(&tid, &attr, http_propagate_timeout, arg);

                        if (rc != 0)
                        {
                            arg->ptr = NULL;
                            free(arg);

                            free(stolen_key);
                        }
                    }
                    else
                        free(stolen_key);
                }
                else
                    free(stolen_key);

                pthread_attr_destroy(&attr);
            }
            else
                free(stolen_key);

            free_expired_data(stolen_value);
        }
    }

    free(arg);
    pthread_exit(NULL);
}

void *delete_hash_data_no_timeout(void *arg)
{
    if (arg == NULL)
        pthread_exit(NULL);

    gpointer id = (gpointer)arg;

    void *item = NULL;
    gboolean steal = false;
    gpointer stolen_key = NULL;
    gpointer stolen_value = NULL;

    // lock the hash table
    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        // get the item from the hash table
        item = g_hash_table_lookup(datasets, (gconstpointer)id);

        if (item != NULL)
        {
            // remove (steal) the item from the hash table
            steal = g_hash_table_steal_extended(datasets, (gconstpointer)id, &stolen_key, &stolen_value);
            cache_write_begin((const char *)id, item);
        }

        // unlock the hash table
        pthread_mutex_unlock(&datasets_mtx);

        // destruct the item
        if (steal)
        {
            free(stolen_key);
            free_expired_data(stolen_value);
        }
    }

    free(arg);
    pthread_exit(NULL);
}

// release a dataset that has just been removed from the hash table, see cache_write_deferred()
static void free_expired_data(gpointer item)
{
    expiring = true;
    free_hash_data(item);
    expiring = false;
}

void free_hash_data(gpointer item)
{
    // call Fortran to delete the dataset
    if (item != NULL)
        delete_dataset(item, options.cache, strlen(options.cache), options.threshold);
}

int rdopen(const char *file)
{
    return open(file, O_RDONLY);
}

int wropen(const char *file)
{
    return open(file, O_WRONLY | O_APPEND | O_CREAT, (mode_t)0600);
}

int read_frame(int fd, void *dst, int frame, int plane, size_t frame_size, int no_planes)
{
    size_t frame_offset = (size_t)frame * (size_t)no_planes * frame_size;
    ssize_t bytes_read = pread(fd, dst, frame_size, frame_offset + (size_t)plane * frame_size);

    if (bytes_read != (ssize_t)frame_size)
        return -1; // signal an error
    else
        return 0;
}

int chunked_read_frame(int fd, void *dst, size_t frame_size)
{
    size_t bytes_read = chunked_read_with_chunk(fd, dst, frame_size, FILE_CHUNK);

    if (bytes_read != frame_size)
        return -1; // signal an error
    else
        return 0;
}

int write_frame(int fd, void *src, size_t frame_size)
{
    ssize_t bytes_written = write(fd, src, frame_size);

    if (bytes_written != (ssize_t)frame_size)
        return -1; // signal an error
    else
        return 0;
}

int chunked_write_frame(int fd, void *src, size_t frame_size)
{
    size_t bytes_written = chunked_write_with_chunk(fd, src, frame_size, FILE_CHUNK);

    if (bytes_written != frame_size)
        return -1; // signal an error
    else
        return 0;
}

int read_array(const char *file, void *dst, size_t frame_size)
{
    int fd = rdopen(file);

    if (fd < 0)
        return -1; // signal an error

    int stat = read_frame(fd, dst, 0, 0, frame_size, 1);

    // switch to a chunked mode upon failure
    if (stat != 0)
    {
        printf("[C] Switching to a chunked read mode for '%s'.\n", file);

        // reposition the file offset to the beginning (just in case the fd had been used before and failed)
        lseek(fd, 0, SEEK_SET);

        // read the data in a chunked mode
        stat = chunked_read_frame(fd, dst, frame_size);
    }

    close(fd);

    return stat;
}

int write_array(const char *file, void *src, size_t frame_size)
{
    int fd = wropen(file);

    if (fd < 0)
        return -1; // signal an error

    int stat = write_frame(fd, src, frame_size);

    // switch to a chunked mode upon failure
    if (stat != 0)
    {
        printf("[C] Switching to a chunked write mode for '%s'.\n", file);

        // discard any partial write (the file is opened with O_APPEND, so lseek alone would not overwrite it)
        if (ftruncate(fd, 0) != 0)
            perror("ftruncate");

        lseek(fd, 0, SEEK_SET);

        // write the data in a chunked mode
        stat = chunked_write_frame(fd, src, frame_size);
    }

    close(fd);

    // delete the file upon any write errors
    if (stat != 0)
        remove(file);

    return stat;
}

int mkcache(const char *dir)
{
    if (dir == NULL)
        return -1;

    struct stat st = {0};

    // make a cache directory if it does not exist
    if (stat(dir, &st) == -1)
    {
        int stat = mkdir(dir, S_IRWXU | S_IRWXG | S_IRWXO);

        if (stat == -1)
        {
            perror(dir);

            // ignore an existing directory, other threads might have created it in the meantime
            if (errno == EEXIST)
                return 0;
            else
                printf("[C] mkcache errno = %d\n", errno);
        }

        return stat;
    }
    else
        return 0;
}

// remove a directory with its contents; the path contains a user-supplied dataset id so it must never go through a shell
static int remove_tree(const char *path)
{
    struct stat st;

    // do not follow symbolic links
    if (lstat(path, &st) != 0)
        return errno == ENOENT ? 0 : -1;

    if (S_ISDIR(st.st_mode))
    {
        GDir *dir = g_dir_open(path, 0, NULL);

        if (dir != NULL)
        {
            const char *name;

            while ((name = g_dir_read_name(dir)) != NULL)
            {
                char *child = g_build_filename(path, name, NULL);
                remove_tree(child);
                g_free(child);
            }

            g_dir_close(dir);
        }
    }

    return remove(path);
}

void rmcache(const char *dir)
{
    if (dir == NULL)
        return;

    if (remove_tree(dir) != 0)
        printf("[C] Unable to delete directory '%s': %s\n", dir, strerror(errno));
}

void insert_dataset(const char *datasetid, int len, void *item)
{
    if (datasetid == NULL)
        return;

    char *id = strndup(datasetid, len);

    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        g_hash_table_replace(datasets, (gpointer)strdup(id), item);
        pthread_mutex_unlock(&datasets_mtx);

        printf("[C] inserted %s into the hash table\n", id);
    }
    else
        printf("[C] cannot lock datasets_mtx!\n");

    free(id);
}

// replace <item> with a NULL entry (as created by insert_if_not_exists()) and delete it, so that it can be loaded again
int detach_dataset(const char *datasetid, int len, void *item)
{
    char *id = strndup(datasetid, len);
    int detached = 0;
    bool owner = false;

    if (id == NULL)
        return 0;

    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        gpointer key = NULL, value = NULL;
        gboolean exists = g_hash_table_lookup_extended(datasets, id, &key, &value);

        // leave it alone if somebody else is already loading / has loaded it again
        if (!exists || value == item)
        {
            if (exists)
            {
                owner = true;
                cache_write_begin(id, item);
                g_hash_table_steal_extended(datasets, id, &key, &value);
                free(key);
            }

            g_hash_table_replace(datasets, (gpointer)strdup(id), NULL);
            detached = 1;
        }

        pthread_mutex_unlock(&datasets_mtx);
    }

    free(id);

    if (owner)
        free_expired_data(item);

    return detached;
}

bool insert_if_not_exists(const char *datasetid, void *item)
{
    if (datasetid == NULL)
        return false;

    printf("[C] insert_if_not_exists(%s,%p)\n", datasetid, item);

    bool exists;

    if (pthread_mutex_lock(&datasets_mtx) != 0)
    {
        printf("[C] cannot lock datasets_mtx!\n");
        return false;
    }

    if (!g_hash_table_contains(datasets, (gconstpointer)datasetid))
    {
        exists = false;
        g_hash_table_replace(datasets, (gpointer)strdup(datasetid), item);
    }
    else
    {
        exists = true;

        // the dataset is being re-requested: restart its cache timeout under the same lock, so that
        // the garbage collector (which re-checks the timeout under datasets_mtx) cannot purge it in between
        void *existing = g_hash_table_lookup(datasets, (gconstpointer)datasetid);

        // (except for datasets with errors: they need to expire so that the file can be read again)
        if (existing != NULL && !get_error_status(existing))
            update_timestamp(existing);
    }

    pthread_mutex_unlock(&datasets_mtx);

    return exists;
}

void *get_dataset(const char *datasetid)
{
    void *item = NULL;

    if (datasetid == NULL)
        return NULL;

    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        item = g_hash_table_lookup(datasets, (gconstpointer)datasetid);
        pthread_mutex_unlock(&datasets_mtx);
    }
    else
        printf("[C] cannot lock datasets_mtx!\n");

    return item;
}

void *acquire_dataset(const char *datasetid)
{
    void *item = NULL;

    if (datasetid == NULL)
        return NULL;

    if (pthread_mutex_lock(&datasets_mtx) == 0)
    {
        item = g_hash_table_lookup(datasets, (gconstpointer)datasetid);

        // the garbage collector removes datasets from the table under the same lock,
        // so a reference taken here cannot race with it
        if (item != NULL)
        {
            increment_refcount(item);
            update_timestamp(item);
        }

        pthread_mutex_unlock(&datasets_mtx);
    }
    else
        printf("[C] cannot lock datasets_mtx!\n");

    return item;
}

bool dataset_exists(const char *datasetid)
{
    if (datasetid == NULL)
        return false;

    if (pthread_mutex_lock(&datasets_mtx) != 0)
    {
        printf("[C] cannot lock datasets_mtx!\n");
        return false;
    }

    if (g_hash_table_contains(datasets, (gconstpointer)datasetid))
    {
        pthread_mutex_unlock(&datasets_mtx);
        return true;
    }
    else
    {
        printf("[C] '%s' does not exist.\n", datasetid);
        pthread_mutex_unlock(&datasets_mtx);
        return false;
    }
}