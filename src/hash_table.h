#pragma once

#include <stdbool.h>
#include <stdint.h>

#include <glib.h>

struct timeout_arg
{
    void *ptr;
    int error;
};

void init_hash_table();
void delete_hash_table();
void garbage_collect();
void free_hash_data(gpointer item);
void *delete_hash_data(void *arg);
void *delete_hash_data_no_timeout(void *arg);
void garbage_collect_hash_data(gpointer id, gpointer item, gpointer userdata);
void insert_dataset(const char *datasetid, int len, void *item);

// Cluster only: each node caches different channels on its own disk, so the cached channels may be used only if
// all the nodes still have them. The nodes report to the root, which decides for everyone.

// the number of cached channels, or one of these
#define CACHE_VOTE_NONE -1     // there is no (valid) cache
#define CACHE_VOTE_BUSY -2     // the cache is still being written
#define CACHE_VOTE_NOT_CUBE -3 // a cached 2D image, not shared between the nodes

// the values are repeated in fits.f90
enum cache_decision
{
    CACHE_PENDING = 0,
    CACHE_USE = 1,         // all the channels are there, load them from the cache
    CACHE_DISCARD = 2,     // delete the cache, read the FITS file
    CACHE_KEEP = 3,        // the root has already accounted for the channels held by this node
    CACHE_INDEPENDENT = 4, // not a shared dataset, each node decides for itself
    CACHE_ERROR = 5        // the channels are lost, the dataset needs to be opened again
};

void cache_vote_begin(const char *datasetid, int len, void *item);
int cache_vote_submit(const char *datasetid, const char *node, uint64_t token, int count);
int cache_vote_root(const char *datasetid, int len, int count, int depth);
int cache_write_in_progress(const char *datasetid, int len);
int cache_write_deferred(void *item);
void dataset_deleted(void *item);
int detach_dataset(const char *datasetid, int len, void *item);
// returns true if the dataset is already in the table, restarting its cache timeout (under the table lock)
bool insert_if_not_exists(const char *datasetid, void *item);
bool dataset_exists(const char *datasetid);
void *get_dataset(const char *datasetid);
// look a dataset up and take a reference to it in one step (under the table lock), refreshing its timestamp;
// release the reference with free_dataset() once done: until then the garbage collector cannot free it
void *acquire_dataset(const char *datasetid);
int mkcache(const char *dir);
void rmcache(const char *dir);

// make "free_dataset" a macro to "free_hash_data"
#define free_dataset free_hash_data

int rdopen(const char *file);
int wropen(const char *file);
int read_frame(int fd, void *dst, int frame, int plane, size_t frame_size, int no_planes);
int write_frame(int fd, void *src, size_t frame_size);
int read_array(const char *file, void *dst, size_t frame_size);
int write_array(const char *file, void *src, size_t frame_size);

// Fortran callbacks
extern void increment_refcount(void *ptr);
extern void update_timestamp(void *ptr);
extern void delete_dataset(void *ptr, char *dir, size_t len, int threshold);
extern int dataset_timeout(void *ptr, int timeout);
extern void get_channel_range_C(void *ptr, int progress, int *startindex, int *endindex, int *status);
extern void update_progress_C(void *ptr, int progress);
extern void calculate_global_statistics_C(void *ptr, float *dmedian, float *sumP, int64_t *countP, float *sumN, int64_t *countN, int first, int last);