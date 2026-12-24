
#pragma once

#include <stdlib.h>
#include <inttypes.h>
#include <stdbool.h>

#define MIN(a, b) (((a) < (b)) ? (a) : (b))
#define MAX(a, b) (((a) > (b)) ? (a) : (b))

// the buffer size for mg_url_encode(): up to three bytes per character (%XX) plus the spare room it insists on,
// otherwise it gives up and returns 0
#define URL_ENCODED_SIZE(len) (3 * (size_t)(len) + 8)

#include <zlib.h>

/* CHUNK is the size of the memory chunk used by the zlib & other routines. */

#define CHUNK 0x4000
#define _windowBits 15
#define GZIP_ENCODING 16

/* The following macro calls a zlib routine and checks the return
   value. If the return value ("status") is not OK, it prints an error
   message and exits the program. Zlib's error statuses are all less
   than zero. */

#define CALL_ZLIB(x)                                                              \
    {                                                                             \
        int status;                                                               \
        status = x;                                                               \
        if (status < 0)                                                           \
        {                                                                         \
            fprintf(stderr, "%s:%d: %s returned a bad status of %d.\n", __FILE__, \
                    __LINE__, #x, status);                                        \
            /*exit(EXIT_FAILURE);*/                                               \
        }                                                                         \
    }

#define ZFP_HIGH_PRECISION 16
#define ZFP_MEDIUM_PRECISION 11
#define ZFP_LOW_PRECISION 8

#define FPZIP_MEDIUM_PRECISION 16
#define FPZIP_HIGH_PRECISION 24

#include "fits_types.h"

typedef struct
{
    // fitswebql
    uint16_t http_port;
    uint16_t ws_port;
    char *interface;
    bool local;
    uint32_t timeout;
    char *fits_home;
    char *cache;
    uint32_t threshold;
    char *logs;
    char *home_dir;

    // postgresql
    char *user;
    char *password;
    char *host;
    uint32_t port;
    char *db_home;

    // download from URL
    char *url_protocol;
    char *url_host;
    uint32_t url_port;

    // cluster
    char *root;
    uint32_t zmq_port; // ZeroMQ beacon port
} options_t;

typedef struct
{
    char *datasetid;
    char *filepath;
    char *flux;
    char *root;
} fits_req_t;

typedef struct
{
    char *datasetid;
    char *url;
} url_req_t;

struct MemoryStruct
{
    char *memory;
    size_t size;
};

struct arg_struct
{
    void *item;
    int width;
    int height;
    int precision;
    int fetch_data;
    int fd;
};

struct lines_req
{
    bool first;
    bool compression;
    double min;
    double max;
    int fd;

    // optional gzip compression
    z_stream z;
    unsigned char out[CHUNK];
};

struct html_req
{
    // source
    char *buf;
    size_t len;
    size_t cursor;

    // gzip compression
    z_stream z;
    unsigned char out[CHUNK];
};

struct gzip_req
{
    // Unix pipe ends
    int fd_in;  // reading
    int fd_out; // writing
};

struct mad_req
{
    char *datasetid;
    int len;
    float dmedian[4];
    float sumP[4];
    int64_t countP[4];
    float sumN[4];
    int64_t countN[4];
    int first, last;
};

struct inner_dims_req
{
    char *datasetid;
    int len;
    int width;
    int height;
};

struct image_req
{
    char *datasetid;
    int len;
    float *restrict pixels;
    bool *restrict mask;
    int width;
    int height;
    int no_planes;
};

struct video_fetch
{
    char *datasetid;
    int len;
    bool keyframe;
    int frame, plane, fill;

    char *flux;
    float dmin, dmax, dmedian;
    float sensitivity, slope;
    float white, black;

    int width;
    int height;
    bool downsize;

    int8_t *restrict pixels;
    int8_t *restrict mask;
    bool valid;
};

struct video_req
{
    bool keyframe;
    int frame, plane, fill;

    char *flux;
    int len;
    float dmin, dmax, dmedian;
    float sensitivity, slope;
    float white, black;

    int width;
    int height;
    bool downsize;
    bool mask;

    int fd;
    void *ptr;
};

struct polarisation_req
{
    int frame;
    int pol_xmin, pol_xmax;
    int pol_ymin, pol_ymax;
    int pol_target;

    int fd; // pipe file descriptor
    void *ptr;
};

struct polarisation_fetch
{
    char *datasetid;
    int len;

    // inputs
    int frame;
    int pol_xmin, pol_xmax;
    int pol_ymin, pol_ymax;
    int pol_target;

    // output
    int width;
    int height;
    float *restrict intensity;
    float *restrict angle;
};

struct http_pv_diagram_request
{
    char *datasetid;
    int len;

    // inputs
    // input
    int x1;
    int y1;
    int x2;
    int y2;
    int first;
    int last;
    int plane;

    // output
    float *pv;
    int npoints;
    bool valid;
};

struct http_image_spectrum_request
{
    char *datasetid;
    int len;

    // input
    bool image;
    int x1;
    int y1;
    int x2;
    int y2;
    int plane;
    enum zoom_shape beam;
    enum intensity_mode intensity;
    double frame_start;
    double frame_end;
    double ref_freq;
    float median[4];

    // output
    float *restrict pixels;
    bool *restrict mask;
    float *restrict spectrum;

    int dimx;
    int dimy;
    int length;
    int no_planes;

    float sumP[4];
    float sumN[4];
    int64_t countP[4];
    int64_t countN[4];

    bool valid;
};

struct http_image_moment_request
{
    char *datasetid;
    int len;

    // input
    int x1;
    int y1;
    int x2;
    int y2;
    enum intensity_mode intensity;
    double frame_start;
    double frame_end;
    double ref_freq;
    double deltaV;
    bool rest;

    // output
    double *restrict pixels_I;
    double *restrict pixels_Iv;
    double *restrict pixels_Iv2;
    bool *restrict mask;

    int dimx;
    int dimy;
};

void start_http();
void quiesce_http();
void stop_http();
void *http_propagate_timeout(void *user);