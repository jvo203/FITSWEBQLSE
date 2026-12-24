module fits
   use, intrinsic :: ISO_C_BINDING
   use, intrinsic :: ieee_arithmetic

   ! use ast
   use fixed_array
   use lz4
   use :: unix_pthread

   implicit none

   ! the number used at the beginning of the binary cache disk file
   ! when the number change is detected the binary cache gets invalidated and rebuilt
   integer(kind=4), parameter :: MAGIC_NUMBER = 20261224

   integer(c_int), parameter :: ZFP_HIGH_PRECISION = 16
   integer(c_int), parameter :: ZFP_MEDIUM_PRECISION = 11
   integer(c_int), parameter :: ZFP_LOW_PRECISION = 8
   integer(c_int), parameter :: ZFP_PV_PRECISION = 6
   integer(c_int), parameter :: ZFP_MIN_EXP = -1074

   integer(kind=4), parameter :: NBINS = 1024

   ! FITS channels are allocated to cluster nodes in blocks
   real, parameter :: GOLDEN_RATIO = (1 + sqrt(5.0))/2
   ! cluster: the number of cached channels reported to the root, or one of these (see hash_table.h)
   integer(c_int), parameter :: CACHE_VOTE_NONE = -1, CACHE_VOTE_BUSY = -2, CACHE_VOTE_NOT_CUBE = -3

   ! cluster: the decision made by the root (see hash_table.h)
   integer(c_int), parameter :: CACHE_USE = 1, CACHE_DISCARD = 2, CACHE_KEEP = 3, CACHE_INDEPENDENT = 4, CACHE_ERROR = 5

   integer, parameter :: MAX_CHANNEL_BLOCK = 4 ! 32 ! 16 ! 64 ! 128

   type(c_pthread_mutex_t), save :: file_unit_mtx

   enum, bind(C)
      enumerator single
      enumerator composite
   end enum

   enum, bind(C)
      enumerator circle
      enumerator square
   end enum

   enum, bind(C)
      enumerator mean
      enumerator integrated
      enumerator velocity
      enumerator dispersion
      enumerator maximum
   end enum

   enum, bind(C)
      enumerator low
      enumerator medium
      enumerator high
   end enum

   type, bind(c) :: image_spectrum_request_f
      ! input
      integer(kind=c_int) :: dx, dy
      logical(kind=c_bool) :: image
      integer(kind(medium)) :: quality
      integer(c_int) :: x1, y1, x2, y2, plane
      integer(c_int) :: width, height
      integer(kind(circle)) :: beam
      integer(kind(integrated)) :: intensity
      real(c_double) :: frame_start, frame_end, ref_freq, deltaV
      logical(kind=c_bool) :: rest
      real(c_float) :: median(4)
      integer(c_int) :: x, y
      logical(kind=c_bool) :: tracking
      integer(c_int) :: seq_id
      real(c_float) :: timestamp

      ! output (WebSocket session pointer)
      type(C_PTR) :: session

      ! legacy output (a Unix pipe)
      integer(kind=c_int) :: fd

      ! dataset pointer
      type(C_PTR) :: ptr

   end type image_spectrum_request_f

   type, bind(c) :: image_moment_request_f
      ! input
      integer(c_int) :: x1, y1, x2, y2
      integer(kind(integrated)) :: intensity
      real(c_double) :: frame_start, frame_end, ref_freq, deltaV
      logical(kind=c_bool) :: rest

      ! output (a Unix pipe)
      integer(kind=c_int) :: fd

      ! dataset pointer
      type(C_PTR) :: ptr

   end type image_moment_request_f

   type, bind(c) :: spectrum_request_f
      ! input
      type(C_PTR) :: ra, dec
      integer(c_int) :: x1, y1, x2, y2, plane
      integer(kind(circle)) :: beam
      integer(kind(integrated)) :: intensity
      real(c_double) :: frame_start, frame_end, ref_freq, deltaV
      logical(kind=c_bool) :: rest
      integer(c_int) :: seq_id
      real(c_float) :: timestamp

      ! output
      integer(kind=c_int) :: fd

      type(C_PTR) :: ptr

   end type spectrum_request_f

   type :: polarisation_request_f
      ! request
      type(dataset), pointer :: item
      logical(kind=c_bool) :: keyframe
      integer(c_int) :: frame
      integer(c_int) :: pol_xmin, pol_xmax
      integer(c_int) :: pol_ymin, pol_ymax
      integer(c_int) :: pol_target

      ! response
      type(C_PTR) :: session
      integer(c_int) :: seq_id
      real(c_float) :: timestamp
      real(kind=8) :: t1
   end type polarisation_request_f

   type, bind(c) :: polarisation_fetch_f
      ! input
      type(c_ptr) :: datasetid
      integer(c_int) :: len

      integer(c_int) :: frame
      integer(c_int) :: pol_xmin, pol_xmax
      integer(c_int) :: pol_ymin, pol_ymax
      integer(c_int) :: pol_target

      ! output
      integer(kind=c_int) :: width, height

      ! to be filled in C
      type(C_PTR) :: intensity, angle
   end type polarisation_fetch_f

   type :: video_response_f
      type(C_PTR) :: session
      integer(c_int) :: seq_id
      real(c_float) :: timestamp, elapsed
      integer(kind=1), pointer :: pixels(:, :), mask(:, :)
   end type video_response_f

   type :: composite_video_response_f
      type(C_PTR) :: session
      integer(c_int) :: seq_id
      real(c_float) :: timestamp, elapsed
      integer(kind=1), pointer :: pixels(:, :, :)
   end type composite_video_response_f

   type, bind(c) :: video_request_f
      ! common variables for both single and composite videos
      integer(kind(composite)) :: video_type
      type(C_PTR) :: flux
      integer(kind=c_int) :: len
      integer(c_int) :: seq_id
      real(c_float) :: timestamp

      ! output (WebSocket session pointer)
      type(C_PTR) :: session

      ! input
      logical(kind=c_bool) :: keyframe
      integer(c_int) :: frame, plane, fill

      real(kind=c_float) dmin, dmax, dmedian
      real(kind=c_float) dmadN, dmadP

      integer(c_int) :: pol_xmin, pol_xmax
      integer(c_int) :: pol_ymin, pol_ymax
      integer(c_int) :: pol_target

      ! output
      integer(kind=c_int) :: width
      integer(kind=c_int) :: height
      logical(kind=c_bool) :: downsize

      type(C_PTR) :: ptr
   end type video_request_f

   type, bind(c) :: composite_video_request_f
      ! common variables for both single and composite videos
      integer(kind(composite)) :: video_type
      type(C_PTR) :: flux
      integer(kind=c_int) :: len
      integer(c_int) :: seq_id
      real(c_float) :: timestamp

      ! output (WebSocket session pointer)
      type(C_PTR) :: session

      ! input
      logical(kind=c_bool) :: keyframe
      integer(c_int) :: fill

      ! RGB channels (up to three)
      integer(c_int) :: va_count
      type(C_PTR) :: ptr(3)
      integer(c_int) :: frame(3), plane(3)
      real(kind=c_float) dmin(3), dmax(3), dmedian(3)
      real(kind=c_float) dmadN(3), dmadP(3)

      ! output
      integer(kind=c_int) :: width
      integer(kind=c_int) :: height
      logical(kind=c_bool) :: downsize
   end type composite_video_request_f

   type, bind(c) :: download_request_f
      ! input
      integer(c_int) :: x1, y1, x2, y2
      real(c_double) :: frame_start, frame_end, ref_freq

      ! output
      integer(kind=c_int) :: fd

      type(C_PTR) :: ptr

   end type download_request_f

   type, bind(c) :: pv_request_f
      ! input
      integer(c_int) :: x1, y1, x2, y2, plane
      integer(c_int) :: width, height
      real(c_double) :: frame_start, frame_end, ref_freq, deltaV
      logical(kind=c_bool) :: rest
      integer(c_int) :: seq_id
      real(c_float) :: timestamp

      ! RGB channels (up to three)
      integer(c_int) :: va_count
      type(C_PTR) :: ptr(3)

      ! output (WebSocket session pointer)
      type(C_PTR) :: session
   end type pv_request_f

   type, bind(c) :: cluster_pv_request_f
      ! input
      integer(c_int) :: x1, y1, x2, y2, first, last, plane
      integer(c_int) :: npoints

      ! output
      integer(kind=c_int) :: fd

      type(C_PTR) :: ptr

   end type cluster_pv_request_f

   type, bind(c) :: pv_request_t
      type(c_ptr) :: datasetid
      integer(c_int) :: len

      ! input parameters
      integer(c_int) :: x1, y1, x2, y2
      integer(c_int) :: first, last, plane

      ! output
      type(c_ptr) :: pv
      integer(c_int) :: npoints ! for cross-check (an array dimensions consistency check)
      logical(kind=c_bool) :: valid

   end type pv_request_t

   type :: pv_response_f
      type(C_PTR) :: session
      integer(c_int) :: seq_id
      real(c_float) :: timestamp
      integer(c_int) :: width, height
      real(kind=c_float) :: pmean, pstd, pmin, pmax
      integer(kind=c_int) :: xmin, xmax
      real(kind=c_double) :: vmin, vmax
      integer(kind=c_int) :: x1, y1, x2, y2
      real(kind=c_float), pointer :: pixels(:, :) => null() ! the PV diagram
   end type pv_response_f

   type, bind(c) :: video_fetch_f
      ! input
      type(c_ptr) :: datasetid
      integer(c_int) :: len
      logical(kind=c_bool) :: keyframe
      integer(c_int) :: frame, plane, fill

      ! tone mapping
      type(C_PTR) :: flux
      real(kind=c_float) :: dmin, dmax, dmedian
      real(kind=c_float) :: sensitivity, slope
      real(kind=c_float) :: white, black

      ! output
      integer(kind=c_int) :: width
      integer(kind=c_int) :: height
      logical(kind=c_bool) :: downsize

      ! to be filled in C
      type(C_PTR) :: pixels, mask
      logical(kind=c_bool) :: valid
   end type video_fetch_f

   type, bind(c) :: video_req_f
      ! input
      logical(kind=c_bool) :: keyframe
      integer(c_int) :: frame, plane, fill

      ! tone mapping
      type(C_PTR) :: flux
      integer(c_int) :: len
      real(kind=c_float) :: dmin, dmax, dmedian
      real(kind=c_float) :: sensitivity, slope
      real(kind=c_float) :: white, black

      ! output
      integer(kind=c_int) :: width
      integer(kind=c_int) :: height
      logical(kind=c_bool) :: downsize
      logical(kind=c_bool) :: mask
      integer(kind=c_int) :: fd
      type(C_PTR) :: ptr

   end type video_req_f

   type, bind(c) :: polarisation_req_f
      ! input
      integer(c_int) :: frame

      ! polarisation
      integer(c_int) :: pol_xmin, pol_xmax
      integer(c_int) :: pol_ymin, pol_ymax
      integer(c_int) :: pol_target

      ! output
      integer(kind=c_int) :: fd
      type(C_PTR) :: ptr

   end type polarisation_req_f

   !type fp16
   !    integer(kind=2), dimension(:, :), pointer :: ptr
   !end type fp16

   type array_ptr
      type(fixed_block), dimension(:, :), pointer :: ptr
   end type array_ptr

   type, bind(c) :: image_tone_mapping
      ! character(len=:), allocatable :: flux ! incompatible with bind(C)
      character(kind=c_char) :: flux(16)
      real(kind=c_float) :: pmin, pmax, pmedian
      real(kind=c_float) :: sensitivity, ratio_sensitivity
      real(kind=c_float) :: white, black
   end type image_tone_mapping

   type video_tone_mapping
      character(len=:), allocatable :: flux
      real(kind=c_float) :: dmin, dmax, dmedian
      real(kind=c_float) :: sensitivity, slope
      real(kind=c_float) :: white, black
   end type video_tone_mapping

   type, bind(C) :: mad_req_t
      type(c_ptr) :: datasetid
      integer(c_int) :: len

      ! the all-data median (input)
      real(c_float) :: dmedian(4)

      ! positive
      real(c_float) :: sumP(4)
      integer(c_int64_t) :: countP(4)

      ! negative
      real(c_float) :: sumN(4)
      integer(c_int64_t) :: countN(4)

      ! FITS cube range
      integer(c_int) :: first, last
   end type mad_req_t

   type, bind(C) :: inner_dims_req_t
      type(c_ptr) :: datasetid
      integer(c_int) :: len
      integer(c_int) :: width
      integer(c_int) :: height
   end type inner_dims_req_t

   type, bind(C) :: image_req_t
      type(c_ptr) :: datasetid
      integer(c_int) :: len
      type(c_ptr) :: pixels
      type(c_ptr) :: mask
      integer(c_int) :: width
      integer(c_int) :: height
      integer(c_int) :: no_planes
   end type image_req_t

   type, bind(C) :: image_spectrum_request_t
      type(c_ptr) :: datasetid
      integer(c_int) :: len
      ! input parameters
      logical(kind=c_bool) :: image
      integer(c_int) :: x1, y1, x2, y2, plane
      integer(kind(circle)) :: beam
      integer(kind(integrated)) :: intensity
      real(c_double) :: frame_start, frame_end, ref_freq
      real(c_float) :: median(4)

      ! outputs
      type(c_ptr) :: pixels
      type(c_ptr) :: mask
      type(c_ptr) :: spectrum

      integer(c_int) :: dimx
      integer(c_int) :: dimy
      integer(c_int) :: length
      integer(c_int) :: no_planes

      real(c_float) :: sumP(4), sumN(4)
      integer(c_int64_t) :: countP(4), countN(4)
      logical(kind=c_bool) :: valid
   end type image_spectrum_request_t

   type, bind(C) :: image_moment_request_t
      type(c_ptr) :: datasetid
      integer(c_int) :: len
      ! input parameters
      integer(c_int) :: x1, y1, x2, y2
      integer(kind(integrated)) :: intensity
      real(c_double) :: frame_start, frame_end, ref_freq, deltaV
      logical(kind=c_bool) :: rest

      ! outputs
      type(c_ptr) :: pixels_I
      type(c_ptr) :: pixels_Iv
      type(c_ptr) :: pixels_Iv2
      type(c_ptr) :: mask

      integer(c_int) :: dimx
      integer(c_int) :: dimy
   end type image_moment_request_t

   type, bind(C) :: resize_task_t
      integer(c_int) :: srcWidth, srcHeight
      integer(c_int) :: dstWidth, dstHeight
      type(C_PTR) :: pSrc, pDest
      integer(c_int) :: numLobes
   end type resize_task_t

   ! the leading members of the WCSLIB <struct wcsprm>, only used to read the number of axes
   type, bind(C) :: wcsprm_head_t
      integer(c_int) :: flag
      integer(c_int) :: naxis
   end type wcsprm_head_t

   type dataset
      character(kind=c_char), dimension(:), allocatable :: datasetid
      character(len=:), allocatable :: uri
      character(len=:), allocatable :: requested_flux ! as passed to <load_fits_file>
      ! the id will be made by hashing the dataset uri
      integer :: unit = -1! a FITS file handle
      integer(kind=8) :: filesize = -1

      ! FITS header values
      character(kind=c_char), dimension(:), allocatable :: hdr
      integer :: naxis = 0
      integer :: bitpix = 0
      integer naxes(4)
      character frameid*70, object*70, line*70, filter*70, date_obs*70
      character btype*70, bunit*70, radesys*70, specsys*70, timesys*70
      character ra*70, dec*70 ! Subaru HDS RA and DEC
      character cunit1*70, ctype1*70
      character cunit2*70, ctype2*70
      character cunit3*70, ctype3*70
      real(kind=8) :: ignrval
      real(kind=8) :: restfrq = 0.0
      real(kind=8) :: bmaj, bmin, bpa
      real(kind=8) :: crval1, cdelt1, crpix1
      real(kind=8) :: crval2, cdelt2, crpix2
      real(kind=8) :: crval3, cdelt3, crpix3
      real(kind=8) :: obsra, obsdec, datamin, datamax
      real(kind=8) :: cd1_1, cd1_2, cd2_1, cd2_2
      integer(kind=4) :: bin_fct1 = 1
      integer(kind=4) :: bin_fct2 = 1

      ! extras
      real(kind=8) :: frame_multiplier = 1.0
      logical :: has_velocity = .false.
      logical :: has_frequency = .false.

      ! derived values
      character(len=:), allocatable :: flux
      real(kind=c_float) dmin(4), dmax(4), dmedian(4)
      real(kind=c_float) dmad(4), dmadN(4), dmadP(4)
      real(kind=4), allocatable :: frame_min(:, :), frame_max(:, :), frame_median(:, :)
      real(kind=c_float), allocatable :: pixels(:, :, :)
      logical(kind=c_bool), allocatable :: mask(:, :)

      ! arrays holding pointers to compressed 2D intensity channels
      type(array_ptr), dimension(:, :), allocatable :: compressed ! IQUV Stokes parameters (depth, polarization), up to 4 channels

      logical :: is_stokes = .false.
      logical :: is_optical = .true.
      logical :: is_spectrum = .false.
      logical :: is_xray = .false.

      logical :: error = .false.
      logical :: read_error = .false. ! the FITS data could not be read (i.e. an incomplete file); always set together with <error>
      logical :: ok = .false.
      logical :: header = .false.
      logical :: image = .false.
      logical :: video = .false.

      ! mutexes
      type(c_pthread_mutex_t) :: header_mtx, ok_mtx, error_mtx, progress_mtx,&
      & image_mtx, video_mtx, timestamp_mtx, loading_mtx

      ! progress
      integer(8) :: start_time, timestamp, crate, cmax
      integer :: cursor = 1
      integer :: CHANNEL_BLOCK = 1
      integer(kind=8) :: progress = 0
      integer(kind=8) :: total = 0
      real :: elapsed = 0

      ! spectra
      real(kind=c_float), allocatable :: mean_spectrum(:, :)
      real(kind=c_float), allocatable :: integrated_spectrum(:, :)

      ! datasets opened from a URL will not be cached
      logical :: cache = .true. ! if true, the dataset will be cached

      ! reference counting
      integer :: ref = 1 ! start with 1 upon the initial allocation
      type(c_pthread_mutex_t) :: ref_mtx
   contains
      final :: close_fits_file
   end type dataset

   interface
      ! int get_physical_cores()
      integer(c_int) function get_physical_cores() BIND(C, name='get_physical_cores')
         use, intrinsic :: ISO_C_BINDING
         implicit none

      end function get_physical_cores

      ! int get_cluster_size()
      integer(c_int) function get_cluster_size() BIND(C, name='get_cluster_size')
         use, intrinsic :: ISO_C_BINDING
         implicit none

      end function get_cluster_size

      ! POSIX usleep
      ! int usleep(useconds_t useconds)
      function c_usleep(useconds) bind(c, name='usleep')
         import :: c_int, c_int32_t
         integer(kind=c_int32_t), value :: useconds
         integer(kind=c_int)            :: c_usleep
      end function c_usleep

      ! WCSLIB
      ! int wcspih (char *header, int nkeyrec, int relax, int ctrl, int *nreject, int *nwcs, struct wcsprm **wcs)
      function wcspih(header, nkeyrec, relax, ctrl, nreject, nwcs, wcs) bind(c, name='wcspih')
         import :: c_int, c_char, c_ptr
         implicit none
         character(kind=c_char), intent(in) :: header(*)
         integer(kind=c_int), value :: nkeyrec, relax, ctrl
         integer(kind=c_int), intent(out) :: nreject, nwcs
         type(c_ptr), intent(out) :: wcs
         integer(kind=c_int) :: wcspih
      end function wcspih

      ! int wcsvfree        (        int *         nwcs, struct wcsprm **         wcs )
      function wcsvfree(nwcs, wcs) bind(c, name='wcsvfree')
         import :: c_int, c_ptr
         implicit none
         integer(kind=c_int), intent(inout) :: nwcs
         type(c_ptr), intent(inout) :: wcs
         integer(kind=c_int) :: wcsvfree
      end function wcsvfree

      ! int wcsp2s        (        struct wcsprm *         wcs, int         ncoord, int         nelem, const double         pixcrd[], double         imgcrd[], double         phi[], double         theta[], double         world[], int         stat[] )
      function wcsp2s(wcs, ncoord, nelem, pixcrd, imgcrd, phi, theta, world, stat) bind(c, name='wcsp2s')
         import :: c_int, c_double, c_ptr
         implicit none
         type(c_ptr), value :: wcs
         integer(kind=c_int), intent(in), value :: ncoord, nelem
         real(kind=c_double), intent(in) :: pixcrd(*)
         real(kind=c_double), intent(out) :: imgcrd(*), phi(*), theta(*), world(*)
         integer(kind=c_int), intent(out) :: stat(*)
         integer(kind=c_int) :: wcsp2s
      end function wcsp2s

      ! custom bindings to POSIX threads
      function my_pthread_create(start_routine, arg, rc) bind(c, name='my_pthread_create')
         import :: c_int, c_ptr, c_funptr
         implicit none
         type(c_funptr), intent(in), value :: start_routine
         type(c_ptr), intent(in), value :: arg
         integer(kind=c_int), intent(out) :: rc
         type(c_ptr) :: my_pthread_create
      end function my_pthread_create

      function my_pthread_join(thread) bind(c, name='my_pthread_join')
         import :: c_int, c_ptr
         implicit none
         ! type(my_pthread_t), intent(in), value :: thread
         type(c_ptr), intent(in), value :: thread
         integer(kind=c_int)                  :: my_pthread_join
      end function my_pthread_join

      ! extern int my_pthread_create_detached(void *(*start_routine)(void *), void *arg)
      function my_pthread_create_detached(start_routine, arg) bind(c, name='my_pthread_create_detached')
         import :: c_int, c_ptr, c_funptr
         implicit none
         type(c_funptr), intent(in), value :: start_routine
         type(c_ptr), intent(in), value :: arg
         integer(c_int) :: my_pthread_create_detached
      end function my_pthread_create_detached

      ! glib hash table
      ! void insert_dataset(const char *datasetid, int len, void *item);
      subroutine insert_dataset(datasetid, len, item) BIND(C, name='insert_dataset')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len
         type(c_ptr), value :: item
      end subroutine insert_dataset

      ! void *get_dataset(const char *datasetid);
      type(c_ptr) function get_dataset(datasetid) BIND(C, name='get_dataset')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: datasetid(*)
      end function get_dataset

      ! void release_session(websocket_session *session);
      subroutine release_session(session) BIND(C, name='release_session')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: session
      end subroutine release_session

      ! void download_response(int fd, const char *filename);
      subroutine download_response(fd, filename) BIND(C, name='download_response')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(kind=c_int), value, intent(in) :: fd
         character(kind=c_char), intent(in) :: filename(*)

      end subroutine download_response

      ! int mkcache(const char *dir);
      integer(c_int) function mkcache(dir) BIND(C, name='mkcache')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: dir(*)

      end function mkcache

      ! void rmcache(const char *dir)
      subroutine rmcache(dir) BIND(C, name='rmcache')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: dir(*)

      end subroutine rmcache

      ! void cache_vote_begin(const char *datasetid, int len, void *item);
      subroutine cache_vote_begin(datasetid, len, item) BIND(C, name='cache_vote_begin')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len
         type(c_ptr), value :: item
      end subroutine cache_vote_begin

      ! int cache_vote_root(const char *datasetid, int len, int count, int depth);
      integer(c_int) function cache_vote_root(datasetid, len, count, depth) BIND(C, name='cache_vote_root')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len, count, depth
      end function cache_vote_root

      ! uint64_t cache_vote_token();
      integer(c_int64_t) function cache_vote_token() BIND(C, name='cache_vote_token')
         use, intrinsic :: ISO_C_BINDING
         implicit none
      end function cache_vote_token

      ! int cache_vote_client(char *root, char *datasetid, int len, int count, uint64_t token);
      integer(c_int) function cache_vote_client(root, datasetid, len, count, token) BIND(C, name='cache_vote_client')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: root
         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len, count
         integer(c_int64_t), value :: token
      end function cache_vote_client

      ! int cache_write_in_progress(const char *datasetid, int len);
      integer(c_int) function cache_write_in_progress(datasetid, len) BIND(C, name='cache_write_in_progress')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len
      end function cache_write_in_progress

      ! int cache_write_deferred(void *item);
      integer(c_int) function cache_write_deferred(item) BIND(C, name='cache_write_deferred')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: item
      end function cache_write_deferred

      ! void dataset_deleted(void *item);
      subroutine dataset_deleted(item) BIND(C, name='dataset_deleted')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: item
      end subroutine dataset_deleted

      ! int detach_dataset(const char *datasetid, int len, void *item);
      integer(c_int) function detach_dataset(datasetid, len, item) BIND(C, name='detach_dataset')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len
         type(c_ptr), value :: item
      end function detach_dataset

      ! int rename(const char *old, const char *new)
      integer(c_int) function rename_cache(old, new) BIND(C, name='rename')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: old(*), new(*)

      end function rename_cache

      ! int rdopen(const char *file);
      integer(c_int) function rdopen(file) BIND(C, name='rdopen')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: file(*)

      end function rdopen

      ! int wropen(const char *file);
      integer(c_int) function wropen(file) BIND(C, name='wropen')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: file(*)

      end function wropen

      ! int read_array(const char *file, void *dst, size_t frame_size)
      integer(c_int) function read_array(file, dst, frame_size)&
      &BIND(C, name='read_array')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: file(*)
         type(c_ptr), value :: dst
         integer(c_size_t), value, intent(in) :: frame_size
      end function read_array

      ! int write_array(const char *file, void *src, size_t frame_size)
      integer(c_int) function write_array(file, src, frame_size)&
      &BIND(C, name='write_array')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: file(*)
         type(c_ptr), value :: src
         integer(c_size_t), value, intent(in) :: frame_size
      end function write_array

      ! int read_frame(int fd, void *dst, int frame, int plane, size_t frame_size, int no_planes)
      integer(c_int) function read_frame(fd, dst, frame, plane, frame_size, no_planes)&
      &BIND(C, name='read_frame')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         type(c_ptr), value :: dst
         integer(c_int), value, intent(in) :: frame, plane, no_planes
         integer(c_size_t), value, intent(in) :: frame_size
      end function read_frame

      ! int write_frame(int fd, void *src, size_t frame_size)
      integer(c_int) function write_frame(fd, src, frame_size)&
      &BIND(C, name='write_frame')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         type(c_ptr), value :: src
         integer(c_size_t), value, intent(in) :: frame_size
      end function write_frame

      ! close(int fd);
      subroutine closefd(fd) BIND(C, name='close')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd

      end subroutine closefd

      subroutine write_csv_comments(fd, plane, is_stokes, no_planes, ra, dec, lng, lat, beam, beam_width, beam_height,&
      &cx, cy, dimx, dimy, deltaV, ref_freq, specsys) BIND(C, name='write_csv_comments')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, plane, no_planes
         logical(kind=c_bool), value :: is_stokes
         type(c_ptr), value :: ra, dec
         real(kind=c_double), value :: lng, lat
         integer(c_int), value :: beam
         real(kind=c_double), value :: beam_width, beam_height
         real(kind=c_float), value :: cx, cy
         integer(c_int), value :: dimx, dimy
         real(kind=c_double), value :: deltaV, ref_freq
         character(kind=c_char), intent(in) :: specsys(*)

      end subroutine write_csv_comments

      subroutine write_csv_row(fd, channel, f, v, intensity, int_type, rest, bunit, has_velocity, header) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, channel
         real(kind=c_double), value :: f, v
         real(kind=c_float), value :: intensity
         integer(c_int), value :: int_type
         character(kind=c_char), intent(in) :: bunit(*)
         logical(kind=c_bool), value :: rest, has_velocity, header

      end subroutine write_csv_row

      recursive subroutine fetch_inner_dimensions(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(inner_dims_req_t)
      end subroutine fetch_inner_dimensions

      recursive subroutine fetch_global_statistics(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(mad_req_t)
      end subroutine fetch_global_statistics

      recursive subroutine fetch_image(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(image_req_t)
      end subroutine fetch_image

      recursive subroutine fetch_video_frame(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(video_fetch_f)
      end subroutine fetch_video_frame

      recursive subroutine fetch_polarisation(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(polarisation_fetch_f)
      end subroutine fetch_polarisation

      recursive subroutine fetch_realtime_image_spectrum(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(image_spectrum_request_t)
      end subroutine fetch_realtime_image_spectrum

      recursive subroutine fetch_realtime_image_moments(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(image_moment_request_t)
      end subroutine fetch_realtime_image_moments

      recursive subroutine fetch_pv_diagram(arg) BIND(C)
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), intent(in), value :: arg   ! a pointer to type(pv_request_t)
      end subroutine fetch_pv_diagram

      subroutine fetch_channel_range(root, datasetid, len, start, end, no_planes, stride, status,&
      &frame_min, frame_max, frame_median,&
      &mean_spectrum, integrated_spectrum) BIND(C, name='fetch_channel_range')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: root
         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len, stride
         integer(c_int) :: start, end, no_planes, status
         type(c_ptr), value, intent(in) :: frame_min, frame_max, frame_median
         type(c_ptr), value, intent(in) :: mean_spectrum, integrated_spectrum

      end subroutine fetch_channel_range

      ! read FITS pixels without CFITSIO, returns 0 upon success
      integer(c_int) function read_fits_pixels(filename, offset, n, bitpix, bscale, bzero, dst)&
      & BIND(C, name='read_fits_pixels')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         character(kind=c_char), intent(in) :: filename(*)
         integer(c_int64_t), value :: offset, n
         integer(c_int), value :: bitpix
         real(c_double), value :: bscale, bzero
         real(c_float), intent(out) :: dst(*)
      end function read_fits_pixels

      ! tell the root node that a cluster node could not read the FITS data
      subroutine submit_read_error(root, datasetid, len) BIND(C, name='submit_read_error')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: root
         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len
      end subroutine submit_read_error

      integer(c_int) function submit_progress(root, datasetid, len, progress) BIND(C, name='submit_progress')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: root
         character(kind=c_char), intent(in) :: datasetid(*)
         integer(c_int), value :: len, progress

      end function submit_progress

      ! void close_pipe(int fd);
      subroutine close_pipe(fd) BIND(C, name='close_pipe')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(kind=c_int), value, intent(in) :: fd
      end subroutine close_pipe

      ! void free()
      subroutine free(ptr) BIND(C, name='free')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: ptr
      end subroutine free

      ! export uniform int polarisation_simd_3(uniform float pixels[], uniform unsigned int8 mask[], uniform int plane_offset, uniform int stride, uniform int range, uniform int i, uniform int j, uniform int xmax, uniform int ymax, uniform float res[])
      integer(c_int) function polarisation_simd_3(pixels, mask, plane_offset, stride, range, i, j, xmax, ymax, res)&
      & BIND(C, name='polarisation_simd_3')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: plane_offset, stride, range, i, j, xmax, ymax
         type(C_PTR), value, intent(in) :: res

      end function polarisation_simd_3

      ! export uniform int polarisation_simd_4(uniform float pixels[], uniform unsigned int8 mask[], uniform int plane_offset, uniform int stride, uniform int range, uniform int i, uniform int j, uniform int xmax, uniform int ymax, uniform float res[])
      integer(c_int) function polarisation_simd_4(pixels, mask, plane_offset, stride, range, i, j, xmax, ymax, res)&
      & BIND(C, name='polarisation_simd_4')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: plane_offset, stride, range, i, j, xmax, ymax
         type(C_PTR), value, intent(in) :: res

      end function polarisation_simd_4

      ! export uniform float brightness_ratio(uniform float pixels[], uniform float black, uniform float sensitivity, uniform int offset, uniform int total_size)
      real(c_float) function brightness_ratio(pixels, black, sensitivity, offset, total_size)&
      &BIND(C, name='brightness_ratio')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: pixels
         real(c_float), value, intent(in) :: black, sensitivity
         integer(c_int), value, intent(in) :: offset, total_size

      end function brightness_ratio

      ! export void  make_image_spectrumF32(uniform float src[], uniform float pixels[], uniform unsigned int8 mask[], uniform double ignrval, uniform double datamin, uniform double datamax,  uniform double cdelt3, uniform float res[], uniform int64 npixels)
      subroutine make_image_spectrumF32(src, pixels, mask, data_mask, ignrval, datamin, datamax, cdelt3, res, npixels)&
      & BIND(C, name='make_image_spectrumF32')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: src, pixels, mask, data_mask, res
         real(c_double), value, intent(in) :: ignrval, datamin, datamax, cdelt3
         integer(c_int64_t), value, intent(in) :: npixels

      end subroutine make_image_spectrumF32

      ! export void array_stat(uniform float pixels[], uniform float pmin[], uniform float pmax[], uniform float pmean[], uniform int64 npixels)
      subroutine array_stat(pixels, pmin, pmax, pmean, npixels) BIND(C, name='array_stat')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: pixels
         real(c_float), intent(inout) :: pmin, pmax, pmean
         integer(c_int64_t), value, intent(in) :: npixels

      end subroutine array_stat

      ! export void standardise_array(uniform float pixels[], uniform float pmean, uniform float pstd, uniform int64 npixels)
      subroutine standardise_array(pixels, pmean, pstd, npixels) BIND(C, name='standardise_array')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: pixels
         real(c_float), value, intent(in) :: pmean, pstd
         integer(c_int64_t), value, intent(in) :: npixels

      end subroutine standardise_array

      ! export uniform float array_std(uniform float pixels[], uniform float pmean, uniform int64 npixels)
      real(c_float) function array_std(pixels, pmean, npixels) BIND(C, name='array_std')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: pixels
         real(c_float), value, intent(in) :: pmean
         integer(c_int64_t), value, intent(in) :: npixels

      end function array_std

      ! export uniform float viewport_spectrum_rect(uniform struct fixed_block_t compressed[], uniform int width,, uniform int height,&
      ! uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform bool average, uniform double cdelt3)
      real(c_float) function viewport_spectrum_rect(compressed, width, height, pmin, pmax,&
      &x1, x2, y1, y2, average, cdelt3) BIND(C, name="viewport_spectrum_rect")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, average
         real(c_double), value, intent(in) :: cdelt3

      end function viewport_spectrum_rect

      ! export uniform float viewport_spectrum_circle(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform float cx, uniform float cy, uniform float r2, uniform bool average, uniform double cdelt3)
      real(c_float) function viewport_spectrum_circle(compressed, width, height, pmin, pmax,&
      &x1, x2, y1, y2, cx, cy, r2, average, cdelt3) BIND(C, name="viewport_spectrum_circle")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, average
         real(c_float), value, intent(in) :: cx, cy, r2
         real(c_double), value, intent(in) :: cdelt3

      end function viewport_spectrum_circle

      ! export uniform float viewport_image_spectrum_rect(uniform struct fixed_block_t compressed[],&
      ! uniform int width, uniform int height, uniform float pixels[], uniform unsigned int8 mask[], uniform int stride,&
      ! uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform int horizontal, uniform int vertical, uniform bool average, uniform double cdelt3,&
      ! uniform float median, uniform float sumP[], uniform int64 countP[], uniform float sumN[], uniform int64 countN[])
      real(c_float) function viewport_image_spectrum_rect(compressed, width, height, pmin, pmax, pixels, mask, &
      & stride, x1, x2, y1, y2, horizontal, vertical, average, cdelt3, median,&
      &sumP, countP, sumN, countN) BIND(C, name="viewport_image_spectrum_rect")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         ! passed by value
         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: stride
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, horizontal, vertical, average
         real(c_double), value, intent(in) :: cdelt3
         real(c_float), value, intent(in) :: median

         ! passed by reference
         real(c_float), intent(inout) :: sumP, sumN
         integer(c_int64_t), intent(inout) :: countP, countN

      end function viewport_image_spectrum_rect

      ! export uniform float viewport_image_spectrum_circle(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform float view_pixels[], uniform bool view_mask[], uniform int stride, uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform int horizontal, uniform int vertical, uniform float cx, uniform float cy, uniform float r2, uniform bool average, uniform double cdelt3)
      real(c_float) function viewport_image_spectrum_circle(compressed, width, height, pmin, pmax, pixels, mask, &
      &stride, x1, x2, y1, y2, horizontal, vertical, cx, cy, r2, average, cdelt3) BIND(C, name="viewport_image_spectrum_circle")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: stride
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, horizontal, vertical, average
         real(c_float), value, intent(in) :: cx, cy, r2
         real(c_double), value, intent(in) :: cdelt3

      end function viewport_image_spectrum_circle

      ! export void viewport_moment_map_1_rect(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform float pmin, uniform float pmax, uniform float view_I[], uniform float view_Iv[], uniform bool view_mask[], uniform int stride, uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform int horizontal, uniform int vertical, uniform double velocity)
      subroutine viewport_moment_map_1_rect(compressed, width, height, pmin, pmax, view_I, view_Iv, view_mask, stride,&
      &x1, x2, y1, y2, horizontal, vertical, velocity) BIND(C, name="viewport_moment_map_1_rect")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         type(C_PTR), value, intent(in) :: view_I, view_Iv, view_mask
         integer(c_int), value, intent(in) :: stride
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, horizontal, vertical
         real(c_double), value, intent(in) :: velocity
      end subroutine viewport_moment_map_1_rect

      ! export void viewport_moment_map_2_rect(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform float pmin, uniform float pmax, uniform float view_I[], uniform float view_Iv[], uniform float view_Iv2[], uniform bool view_mask[], uniform int stride, uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform int horizontal, uniform int vertical, uniform double velocity)
      subroutine viewport_moment_map_2_rect(compressed, width, height, pmin, pmax, view_I, view_Iv, view_Iv2, view_mask,&
      & stride, x1, x2, y1, y2, horizontal, vertical, velocity) BIND(C, name="viewport_moment_map_2_rect")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         type(C_PTR), value, intent(in) :: view_I, view_Iv, view_Iv2, view_mask
         integer(c_int), value, intent(in) :: stride
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, horizontal, vertical
         real(c_double), value, intent(in) :: velocity
      end subroutine viewport_moment_map_2_rect

      ! export void viewport_moment_map_8_rect(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform float pmin, uniform float pmax, uniform float view_I[], uniform bool view_mask[], uniform int stride, uniform int x1, uniform int x2, uniform int y1, uniform int y2, uniform int horizontal, uniform int vertical)
      subroutine viewport_moment_map_8_rect(compressed, width, height, pmin, pmax, view_I, view_mask, stride,&
      &x1, x2, y1, y2, horizontal, vertical) BIND(C, name="viewport_moment_map_8_rect")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: pmin, pmax
         type(C_PTR), value, intent(in) :: view_I, view_mask
         integer(c_int), value, intent(in) :: stride
         integer(c_int), value, intent(in) :: x1, x2, y1, y2, horizontal, vertical
      end subroutine viewport_moment_map_8_rect

      ! export void make_global_statistics(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform float median, uniform float sumP[], uniform int64 countP[], uniform float sumN[], uniform int64 countN[])
      subroutine make_global_statistics(compressed, width, height, median,&
      &sumP, countP, sumN, countN) BIND(C, name="make_global_statistics")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         ! passed by value
         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         real(c_float), value, intent(in) :: median

         ! passed by reference
         real(c_float), intent(inout) :: sumP, sumN
         integer(c_int64_t), intent(inout) :: countP, countN

      end subroutine make_global_statistics

      ! export void make_video_frame_fixed_linear(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float black, uniform float slope, uniform int fill)
      subroutine make_video_frame_fixed_linear(compressed, width, height,&
      &dst_luma, dst_mask, stride, black, slope, fill) BIND(C, name="make_video_frame_fixed_linear")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: black, slope
         integer(c_int), value, intent(in) :: fill

      end subroutine make_video_frame_fixed_linear

      ! export void make_video_frame_fixed_linear_threaded(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float black, uniform float slope, uniform int fill, uniform int start, uniform int work_size)
      subroutine make_video_frame_fixed_linear_threaded(compressed, width, height,&
      &dst_luma, dst_mask, stride, black, slope, fill, start, work_size) BIND(C, name="make_video_frame_fixed_linear_threaded")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: black, slope
         integer(c_int), value, intent(in) :: fill
         integer(c_int), value, intent(in) :: start, work_size

      end subroutine make_video_frame_fixed_linear_threaded

      ! export void make_video_frame_fixed_logistic(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float median, uniform float sensitivity, uniform int fill)
      subroutine make_video_frame_fixed_logistic(compressed, width, height,&
      &dst_luma, dst_mask, stride, median, sensitivity, fill) BIND(C, name="make_video_frame_fixed_logistic")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: median, sensitivity
         integer(c_int), value, intent(in) :: fill

      end subroutine make_video_frame_fixed_logistic

      ! export void make_video_frame_fixed_logistic_threaded(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float median, uniform float sensitivity, uniform int fill, uniform int start, uniform int work_size)
      subroutine make_video_frame_fixed_logistic_threaded(compressed, width, height,&
      &dst_luma, dst_mask, stride, median, sensitivity, fill, start, work_size)&
      & BIND(C, name="make_video_frame_fixed_logistic_threaded")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: median, sensitivity
         integer(c_int), value, intent(in) :: fill
         integer(c_int), value, intent(in) :: start, work_size

      end subroutine make_video_frame_fixed_logistic_threaded

      ! export void make_video_frame_fixed_ratio(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float black, uniform float sensitivity, uniform int fill)
      subroutine make_video_frame_fixed_ratio(compressed, width, height,&
      &dst_luma, dst_mask, stride, black, sensitivity, fill) BIND(C, name="make_video_frame_fixed_ratio")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: black, sensitivity
         integer(c_int), value, intent(in) :: fill

      end subroutine make_video_frame_fixed_ratio

      ! export void make_video_frame_fixed_ratio_threaded(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float black, uniform float sensitivity, uniform int fill, uniform int start, uniform int work_size)
      subroutine make_video_frame_fixed_ratio_threaded(compressed, width, height, dst_luma, dst_mask,&
      &stride, black, sensitivity, fill, start, work_size) BIND(C, name="make_video_frame_fixed_ratio_threaded")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: black, sensitivity
         integer(c_int), value, intent(in) :: fill
         integer(c_int), value, intent(in) :: start, work_size

      end subroutine make_video_frame_fixed_ratio_threaded

      ! export void make_video_frame_fixed_square(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float black, uniform float sensitivity, uniform int fill)
      subroutine make_video_frame_fixed_square(compressed, width, height,&
      &dst_luma, dst_mask, stride, black, sensitivity, fill) BIND(C, name="make_video_frame_fixed_square")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: black, sensitivity
         integer(c_int), value, intent(in) :: fill

      end subroutine make_video_frame_fixed_square

      ! export void make_video_frame_fixed_square_threaded(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float black, uniform float sensitivity, uniform int fill, uniform int start, uniform int work_size)
      subroutine make_video_frame_fixed_square_threaded(compressed, width, height,&
      &dst_luma, dst_mask, stride, black, sensitivity, fill, start, work_size)&
      & BIND(C, name="make_video_frame_fixed_square_threaded")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: black, sensitivity
         integer(c_int), value, intent(in) :: fill
         integer(c_int), value, intent(in) :: start, work_size

      end subroutine make_video_frame_fixed_square_threaded

      ! export void make_video_frame_fixed_legacy(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float dmin, uniform float dmax, uniform float lmin, uniform float lmax, uniform int fill)
      subroutine make_video_frame_fixed_legacy(compressed, width, height,&
      &dst_luma, dst_mask, stride, dmin, dmax, lmin, lmax, fill) BIND(C, name="make_video_frame_fixed_legacy")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: dmin, dmax, lmin, lmax
         integer(c_int), value, intent(in) :: fill

      end subroutine make_video_frame_fixed_legacy

      ! export void make_video_frame_fixed_legacy_threaded(uniform struct fixed_block_t compressed[], uniform int width, uniform int height, uniform unsigned int8 dst_luma[], uniform unsigned int8 dst_mask[], uniform int stride, uniform float dmin, uniform float dmax, uniform float lmin, uniform float lmax, uniform int fill, uniform int start, uniform int work_size)
      subroutine make_video_frame_fixed_legacy_threaded(compressed, width, height,&
      &dst_luma, dst_mask, stride, dmin, dmax, lmin, lmax, fill, start, work_size)&
      & BIND(C, name="make_video_frame_fixed_legacy_threaded")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value, intent(in) :: compressed
         integer(c_int), value, intent(in) :: width, height
         type(C_PTR), value, intent(in) :: dst_luma, dst_mask
         integer(c_int), value, intent(in) :: stride
         real(c_float), value, intent(in) :: dmin, dmax, lmin, lmax
         integer(c_int), value, intent(in) :: fill
         integer(c_int), value, intent(in) :: start, work_size

      end subroutine make_video_frame_fixed_legacy_threaded

      ! export uniform float correlationSIMD(uniform float theta, uniform float b, uniform float w, uniform float gamma, uniform float mu, uniform float pixels[], uniform unsigned int8 mask[], uniform int dimx, uniform int dimy)
      real(c_float) function CorrelationSIMD(theta, b, w, gamma, mu, pixels, mask, dimx, dimy) BIND(C, name="CorrelationSIMD")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         real(c_float), value, intent(in) :: theta, b, w, gamma, mu
         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: dimx, dimy

      end function CorrelationSIMD

      ! export uniform float WindowSIMDErr(uniform float theta, uniform float w, uniform float mu, uniform float sigma, uniform float pixels[], uniform unsigned int8 mask[], uniform int dimx, uniform int dimy)
      real(c_float) function WindowSIMDErr(theta, w, mu, sigma, pixels, mask, dimx, dimy) BIND(C, name="WindowSIMDErr")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         real(c_float), value, intent(in) :: theta, w, mu, sigma
         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: dimx, dimy

      end function WindowSIMDErr

      ! export void hds_image_spectrum_x(uniform float x0, uniform float y0, uniform float theta, uniform float pixels[], uniform unsigned int8 mask[], uniform int dimx, uniform int dimy, uniform float outspec[], uniform unsigned int8 outmask[], uniform unsigned int8 valid[])
      subroutine hds_image_spectrum_x(x0, y0, theta, pixels, mask, dimx, dimy, outspec, outmask, valid)&
      & BIND(C, name="hds_image_spectrum_x")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         real(c_float), value, intent(in) :: x0, y0, theta
         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: dimx, dimy
         type(C_PTR), value, intent(in) :: outspec, outmask, valid

      end subroutine hds_image_spectrum_x

      ! export void hds_image_spectrum_y(uniform int x1, uniform int x2, uniform float x0, uniform float y0, uniform float theta, uniform float pixels[], uniform unsigned int8 mask[], uniform int dimx, uniform int dimy, uniform float outspec[], uniform unsigned int8 outmask[], uniform unsigned int8 valid[])
      subroutine hds_image_spectrum_y(x1, x2, x0, y0, theta, pixels, mask, dimx, dimy, outspec, outmask, valid)&
      & BIND(C, name="hds_image_spectrum_y")
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: x1, x2
         real(c_float), value, intent(in) :: x0, y0, theta
         type(C_PTR), value, intent(in) :: pixels, mask
         integer(c_int), value, intent(in) :: dimx, dimy
         type(C_PTR), value, intent(in) :: outspec, outmask, valid

      end subroutine hds_image_spectrum_y

      ! resizeLanczos(Ipp32f *pSrc, int srcWidth, int srcHeight, Ipp32f *pDest, int dstWidth, int dstHeight, int numLobes)
      subroutine resizeLanczos(pSrc, srcWidth, srcHeight, pDest, dstWidth, dstHeight, numLobes) BIND(C, name='resizeLanczos')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: srcWidth, srcHeight
         integer(c_int), value, intent(in) :: dstWidth, dstHeight
         type(C_PTR), value, intent(in) :: pSrc, pDest
         integer(c_int), value, intent(in) :: numLobes
      end subroutine resizeLanczos

      ! resizeSuper(Ipp32f *pSrc, int srcWidth, int srcHeight, Ipp32f *pDest, int dstWidth, int dstHeight)
      subroutine resizeSuper(pSrc, srcWidth, srcHeight, pDest, dstWidth, dstHeight) BIND(C, name='resizeSuper')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: srcWidth, srcHeight
         integer(c_int), value, intent(in) :: dstWidth, dstHeight
         type(C_PTR), value, intent(in) :: pSrc, pDest
      end subroutine resizeSuper

      ! resizeNearest(Ipp8u *pSrc, int srcWidth, int srcHeight, Ipp8u *pDest, int dstWidth, int dstHeight)
      subroutine resizeNearest(pSrc, srcWidth, srcHeight, pDest, dstWidth, dstHeight) BIND(C, name='resizeNearest')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: srcWidth, srcHeight
         integer(c_int), value, intent(in) :: dstWidth, dstHeight
         type(C_PTR), value, intent(in) :: pSrc, pDest
      end subroutine resizeNearest

      subroutine write_json(fd, json) BIND(C, name='write_json')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         type(C_PTR), value :: json
      end subroutine write_json

      ! void delete_json(GString *json)
      subroutine delete_json(json) BIND(C, name='delete_json')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
      end subroutine delete_json

      subroutine write_header(fd, json_str, str_len) BIND(C, name='write_header')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, str_len
         character(kind=c_char), intent(in) :: json_str(*)
      end subroutine write_header

      ! void write_image_spectrum(int fd, int no_planes, struct image_tone_mapping_type *tone, int width, int height, int precision, const float *restrict pixels, const bool *restrict mask);
      subroutine write_image_spectrum(fd, no_planes, tone, width, height, precision, pixels, mask)&
      &BIND(C, name='write_image_spectrum')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, no_planes, width, height, precision
         type(C_PTR), value :: pixels, mask, tone
      end subroutine write_image_spectrum

      ! void write_pv_diagram(int fd, int width, int height, int precision, const float *restrict pv, const float pmean, const float pstd, const float pmin, const float pmax, const int xmin, const int xmax, const double vmin, const double vmax, const int x1, const int y1, const int x2, const int y2);
      subroutine write_pv_diagram(fd, width, height, precision, pv, pmean, pstd, pmin, pmax, xmin, xmax, vmin, vmax,&
      & x1, y1, x2, y2) BIND(C, name='write_pv_diagram')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, width, height, precision
         real(kind=c_float), value, intent(in) :: pmean, pstd, pmin, pmax
         integer(kind=c_int), value, intent(in) :: xmin, xmax
         real(kind=c_double), value, intent(in) :: vmin, vmax
         integer(kind=c_int), value, intent(in) :: x1, y1, x2, y2
         type(C_PTR), value :: pv
      end subroutine write_pv_diagram

      ! void write_composite_pv_diagram(int fd, int width, int height, int precision, const float *restrict pv, const float *restrict pmean, const float *restrict pstd, const float *restrict pmin, const float *restrict pmax, const int xmin, const int xmax, const double vmin, const double vmax, const int x1, const int y1, const int x2, const int y2, int va_count);
      subroutine write_composite_pv_diagram(fd, width, height, precision, pv, pmean, pstd, pmin, pmax, xmin, xmax, vmin, vmax,&
      & x1, y1, x2, y2, va_count) BIND(C, name='write_composite_pv_diagram')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, width, height, precision, va_count
         type(C_PTR), value :: pmean, pstd, pmin, pmax
         integer(kind=c_int), value, intent(in) :: xmin, xmax
         real(kind=c_double), value, intent(in) :: vmin, vmax
         integer(kind=c_int), value, intent(in) :: x1, y1, x2, y2
         type(C_PTR), value :: pv
      end subroutine write_composite_pv_diagram

      ! void write_polarisation(int fd, int width, int height, int pol_target, const float *restrict intensity, const float *restrict angle, int precision)
      subroutine write_polarisation(fd, width, height, pol_target, intensity, angle, precision)&
      & BIND(C, name='write_polarisation')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, width, height, pol_target, precision
         type(C_PTR), value :: intensity, angle
      end subroutine write_polarisation

      ! void write_ws_pv_diagram(websocket_session *session, const int *seq_id, const float *timestamp, int width, int height, int precision, const float *restrict pv, const float pmean, const float pstd, const float pmin, const float pmax, const int xmin, const int xmax, const double vmin, const double vmax, const int x1, const int y1, const int x2, const int y2);
      subroutine write_ws_pv_diagram(session, seq_id, timestamp, width, height, precision, pv, pmean, pstd, pmin, pmax,&
      & xmin, xmax, vmin, vmax, x1, y1, x2, y2) BIND(C, name='write_ws_pv_diagram')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp
         integer(c_int), value, intent(in) :: width, height, precision
         real(kind=c_float), value, intent(in) :: pmean, pstd, pmin, pmax
         integer(kind=c_int), value, intent(in) :: xmin, xmax
         real(kind=c_double), value, intent(in) :: vmin, vmax
         integer(kind=c_int), value, intent(in) :: x1, y1, x2, y2
         type(C_PTR), value :: pv
      end subroutine write_ws_pv_diagram

      ! void write_ws_composite_pv_diagram(websocket_session *session, const int *seq_id, const float *timestamp, int width, int height, int precision, const float *restrict pv, const float *restrict pmean, const float *restrict pstd, const float *restrict pmin, const float *restrict pmax, const int xmin, const int xmax, const double vmin, const double vmax, const int x1, const int y1, const int x2, const int y2, int va_count);
      subroutine write_ws_composite_pv_diagram(session, seq_id, timestamp, width, height, precision, pv, pmean, pstd, pmin, pmax,&
      & xmin, xmax, vmin, vmax, x1, y1, x2, y2, va_count) BIND(C, name='write_ws_composite_pv_diagram')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp
         integer(c_int), value, intent(in) :: width, height, precision, va_count
         type(C_PTR), value :: pmean, pstd, pmin, pmax
         integer(kind=c_int), value, intent(in) :: xmin, xmax
         real(kind=c_double), value, intent(in) :: vmin, vmax
         integer(kind=c_int), value, intent(in) :: x1, y1, x2, y2
         type(C_PTR), value :: pv
      end subroutine write_ws_composite_pv_diagram

      ! void write_elapsed(int fd, const float* elapsed)
      subroutine write_elapsed(fd, elapsed) BIND(C, name='write_elapsed')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         real(c_float), intent(in) :: elapsed
      end subroutine write_elapsed

      ! void write_partial_statistics(int fd, const float *sumP, &
      ! const int64_t *countP, const float *sumN, const int64_t *countN)
      subroutine write_partial_statistics(fd, sumP, countP, sumN, countN)&
      & BIND(C, name='write_partial_statistics')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         real(c_float), intent(in) :: sumP(4), sumN(4)
         integer(c_int64_t), intent(in) :: countP(4), countN(4)
      end subroutine write_partial_statistics

      ! void write_statistics(int fd, float *dmin, float *dmax, float *dmedian, float *dmadN, float *dmadP)
      subroutine write_statistics(fd, dmin, dmax, dmedian, dmadN, dmadP)&
      & BIND(C, name='write_statistics')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         real(c_float), intent(in) :: dmin(4), dmax(4), dmedian(4), dmadN(4), dmadP(4)
      end subroutine write_statistics

      subroutine write_spectrum(fd, no_planes, spectrum, n, prec) BIND(C, name='write_spectrum')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, no_planes, n, prec
         type(C_PTR), value, intent(in) :: spectrum
      end subroutine write_spectrum

      ! void write_ws_spectrum(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, const float *spectrum, int n, int precision)
      subroutine write_ws_spectrum(session, seq_id, timestamp, elapsed, spectrum, n, precision)&
      & BIND(C, name='write_ws_spectrum')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed
         type(C_PTR), value :: spectrum
         integer(c_int), value, intent(in) :: n, precision
      end subroutine write_ws_spectrum

      ! void write_ws_hds_spectra(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, const float *restrict xspec, const bool *restrict xmask, int xlen, const float *restrict yspec, const bool *restrict ymask, int ylen, const int *x, const int *y, const float *theta, int precision);
      subroutine write_ws_hds_spectra(session, seq_id, timestamp, elapsed, xspec, xmask, xlen, yspec, ymask, ylen,&
      &x, y, theta, precision)&
      & BIND(C, name='write_ws_hds_spectra')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed, theta
         type(C_PTR), value :: xspec, xmask, yspec, ymask
         integer(c_int), intent(in) :: x, y
         integer(c_int), value, intent(in) :: xlen, ylen, precision
      end subroutine write_ws_hds_spectra

      subroutine write_histogram(fd, histogram, n) BIND(C, name='write_histogram')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, n
         type(C_PTR), value, intent(in) :: histogram
      end subroutine write_histogram

      ! void write_viewport(int fd, int width, int height, const float *pixels, const bool *mask)
      subroutine write_viewport(fd, width, height, pixels, mask, precision) BIND(C, name='write_viewport')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd, width, height, precision
         type(C_PTR), value :: pixels, mask

      end subroutine write_viewport

      ! void write_ws_viewport(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, int width, int height, const float *restrict pixels, const bool *restrict mask, int precision)
      subroutine write_ws_viewport(session, seq_id, timestamp, elapsed, width, height, pixels, mask, precision)&
      & BIND(C, name='write_ws_viewport')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed
         integer(c_int), value, intent(in) :: width, height, precision
         type(C_PTR), value :: pixels, mask
      end subroutine write_ws_viewport

      ! void write_ws_json_polarisation(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, GString *json);
      subroutine write_ws_json_polarisation(session, seq_id, timestamp, elapsed, json)&
      & BIND(C, name='write_ws_json_polarisation')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed
         type(C_PTR), value :: json
      end subroutine write_ws_json_polarisation

      ! void write_ws_polarisation(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, int width, int height, int pol_target, const float *restrict intensity, const float *restrict angle, int precision);
      subroutine write_ws_polarisation(session, seq_id, timestamp, elapsed, width, height, pol_target,&
      & intensity, angle, precision) BIND(C, name='write_ws_polarisation')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed
         integer(c_int), value, intent(in) :: width, height, pol_target
         type(C_PTR), value :: intensity, angle
         integer(c_int), value, intent(in) :: precision
      end subroutine write_ws_polarisation

      ! void write_ws_video(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, const uint8_t *restrict pixels, const uint8_t *restrict mask);
      subroutine write_ws_video(session, seq_id, timestamp, elapsed, pixels, mask)&
      & BIND(C, name='write_ws_video')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed
         type(C_PTR), value :: pixels, mask
      end subroutine write_ws_video

      ! void write_ws_composite_video(websocket_session *session, const int *seq_id, const float *timestamp, const float *elapsed, const uint8_t *restrict pixels, size_t no_pixels);
      subroutine write_ws_composite_video(session, seq_id, timestamp, elapsed, pixels, no_pixels)&
      & BIND(C, name='write_ws_composite_video')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(C_PTR), value :: session
         integer(c_int), intent(in) :: seq_id
         real(c_float), intent(in) :: timestamp, elapsed
         type(C_PTR), value :: pixels
         integer(c_size_t), value, intent(in) :: no_pixels
      end subroutine write_ws_composite_video

      ! size_t chunked_write(int fd, const char *src, size_t n)
      integer(kind=c_size_t) function chunked_write(fd, src, n) BIND(C, name='chunked_write')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         integer(c_int), value, intent(in) :: fd
         type(C_PTR), value, intent(in) :: src
         integer(c_size_t), value, intent(in) :: n
      end function chunked_write

      ! glib functions
      !  GString *begin_json()
      type(C_PTR) function begin_json() BIND(C, name='begin_json')
         use, intrinsic :: ISO_C_BINDING
         implicit none
      end function begin_json

      ! void end_json(GString *json)
      subroutine end_json(json) BIND(C, name='end_json')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
      end subroutine end_json

      ! begin_json_array(GString *json, char *key)
      subroutine begin_json_array(json, key) BIND(C, name='begin_json_array')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*)
      end subroutine begin_json_array

      ! void end_json_array(GString *json, int count)
      subroutine end_json_array(json, count) BIND(C, name='end_json_array')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         integer(c_int), value, intent(in) :: count
      end subroutine end_json_array

      ! add_json_polarisation_entry(GString *json, float x, float y, float intensity, float angle)
      subroutine add_json_polarisation_entry(json, x, y, intensity, angle) BIND(C, name='add_json_polarisation_entry')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         real(kind=c_float), value, intent(in) :: x, y, intensity, angle
      end subroutine add_json_polarisation_entry

      ! void add_json_integer(GString *json, char *key, int val)
      subroutine add_json_integer(json, key, val) BIND(C, name='add_json_integer')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*)
         integer(c_int), value, intent(in) :: val
      end subroutine add_json_integer

      ! void add_json_integer_array(GString *json, char *key, int *val, int n)
      subroutine add_json_integer_array(json, key, val, n) BIND(C, name='add_json_integer_array')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json, val
         character(kind=c_char), intent(in) :: key(*)
         integer(c_int), value, intent(in) :: n
      end subroutine add_json_integer_array

      ! void add_json_string(GString *json, char *key, char *val)
      subroutine add_json_string(json, key, val) BIND(C, name='add_json_string')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*), val(*)
      end subroutine add_json_string

      ! void add_json_long(GString *json, char *key, long val)
      subroutine add_json_long(json, key, val) BIND(C, name='add_json_long')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*)
         integer(c_long), value, intent(in) :: val
      end subroutine add_json_long

      ! void add_json_float(GString *json, char *key, float val)
      subroutine add_json_float(json, key, val) BIND(C, name='add_json_real')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*)
         real(kind=c_float), value, intent(in) :: val
      end subroutine add_json_float

      ! void add_json_double(GString *json, char *key, double val)
      subroutine add_json_double(json, key, val) BIND(C, name='add_json_double')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*)
         real(kind=c_double), value, intent(in) :: val
      end subroutine add_json_double

      ! void add_json_logical(GString *json, char *key, bool val)
      subroutine add_json_logical(json, key, val) BIND(C, name='add_json_logical')
         use, intrinsic :: ISO_C_BINDING
         implicit none

         type(c_ptr), value :: json
         character(kind=c_char), intent(in) :: key(*)
         logical(kind=c_bool), value, intent(in) :: val
      end subroutine add_json_logical

   end interface

contains
   subroutine close_fits_file(item)
      type(dataset) :: item
      integer :: status
      integer(kind=c_int) :: rc

      ! there is nothing to do if the FITS file has never been opened
      if (item%unit .eq. -1) return

      print *, item%datasetid, ': closing the FITS file unit:', item%unit

      rc = c_pthread_mutex_lock(file_unit_mtx)

      ! CFITSIO does nothing if the status is already positive on entry, which would leak the unit
      status = 0; call ftclos(item%unit, status)
      status = 0; call ftfiou(item%unit, status)

      rc = c_pthread_mutex_unlock(file_unit_mtx)

      item%unit = -1

   end subroutine close_fits_file

   subroutine init_fortran() BIND(C, name='init_fortran')
      use, intrinsic :: iso_c_binding
      implicit none

      integer rc

      rc = c_pthread_mutex_init(file_unit_mtx, c_null_ptr)
   end subroutine init_fortran

   subroutine cleanup_fortran() BIND(C, name='cleanup_fortran')
      use, intrinsic :: iso_c_binding
      implicit none

      integer rc

      rc = c_pthread_mutex_destroy(file_unit_mtx)
   end subroutine cleanup_fortran

   subroutine msleep(millisec)
      integer, intent(in) :: millisec
      integer(c_int) :: ierr

      !! Linux, Unix, MacOS, MSYS2, ...
      ierr = c_usleep(int(millisec*1000, c_int))
      if (ierr /= 0) print *, 'problem with usleep() system call'

   end subroutine msleep

   !   "Convert an integer to string."
   character(len=16) pure function str(k)
      integer, intent(in) :: k
      write (str, *) k
      str = adjustl(str)
   end function str

   ! int dataset_timeout(void *ptr, int timeout);
   integer(kind=c_int) function dataset_timeout(ptr, timeout) BIND(C, name='dataset_timeout')
      implicit none

      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int), intent(in), value :: timeout

      integer(8) finish
      integer rc
      real elapsed

      ! by default there is no timeout
      dataset_timeout = 0

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! remove datasets with errors only after a 1 minute delay
      ! so that <get_image_spectrum> gets a chance to reply with http_not_found()
      if (get_error_status(ptr) .eq. 1) then
         ! lock the mutex
         rc = c_pthread_mutex_lock(item%timestamp_mtx)

         ! take a time measurement
         call system_clock(finish)
         elapsed = real(finish - item%timestamp)/real(item%crate)

         if (elapsed .gt. 60) then
            print *, item%datasetid, ': dataset has been in error state for more than 60 seconds. Removing it.'
            dataset_timeout = 1
         end if

         ! unlock the mutex
         rc = c_pthread_mutex_unlock(item%timestamp_mtx)

         return
      end if

      ! the dataset has not been loaded yet
      if (get_ok_status(ptr) .eq. 0) then
         dataset_timeout = 0
         return
      end if

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%timestamp_mtx)

      ! take a time measurement
      call system_clock(finish)
      elapsed = real(finish - item%timestamp)/real(item%crate)

      if (elapsed .gt. timeout) then
         print *, item%datasetid, ': dataset has been in cache for more than ', timeout, ' seconds. Removing it.'
         dataset_timeout = 1
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%timestamp_mtx)

      return
   end function dataset_timeout

   subroutine delete_dataset(ptr, dir, len, threshold) BIND(C, name='delete_dataset')
      implicit none

      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_size_t), intent(in), value :: len
      integer(kind=c_int), intent(in), value :: threshold
      character(kind=c_char), dimension(len), intent(in) :: dir

      ! handle hierarchical cache
      character(len=:), allocatable :: cache
      integer :: cache_idx, cache_len, num_cache_entries
      integer(kind=8) :: cache_threshold

      character(len=:), allocatable :: file, tmp_cache
      logical :: file_exists, bSuccess, bWrite

      integer :: i, j, rc, status
      integer :: ios
      integer :: index_unit
      integer(kind=c_int) :: data_unit
      integer(kind=c_size_t) :: array_size
      character(256) :: iomsg

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the loading mutex
      rc = c_pthread_mutex_lock(item%loading_mtx)

      ! lock the ref. mutex and decrement the reference count
      rc = c_pthread_mutex_lock(item%ref_mtx)

      item%ref = item%ref - 1

      if (item%ref .gt. 0) then
         print *, item%datasetid, ': dataset has ', item%ref, ' reference(s), not deleting it.'

         ! an expired dataset held by a session: by the time it is released the other cluster nodes might have
         ! shared out the channels again, so these ones must not end up in the cache
         if (cache_write_deferred(ptr) .ne. 0 .and. get_cluster_size() .gt. 0) item%cache = .false.

         rc = c_pthread_mutex_unlock(item%ref_mtx)
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      if (item%ref .lt. 0) then
         print *, item%datasetid, ': dataset has ', item%ref, ' reference(s), something is wrong.'
      end if

      ! unlock the ref. mutex
      rc = c_pthread_mutex_unlock(item%ref_mtx)

      file = ''
      cache_len = 0

      ! files over this threshold will be put into the fast cache preferentially
      cache_threshold = int(threshold, kind=8)*(1024**3)! [GiB]

      ! destroy mutexes
      rc = c_pthread_mutex_destroy(item%header_mtx)
      rc = c_pthread_mutex_destroy(item%error_mtx)
      rc = c_pthread_mutex_destroy(item%ok_mtx)
      rc = c_pthread_mutex_destroy(item%progress_mtx)
      rc = c_pthread_mutex_destroy(item%image_mtx)
      rc = c_pthread_mutex_destroy(item%video_mtx)
      rc = c_pthread_mutex_destroy(item%timestamp_mtx)
      rc = c_pthread_mutex_destroy(item%ref_mtx)

      ! check if the dataset can be cached in the first place
      if (.not. item%cache .or. item%error) then
         print *, item%datasetid, ': dataset cannot be cached, destroying it.'

         ! deallocate compressed memory regions
         if (allocated(item%compressed)) then
            ! go through all IQUV channels
            do j = 1, size(item%compressed, 2)
               do i = 1, size(item%compressed, 1)
                  if (associated(item%compressed(i, j)%ptr)) then
                     deallocate (item%compressed(i, j)%ptr)
                     nullify (item%compressed(i, j)%ptr)
                  end if
               end do
            end do

            deallocate (item%compressed)
         end if

         ! unlock & destroy the mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         rc = c_pthread_mutex_destroy(item%loading_mtx)

         call dataset_deleted(ptr)

         deallocate (item)
         return
      end if

      ! proceed with caching the dataset
      allocate (character(len + 1 + size(item%datasetid))::cache)

      num_cache_entries = count_cache_levels(dir, len)

      if (num_cache_entries .gt. 1) then
         cache_idx = 1

         ! try each successive cache
         do while (cache_idx .lt. len)
            cache_len = 0

            do i = 1, int(len, kind=4)
               if (cache_idx .gt. len) exit

               if (dir(cache_idx) .eq. ':') then
                  cache_idx = cache_idx + 1
                  exit
               end if

               cache(i:i) = dir(cache_idx)
               cache_len = cache_len + 1
               cache_idx = cache_idx + 1
            end do

            print *, 'cache directory: ', cache(1:cache_len)

            INQUIRE (FILE=cache(1:cache_len), EXIST=file_exists)

            if (.not. file_exists) then
               print *, cache(1:cache_len), " does not exist, will try to create it"
               status = mkcache(cache(1:cache_len)//c_null_char)

               if (status .ne. 0) then
                  print *, cache(1:cache_len), " cannot be created, will try another cache"
                  cycle
               end if
            end if

            ! append a slash
            cache_len = cache_len + 1
            cache(cache_len:cache_len) = '/'

            ! and append the datasetid
            do i = 1, size(item%datasetid)
               cache(cache_len + i:cache_len + i) = item%datasetid(i)
            end do

            cache_len = cache_len + size(item%datasetid)

            print *, 'trying a cache file: ', cache(1:cache_len)

            ! large files go to the first available priority (fastest) cache
            if (item%filesize .ge. cache_threshold) then
               exit
            else
               cycle
            end if

            ! all the rest goes here
            if (file_exists) exit
         end do
      else
         ! the cache directory
         do i = 1, int(len, kind=4)
            cache(i:i) = dir(i)
         end do

         cache_len = int(len, kind=4)

         INQUIRE (FILE=cache(1:cache_len), EXIST=file_exists)

         if (.not. file_exists) then
            print *, cache(1:cache_len), " does not exist, will try to create it"
            status = mkcache(cache(1:cache_len)//c_null_char)

            if (status .ne. 0) then
               print *, "could not create ", cache(1:cache_len), ", writing to cache will fail"
            end if
         end if

         ! append a slash
         cache(len + 1:len + 1) = '/'

         ! and append the datasetid
         do i = 1, size(item%datasetid)
            cache(len + 1 + i:len + 1 + i) = item%datasetid(i)
         end do

         cache_len = cache_len + 1 + size(item%datasetid)
      end if

      ! an interrupted write must never be mistaken for a valid cache: the files go to a temporary directory,
      ! which is renamed to <cache> only after everything has been written
      tmp_cache = cache(1:cache_len)//'.tmp'

      ! only make a cache for datasets with valid data/image, no errors
      if (get_image_status(ptr) .eq. 1) then
         ! the <state> file is written last, a cache without it is incomplete
         INQUIRE (FILE=cache(1:cache_len)//'/state', EXIST=file_exists)

         if (file_exists) then
            ! already cached, there is nothing to write
            status = 0
            bSuccess = .false.
         else
            ! write to a temporary directory first, removing any left-overs from an interrupted attempt
            call rmcache(tmp_cache//c_null_char)
            status = mkcache(tmp_cache//c_null_char)
            bSuccess = status .eq. 0
         end if
      else
         ! WARNING: there is no need to remove the cache directory in the current code

         ! remove the (non-empty) cache directory
         call rmcache(cache(1:cache_len)//c_null_char)

         ! error
         bSuccess = .false.
         status = -1
      end if

      print *, 'deleting ', item%datasetid, '; cache dir: ', cache(1:cache_len), ', status', status, ', bSuccess', bSuccess

      ! write the dataset to a cache file so as to speed up subsequent loading

      index_unit = -1
      data_unit = -1
      bWrite = bSuccess

      ! deallocate compressed memory regions
      if (allocated(item%compressed)) then

         if (bSuccess) then
            file = tmp_cache//'/index'
            open (newunit=index_unit, file=trim(file), status='replace', access='stream',&
            &form='unformatted', IOSTAT=ios, IOMSG=iomsg)

            if (ios .ne. 0) then
               print *, "error creating an index file ", trim(file), ' : ', trim(iomsg)

               ! upon error
               bSuccess = .false.
            end if
         end if

         if (bSuccess) then
            file = tmp_cache//'/data'

            ! try to open the file for writing
            data_unit = wropen(trim(file)//c_null_char)

            if (data_unit .lt. 0) then
               print *, "error creating a data file ", trim(file)

               ! upon error
               bSuccess = .false.
            end if
         end if

         do i = 1, size(item%compressed, 1)

            ! test if the first plane is allocated (the remaining IQUV channels are probably OK)
            if (associated(item%compressed(i, 1)%ptr)) then

               ! stop writing after the first error (i.e. a full disk) but keep on releasing the memory
               if (bSuccess) then
                  ! add an index entry
                  write (unit=index_unit, IOSTAT=ios, IOMSG=iomsg) i

                  if (ios .ne. 0) then
                     print *, "error adding an index entry", i, ' : ', trim(iomsg)
                     bSuccess = .false.
                  end if

                  do j = 1, size(item%compressed, 2)
                     array_size = int(sizeof(item%compressed(i, j)%ptr(:, :)), kind=c_size_t)

                     ! dump the compressed data
                     ios = write_frame(data_unit, c_loc(item%compressed(i, j)%ptr(:, :)), array_size)

                     if (ios .ne. 0) then
                        print *, "error serialising channel", i, "plane", j, 'to a binary data file ', trim(file)
                        bSuccess = .false.
                     end if
                  end do
               end if

               do j = 1, size(item%compressed, 2)
                  deallocate (item%compressed(i, j)%ptr)
                  nullify (item%compressed(i, j)%ptr)
               end do
            end if
         end do

         deallocate (item%compressed)
      end if

      if (index_unit .ne. -1) then
         close (index_unit, IOSTAT=ios)
         if (ios .ne. 0) bSuccess = .false.
      end if

      if (data_unit .ge. 0) call closefd(data_unit)

      if (bSuccess) call save_dataset(item, tmp_cache, bSuccess)

      if (bSuccess) then
         ! replace any incomplete cache with the new one
         call rmcache(cache(1:cache_len)//c_null_char)
         bSuccess = rename_cache(tmp_cache//c_null_char, cache(1:cache_len)//c_null_char) .eq. 0
      end if

      if (bWrite .and. .not. bSuccess) then
         print *, item%datasetid, ': could not write the cache ', cache(1:cache_len)
         call rmcache(tmp_cache//c_null_char)
      end if

      ! unlock & destroy the mutex
      rc = c_pthread_mutex_unlock(item%loading_mtx)
      rc = c_pthread_mutex_destroy(item%loading_mtx)

      call dataset_deleted(ptr)

      deallocate (item)
   end subroutine delete_dataset

   subroutine save_dataset(item, cache, bSuccess)
      implicit none

      type(dataset), pointer, intent(in) :: item
      character(len=*), intent(in) :: cache
      logical, intent(out) :: bSuccess

      character(len=:), allocatable :: file

      integer :: fileunit
      integer(kind=c_int) :: ios
      integer(kind=c_size_t) :: array_size
      character(256) :: iomsg

      bSuccess = .false.

      file = trim(cache)//'/'//'state'

      open (newunit=fileunit, file=trim(file), status='replace', access='stream', form='unformatted',&
      &IOSTAT=ios, IOMSG=iomsg)

      if (ios .ne. 0) then
         print *, "error creating a file ", trim(file), ' : ', trim(iomsg)
         return
      end if

      bSuccess = .true.

      ! magic number
      write (unit=fileunit, IOSTAT=ios) MAGIC_NUMBER
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%datasetid
      if (allocated(item%datasetid)) then
         write (unit=fileunit, IOSTAT=ios) size(item%datasetid)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%datasetid(:)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%filesize
      write (unit=fileunit, IOSTAT=ios) item%filesize
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%hdr
      if (allocated(item%hdr)) then
         write (unit=fileunit, IOSTAT=ios) size(item%hdr)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%hdr(:)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%naxis
      write (unit=fileunit, IOSTAT=ios) item%naxis
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bitpix
      write (unit=fileunit, IOSTAT=ios) item%bitpix
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%naxes
      write (unit=fileunit, IOSTAT=ios) item%naxes(:)
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%frameid
      write (unit=fileunit, IOSTAT=ios) item%frameid
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%object
      write (unit=fileunit, IOSTAT=ios) item%object
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%line
      write (unit=fileunit, IOSTAT=ios) item%line
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%filter
      write (unit=fileunit, IOSTAT=ios) item%filter
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%date_obs
      write (unit=fileunit, IOSTAT=ios) item%date_obs
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%btype
      write (unit=fileunit, IOSTAT=ios) item%btype
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bunit
      write (unit=fileunit, IOSTAT=ios) item%bunit
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%radesys
      write (unit=fileunit, IOSTAT=ios) item%radesys
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%specsys
      write (unit=fileunit, IOSTAT=ios) item%specsys
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%timesys
      write (unit=fileunit, IOSTAT=ios) item%timesys
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%ra
      write (unit=fileunit, IOSTAT=ios) item%ra
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%dec
      write (unit=fileunit, IOSTAT=ios) item%dec
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cunit1
      write (unit=fileunit, IOSTAT=ios) item%cunit1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%ctype1
      write (unit=fileunit, IOSTAT=ios) item%ctype1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cunit2
      write (unit=fileunit, IOSTAT=ios) item%cunit2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%ctype2
      write (unit=fileunit, IOSTAT=ios) item%ctype2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cunit3
      write (unit=fileunit, IOSTAT=ios) item%cunit3
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%ctype3
      write (unit=fileunit, IOSTAT=ios) item%ctype3
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%ignrval
      write (unit=fileunit, IOSTAT=ios) item%ignrval
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%restfrq
      write (unit=fileunit, IOSTAT=ios) item%restfrq
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bmaj
      write (unit=fileunit, IOSTAT=ios) item%bmaj
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bmin
      write (unit=fileunit, IOSTAT=ios) item%bmin
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bpa
      write (unit=fileunit, IOSTAT=ios) item%bpa
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%crval1
      write (unit=fileunit, IOSTAT=ios) item%crval1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cdelt1
      write (unit=fileunit, IOSTAT=ios) item%cdelt1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%crpix1
      write (unit=fileunit, IOSTAT=ios) item%crpix1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%crval2
      write (unit=fileunit, IOSTAT=ios) item%crval2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cdelt2
      write (unit=fileunit, IOSTAT=ios) item%cdelt2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%crpix2
      write (unit=fileunit, IOSTAT=ios) item%crpix2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%crval3
      write (unit=fileunit, IOSTAT=ios) item%crval3
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cdelt3
      write (unit=fileunit, IOSTAT=ios) item%cdelt3
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%crpix3
      write (unit=fileunit, IOSTAT=ios) item%crpix3
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%obsra
      write (unit=fileunit, IOSTAT=ios) item%obsra
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%obsdec
      write (unit=fileunit, IOSTAT=ios) item%obsdec
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%datamin
      write (unit=fileunit, IOSTAT=ios) item%datamin
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%datamax
      write (unit=fileunit, IOSTAT=ios) item%datamax
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cd1_1
      write (unit=fileunit, IOSTAT=ios) item%cd1_1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cd1_2
      write (unit=fileunit, IOSTAT=ios) item%cd1_2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cd2_1
      write (unit=fileunit, IOSTAT=ios) item%cd2_1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%cd2_2
      write (unit=fileunit, IOSTAT=ios) item%cd2_2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bin_fct1
      write (unit=fileunit, IOSTAT=ios) item%bin_fct1
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%bin_fct2
      write (unit=fileunit, IOSTAT=ios) item%bin_fct2
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%frame_multiplier
      write (unit=fileunit, IOSTAT=ios) item%frame_multiplier
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%has_velocity
      write (unit=fileunit, IOSTAT=ios) item%has_velocity
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%has_frequency
      write (unit=fileunit, IOSTAT=ios) item%has_frequency
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%flux
      if (allocated(item%flux)) then
         write (unit=fileunit, IOSTAT=ios) len_trim(item%flux)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) trim(item%flux)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%dmin
      write (unit=fileunit, IOSTAT=ios) item%dmin(:)
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%dmax
      write (unit=fileunit, IOSTAT=ios) item%dmax(:)
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%dmedian
      write (unit=fileunit, IOSTAT=ios) item%dmedian
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%dmad
      write (unit=fileunit, IOSTAT=ios) item%dmad
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%dmadN
      write (unit=fileunit, IOSTAT=ios) item%dmadN
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%dmadP
      write (unit=fileunit, IOSTAT=ios) item%dmadP
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%is_stokes
      write (unit=fileunit, IOSTAT=ios) item%is_stokes
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%frame_min
      if (allocated(item%frame_min)) then
         write (unit=fileunit, IOSTAT=ios) size(item%frame_min)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%frame_min(:, :)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%frame_max
      if (allocated(item%frame_max)) then
         write (unit=fileunit, IOSTAT=ios) size(item%frame_max)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%frame_max(:, :)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%frame_median
      if (allocated(item%frame_median)) then
         write (unit=fileunit, IOSTAT=ios) size(item%frame_median)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%frame_median(:, :)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%pixels
      if (allocated(item%pixels) .and. bSuccess) then
         write (unit=fileunit, IOSTAT=ios) size(item%pixels)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         ! write (unit=fileunit, IOSTAT=ios) item%pixels(:, :)
         array_size = int(sizeof(item%pixels), kind=c_size_t)
         ios = write_array(cache//'/'//'pixels'//c_null_char, c_loc(item%pixels), array_size)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%mask
      if (allocated(item%mask) .and. bSuccess) then
         write (unit=fileunit, IOSTAT=ios) size(item%mask)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         ! write (unit=fileunit, IOSTAT=ios) item%mask(:, :)
         array_size = int(sizeof(item%mask), kind=c_size_t)
         ! array_size = sizeof(item%mask)
         ios = write_array(cache//'/'//'mask'//c_null_char, c_loc(item%mask), array_size)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%is_optical
      write (unit=fileunit, IOSTAT=ios) item%is_optical
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%is_spectrum
      write (unit=fileunit, IOSTAT=ios) item%is_spectrum
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%is_xray
      write (unit=fileunit, IOSTAT=ios) item%is_xray
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%video
      write (unit=fileunit, IOSTAT=ios) item%video
      if (ios .ne. 0) bSuccess = bSuccess .and. .false.

      ! item%mean_spectrum
      if (allocated(item%mean_spectrum)) then
         write (unit=fileunit, IOSTAT=ios) size(item%mean_spectrum)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%mean_spectrum(:, :)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! item%integrated_spectrum
      if (allocated(item%integrated_spectrum)) then
         write (unit=fileunit, IOSTAT=ios) size(item%integrated_spectrum)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.

         write (unit=fileunit, IOSTAT=ios) item%integrated_spectrum(:, :)
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      else
         write (unit=fileunit, IOSTAT=ios) 0
         if (ios .ne. 0) bSuccess = bSuccess .and. .false.
      end if

      ! delete the file upon any write errors
      if (.not. bSuccess) then
         ! delete the file
         close (fileunit, status='delete')
      else
         ! close the file
         close (fileunit, IOSTAT=ios)
         if (ios .ne. 0) bSuccess = .false.
      end if

      print *, 'serialised ', item%datasetid, ' to ', trim(file), ' (', bSuccess, ')'

   end subroutine save_dataset

   subroutine load_dataset(item, cache, root, bSuccess, bDamaged)
      implicit none

      type(dataset), pointer, intent(inout) :: item
      character(len=*), intent(in) :: cache
      type(c_ptr), intent(in), value :: root
      logical, intent(out) ::  bSuccess
      logical, intent(out) ::  bDamaged ! the cache exists but it is incomplete or unreadable

      character(len=:), allocatable :: file
      logical :: file_exists

      integer :: fileunit, N, depth
      integer(kind=4) :: magic
      integer(kind=c_int) :: ios
      integer(kind=c_size_t) :: array_size
      integer :: dims(2), max_planes
      character(256) :: iomsg

      bSuccess = .false.
      bDamaged = .false.

      file = trim(cache)//'/'//'state'

      INQUIRE (FILE=trim(file), EXIST=file_exists)

      if (.not. file_exists) return

      ! open the state file for reading
      open (newunit=fileunit, file=trim(file), status='old', action='read', access='stream', form='unformatted',&
      & IOSTAT=ios, IOMSG=iomsg)

      if (ios .ne. 0) then
         print *, "error opening a file ", trim(file), ' : ', trim(iomsg)
         return
      end if

      ! magic number
      read (unit=fileunit, IOSTAT=ios) magic
      if (ios .ne. 0) go to 300

      ! check for a mismatch in the magic number
      if (magic .ne. MAGIC_NUMBER) then
         print *, 'error: magic number mismatch in ', trim(file), ', invalidating cache'

         ! delete the file
         close (fileunit, status='delete')

         ! remove the (non-empty) cache directory
         call rmcache(cache//c_null_char)

         return
      end if

      ! item%datasetid
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if (N .gt. 0) then
         if (allocated(item%datasetid)) deallocate (item%datasetid)
         allocate (item%datasetid(N))
         read (unit=fileunit, IOSTAT=ios) item%datasetid(:)
         if (ios .ne. 0) go to 300
      end if

      ! item%filesize
      read (unit=fileunit, IOSTAT=ios) item%filesize
      if (ios .ne. 0) go to 300

      ! item%hdr
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if (N .gt. 0) then
         if (allocated(item%hdr)) deallocate (item%hdr)
         allocate (item%hdr(N))
         read (unit=fileunit, IOSTAT=ios) item%hdr(:)
         if (ios .ne. 0) go to 300
      end if

      ! item%naxis
      read (unit=fileunit, IOSTAT=ios) item%naxis
      if (ios .ne. 0) go to 300

      ! item%bitpix
      read (unit=fileunit, IOSTAT=ios) item%bitpix
      if (ios .ne. 0) go to 300

      ! item%naxes
      read (unit=fileunit, IOSTAT=ios) item%naxes(:)
      if (ios .ne. 0) go to 300

      ! item%frameid
      read (unit=fileunit, IOSTAT=ios) item%frameid
      if (ios .ne. 0) go to 300

      ! item%object
      read (unit=fileunit, IOSTAT=ios) item%object
      if (ios .ne. 0) go to 300

      ! item%line
      read (unit=fileunit, IOSTAT=ios) item%line
      if (ios .ne. 0) go to 300

      ! item%filter
      read (unit=fileunit, IOSTAT=ios) item%filter
      if (ios .ne. 0) go to 300

      ! item%data_obs
      read (unit=fileunit, IOSTAT=ios) item%date_obs
      if (ios .ne. 0) go to 300

      ! item%btype
      read (unit=fileunit, IOSTAT=ios) item%btype
      if (ios .ne. 0) go to 300

      ! item%bunit
      read (unit=fileunit, IOSTAT=ios) item%bunit
      if (ios .ne. 0) go to 300

      ! item%radesys
      read (unit=fileunit, IOSTAT=ios) item%radesys
      if (ios .ne. 0) go to 300

      ! item%specsys
      read (unit=fileunit, IOSTAT=ios) item%specsys
      if (ios .ne. 0) go to 300

      ! item%timesys
      read (unit=fileunit, IOSTAT=ios) item%timesys
      if (ios .ne. 0) go to 300

      ! item%ra
      read (unit=fileunit, IOSTAT=ios) item%ra
      if (ios .ne. 0) go to 300

      ! item%dec
      read (unit=fileunit, IOSTAT=ios) item%dec
      if (ios .ne. 0) go to 300

      ! item%cunit1
      read (unit=fileunit, IOSTAT=ios) item%cunit1
      if (ios .ne. 0) go to 300

      ! item%ctype1
      read (unit=fileunit, IOSTAT=ios) item%ctype1
      if (ios .ne. 0) go to 300

      ! item%cunit2
      read (unit=fileunit, IOSTAT=ios) item%cunit2
      if (ios .ne. 0) go to 300

      ! item%ctype2
      read (unit=fileunit, IOSTAT=ios) item%ctype2
      if (ios .ne. 0) go to 300

      ! item%cunit3
      read (unit=fileunit, IOSTAT=ios) item%cunit3
      if (ios .ne. 0) go to 300

      ! item%ctype3
      read (unit=fileunit, IOSTAT=ios) item%ctype3
      if (ios .ne. 0) go to 300

      ! item%ignrval
      read (unit=fileunit, IOSTAT=ios) item%ignrval
      if (ios .ne. 0) go to 300

      ! item%restfrq
      read (unit=fileunit, IOSTAT=ios) item%restfrq
      if (ios .ne. 0) go to 300

      ! item%bmaj
      read (unit=fileunit, IOSTAT=ios) item%bmaj
      if (ios .ne. 0) go to 300

      ! item%bmin
      read (unit=fileunit, IOSTAT=ios) item%bmin
      if (ios .ne. 0) go to 300

      ! item%bpa
      read (unit=fileunit, IOSTAT=ios) item%bpa
      if (ios .ne. 0) go to 300

      ! item%crval1
      read (unit=fileunit, IOSTAT=ios) item%crval1
      if (ios .ne. 0) go to 300

      ! item%cdelt1
      read (unit=fileunit, IOSTAT=ios) item%cdelt1
      if (ios .ne. 0) go to 300

      ! item%crpix1
      read (unit=fileunit, IOSTAT=ios) item%crpix1
      if (ios .ne. 0) go to 300

      ! item%crval2
      read (unit=fileunit, IOSTAT=ios) item%crval2
      if (ios .ne. 0) go to 300

      ! item%cdelt2
      read (unit=fileunit, IOSTAT=ios) item%cdelt2
      if (ios .ne. 0) go to 300

      ! item%crpix2
      read (unit=fileunit, IOSTAT=ios) item%crpix2
      if (ios .ne. 0) go to 300

      ! item%crval3
      read (unit=fileunit, IOSTAT=ios) item%crval3
      if (ios .ne. 0) go to 300

      ! item%cdelt3
      read (unit=fileunit, IOSTAT=ios) item%cdelt3
      if (ios .ne. 0) go to 300

      ! item%crpix3
      read (unit=fileunit, IOSTAT=ios) item%crpix3
      if (ios .ne. 0) go to 300

      ! item%obsra
      read (unit=fileunit, IOSTAT=ios) item%obsra
      if (ios .ne. 0) go to 300

      ! item%obsdec
      read (unit=fileunit, IOSTAT=ios) item%obsdec
      if (ios .ne. 0) go to 300

      ! item%datamin
      read (unit=fileunit, IOSTAT=ios) item%datamin
      if (ios .ne. 0) go to 300

      ! item%datamax
      read (unit=fileunit, IOSTAT=ios) item%datamax
      if (ios .ne. 0) go to 300

      ! item%cd1_1
      read (unit=fileunit, IOSTAT=ios) item%cd1_1
      if (ios .ne. 0) go to 300

      ! item%cd1_2
      read (unit=fileunit, IOSTAT=ios) item%cd1_2
      if (ios .ne. 0) go to 300

      ! item%cd2_1
      read (unit=fileunit, IOSTAT=ios) item%cd2_1
      if (ios .ne. 0) go to 300

      ! item%cd2_2
      read (unit=fileunit, IOSTAT=ios) item%cd2_2
      if (ios .ne. 0) go to 300

      ! item%bin_fct1
      read (unit=fileunit, IOSTAT=ios) item%bin_fct1
      if (ios .ne. 0) go to 300

      ! item%bin_fct2
      read (unit=fileunit, IOSTAT=ios) item%bin_fct2
      if (ios .ne. 0) go to 300

      ! item%frame_multiplier
      read (unit=fileunit, IOSTAT=ios) item%frame_multiplier
      if (ios .ne. 0) go to 300

      ! item%has_velocity
      read (unit=fileunit, IOSTAT=ios) item%has_velocity
      if (ios .ne. 0) go to 300

      ! item%has_frequency
      read (unit=fileunit, IOSTAT=ios) item%has_frequency
      if (ios .ne. 0) go to 300

      ! item%flux
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if (N .gt. 0) then
         if (allocated(item%flux)) deallocate (item%flux)
         allocate (character(len=N)::item%flux)
         read (unit=fileunit, IOSTAT=ios) item%flux
         if (ios .ne. 0) go to 300
      end if

      ! start the timer
      call system_clock(count=item%start_time, count_rate=item%crate, count_max=item%cmax)

      ! reset the progress
      if (item%naxis .eq. 1 .or. item%naxis .eq. 2 .or. item%naxes(3) .eq. 1) then
         call set_progress(item, int(0, kind=8), int(1, kind=8))
      else
         call set_progress(item, int(0, kind=8), int(item%naxes(3), kind=8))
      end if

      ! item%dmin
      read (unit=fileunit, IOSTAT=ios) item%dmin(:)
      if (ios .ne. 0) go to 300

      ! item%dmax
      read (unit=fileunit, IOSTAT=ios) item%dmax(:)
      if (ios .ne. 0) go to 300

      ! item%dmedian
      read (unit=fileunit, IOSTAT=ios) item%dmedian
      if (ios .ne. 0) go to 300

      ! item%dmad
      read (unit=fileunit, IOSTAT=ios) item%dmad
      if (ios .ne. 0) go to 300

      ! item%dmadN
      read (unit=fileunit, IOSTAT=ios) item%dmadN
      if (ios .ne. 0) go to 300

      ! item%dmadP
      read (unit=fileunit, IOSTAT=ios) item%dmadP
      if (ios .ne. 0) go to 300

      ! item%is_stokes
      read (unit=fileunit, IOSTAT=ios) item%is_stokes
      if (ios .ne. 0) go to 300

      if (item%is_stokes) then
         ! up to 4 planes: Stokes I, Q, U and V
         max_planes = min(4, item%naxes(4))
      else
         max_planes = 1
      end if

      depth = item%naxes(3)

      ! item%frame_min
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((N .eq. depth*max_planes) .and. (N .gt. 0)) then
         if (allocated(item%frame_min)) deallocate (item%frame_min)
         allocate (item%frame_min(depth, max_planes))
         read (unit=fileunit, IOSTAT=ios) item%frame_min(:, :)
         if (ios .ne. 0) go to 300
      end if

      ! item%frame_max
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((N .eq. depth*max_planes) .and. (N .gt. 0)) then
         if (allocated(item%frame_max)) deallocate (item%frame_max)
         allocate (item%frame_max(depth, max_planes))
         read (unit=fileunit, IOSTAT=ios) item%frame_max(:, :)
         if (ios .ne. 0) go to 300
      end if

      ! item%frame_median
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((N .eq. depth*max_planes) .and. (N .gt. 0)) then
         if (allocated(item%frame_median)) deallocate (item%frame_median)
         allocate (item%frame_median(depth, max_planes))
         read (unit=fileunit, IOSTAT=ios) item%frame_median(:, :)
         if (ios .ne. 0) go to 300
      end if

      dims = item%naxes(1:2)

      ! item%pixels
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((dims(1)*dims(2)*max_planes .eq. N) .and. (N .gt. 0)) then
         if (allocated(item%pixels)) deallocate (item%pixels)
         allocate (item%pixels(dims(1), dims(2), max_planes))
         ! read (unit=fileunit, IOSTAT=ios) item%pixels(:, :)
         array_size = int(sizeof(item%pixels), kind=c_size_t)
         ios = read_array(cache//'/'//'pixels'//c_null_char, c_loc(item%pixels), array_size)
         if (ios .ne. 0) go to 300
      end if

      ! item%mask
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((dims(1)*dims(2) .eq. N) .and. (N .gt. 0)) then
         if (allocated(item%mask)) deallocate (item%mask)
         allocate (item%mask(dims(1), dims(2)))
         ! read (unit=fileunit, IOSTAT=ios) item%mask(:, :)
         array_size = int(sizeof(item%mask), kind=c_size_t)
         ios = read_array(cache//'/'//'mask'//c_null_char, c_loc(item%mask), array_size)
         if (ios .ne. 0) go to 300
      end if

      ! item%is_optical
      read (unit=fileunit, IOSTAT=ios) item%is_optical
      if (ios .ne. 0) go to 300

      ! item%is_spectrum
      read (unit=fileunit, IOSTAT=ios) item%is_spectrum
      if (ios .ne. 0) go to 300

      ! item%is_xray
      read (unit=fileunit, IOSTAT=ios) item%is_xray
      if (ios .ne. 0) go to 300

      ! item%video
      read (unit=fileunit, IOSTAT=ios) item%video
      if (ios .ne. 0) go to 300

      ! item%mean_spectrum
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((N .eq. depth*max_planes) .and. (N .gt. 0)) then
         if (allocated(item%mean_spectrum)) deallocate (item%mean_spectrum)
         allocate (item%mean_spectrum(depth, max_planes))
         read (unit=fileunit, IOSTAT=ios) item%mean_spectrum(:, :)
         if (ios .ne. 0) go to 300
      end if

      ! item%integrated_spectrum
      read (unit=fileunit, IOSTAT=ios) N
      if (ios .ne. 0) go to 300

      if ((N .eq. depth*max_planes) .and. (N .gt. 0)) then
         if (allocated(item%integrated_spectrum)) deallocate (item%integrated_spectrum)
         allocate (item%integrated_spectrum(depth, max_planes))
         read (unit=fileunit, IOSTAT=ios) item%integrated_spectrum(:, :)
         if (ios .ne. 0) go to 300
      end if

      ! only datasets with a valid image are ever cached
      if (.not. (allocated(item%pixels) .and. allocated(item%mask))) go to 300

      ! check the channel files now, before anything is announced to the clients
      if (item%naxis .gt. 2 .and. depth .gt. 1) then
         if (.not. is_cube_cache_valid(item, cache, root)) go to 300
      end if

      ! the header / image flags are left to the caller: the cache might still be rejected by the cluster
      bSuccess = .true.

      if (.not. c_associated(root)) then
         print *, '[INFO] load_dataset: restored pixels/mask from '//trim(file)
      end if

300   close (fileunit)

      if (.not. bSuccess) then
         bDamaged = .true.

         ! otherwise the global statistics would not be calculated after reading the FITS file
         item%video = .false.
      end if

   end subroutine load_dataset

   ! check that the channel files are complete, without reading the channel data
   logical function is_cube_cache_valid(item, cache, root) result(valid)
      implicit none

      type(dataset), pointer, intent(in) :: item
      character(len=*), intent(in) :: cache
      type(c_ptr), intent(in), value :: root

      type(fixed_block) :: block
      integer(kind=8) :: index_size, data_size, frame_size
      integer :: fileunit, ios, i, n, depth, max_planes
      integer, allocatable :: indices(:)
      logical, allocatable :: found(:)

      valid = .false.

      depth = item%naxes(3)
      max_planes = 1
      if (item%is_stokes) max_planes = min(4, item%naxes(4))

      ! the size is -1 if a file does not exist
      INQUIRE (FILE=cache//'/index', SIZE=index_size)
      INQUIRE (FILE=cache//'/data', SIZE=data_size)

      if (index_size .lt. 0 .or. data_size .lt. 0) return
      if (mod(index_size, 4_8) .ne. 0 .or. index_size/4 .gt. depth) return

      n = int(index_size/4)

      ! a single node holds all the channels, a cluster node only some of them
      if (.not. c_associated(root) .and. get_cluster_size() .eq. 0 .and. n .ne. depth) return

      ! the dimensions are rounded up to whole blocks
      frame_size = int((item%naxes(1) + DIM - 1)/DIM, kind=8)*int((item%naxes(2) + DIM - 1)/DIM, kind=8)&
      &*int(storage_size(block)/8, kind=8)

      if (data_size .ne. frame_size*n*max_planes) return

      allocate (indices(n), found(depth))
      found = .false.

      open (newunit=fileunit, file=cache//'/index', status='old', action='read', access='stream', form='unformatted',&
      & IOSTAT=ios)
      if (ios .ne. 0) return

      read (unit=fileunit, IOSTAT=ios) indices
      close (fileunit)
      if (ios .ne. 0) return

      ! each channel must be valid and appear only once
      do i = 1, n
         if (indices(i) .lt. 1 .or. indices(i) .gt. depth) return
         if (found(indices(i))) return
         found(indices(i)) = .true.
      end do

      valid = .true.
   end function is_cube_cache_valid

   subroutine load_cube(item, cache, root, bSuccess)
      use :: iso_fortran_env, only:FILE_STORAGE_SIZE
      use fixed_array
      use omp_lib
      implicit none

      type(dataset), pointer, intent(inout) :: item
      character(len=*), intent(in) :: cache
      type(c_ptr), intent(in), value :: root
      logical, intent(out) ::  bSuccess

      character(len=:), allocatable :: file
      integer(kind=8) :: filesize

      integer :: ios
      integer :: index_unit
      integer(kind=c_int) :: data_unit
      character(256) :: iomsg

      integer :: tid, i, k, depth, frame, max_planes
      integer, allocatable :: indices(:)

      ! OpenMP
      integer :: max_threads
      integer(c_int) :: counter
      logical thread_bSuccess, frame_bSuccess

      integer(kind=4) :: n, m ! input dimensions

      ! compressed output dimensions
      integer(kind=4) :: cn, cm
      integer(kind=c_size_t) :: array_size

      bSuccess = .false.

      ! applicable to *FITS DATA CUBES* only
      if (item%naxes(3) .le. 1) return

      n = item%naxes(1)
      m = item%naxes(2)
      depth = item%naxes(3)

      if (item%is_stokes) then
         ! up to 4 planes: Stokes I, Q, U and V
         max_planes = min(4, item%naxes(4))
      else
         max_planes = 1
      end if

      ! by default compressed is dimension(n/DIM, m/DIM)
      cn = n/DIM
      cm = m/DIM

      ! but the input dimensions might not be divisible by <DIM>
      if (mod(n, DIM) .ne. 0) cn = cn + 1
      if (mod(m, DIM) .ne. 0) cm = cm + 1

      if (allocated(item%compressed)) deallocate (item%compressed)
      allocate (item%compressed(1:depth, max_planes))

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      print *, "max_threads:", max_threads, "depth:", depth

      do k = 1, max_planes
         do i = 1, depth
            nullify (item%compressed(i, k)%ptr)
         end do
      end do

      counter = 0
      index_unit = -1
      data_unit = -1

      ! open an index file
      file = trim(cache)//'/index'

      ! read the file size
      INQUIRE (FILE=file, SIZE=filesize)  ! return -1 if cannot determine file size
      if (filesize .eq. -1) goto 7000

      n = int(filesize*(FILE_STORAGE_SIZE/8)/sizeof(frame), kind=4)
      allocate (indices(n))

      ! try to open the file for reading
      open (newunit=index_unit, file=trim(file), status='old', action='read', access='stream', form='unformatted',&
      & IOSTAT=ios, IOMSG=iomsg)

      ! move on if the file does not exist
      if (ios .ne. 0) then
         ! print *, "error opening an index file ", trim(file), ' : ', trim(iomsg)
         goto 7000
      end if

      read (unit=index_unit, IOSTAT=ios) indices(1:n)
      if (ios .ne. 0) then
         print *, "error reading from the index file ", trim(file), ' : ', trim(iomsg)
         goto 7000
      end if

      print *, "[load_cube] #frames:", n ! , "indices:", indices

      ! open a data file
      file = cache//'/data'

      ! try to open the file for reading
      data_unit = rdopen(trim(file)//c_null_char)

      ! move on if the file does not exist
      if (data_unit .lt. 0) then
         print *, "error opening a data file ", trim(file), ", tid:", i
         goto 7000
      end if

      thread_bSuccess = .true.

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, indices)&
      !$omp& PRIVATE(tid, i, k, frame, ios, array_size, frame_bSuccess)&
      !$omp& REDUCTION(.and.:thread_bSuccess)&
      !$omp& REDUCTION(+:counter)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO SCHEDULE(DYNAMIC, 4)
      do i = 1, n
         ! tid = 1 + OMP_GET_THREAD_NUM()
         frame = indices(i)
         frame_bSuccess = .true.

         do k = 1, max_planes
            ! allocate space for compressed data
            allocate (item%compressed(frame, k)%ptr(cn, cm))

            array_size = int(sizeof(item%compressed(frame, k)%ptr(:, :)), kind=c_size_t)
            ! print *, 'sizeof(compressed_frame) = ', array_size, 'bytes'

            ! read the compressed data
            ios = read_frame(data_unit, c_loc(item%compressed(frame, k)%ptr(:, :)), i - 1, k - 1, array_size, max_planes)

            ! abort upon a read error
            if (ios .ne. 0) then
               print *, "error deserialising channel", frame, "plane", k, 'from a data file ', trim(file)

               deallocate (item%compressed(frame, k)%ptr)
               nullify (item%compressed(frame, k)%ptr)

               thread_bSuccess = .false.
               frame_bSuccess = .false.
               cycle
            end if
         end do

         ! a missing channel must not count towards the progress, or else the dataset would be declared complete
         if (.not. frame_bSuccess) cycle

         ! increment the thread progress counter
         counter = counter + 1

         if (.not. c_associated(root)) then
            call update_progress(item, 1)

            ! decrement the thread progress counter
            counter = counter - 1
         else
            ! upon success the thread progress counter will be decremented
            if (mod(counter, 32) .eq. 0) then
               ! a C function defined in http.c
               counter = counter - submit_progress(root, item%datasetid, size(item%datasetid), counter)
            end if
         end if

      end do
      !$omp END DO
      !$omp END PARALLEL

      bSuccess = thread_bSuccess

      ! submit any left-overs
7000  call submit_progress_counter(item, counter, root)

      if (index_unit .ne. -1) close (index_unit)
      if (data_unit .ge. 0) call closefd(data_unit)

      if (.not. c_associated(root) .and. bSuccess) then
         print *, '[INFO] load_cube: restored cube data from '//cache
      end if

      return
   end subroutine load_cube

   subroutine print_dataset(item)
      type(dataset), pointer, intent(in) :: item

      print *, 'datasetid:', item%datasetid, ', FRAMEID:', trim(item%frameid),&
      & ', BTYPE: ', trim(item%btype), ', BUNIT: ', trim(item%bunit), ', IGNRVAL:', item%ignrval
      print *, 'LINE: ', trim(item%line), ', FILTER: ', trim(item%filter), ', RADESYS: ', trim(item%radesys),&
      & ', RA: ', trim(item%ra), ', DEC: ', trim(item%dec),&
      & ', SPECSYS: ', trim(item%specsys), ', TIMESYS: ', trim(item%timesys),&
      & ', OBJECT: ', trim(item%object), ', DATE-OBS: ', trim(item%date_obs)
      print *, 'RESTFRQ: ', item%restfrq, 'BMAJ: ', item%bmaj, ', BMIN: ', item%bmin, ', BPA: ', item%bpa
      print *, 'OBSRA: ', item%obsra, 'OBSDEC: ', item%obsdec, ', DATAMIN: ', item%datamin, ', DATAMAX: ', item%datamax
      print *, 'CRVAL1: ', item%crval1, ', CDELT1: ', item%cdelt1, ', CRPIX1: ', item%crpix1
      print *, 'CRVAL2: ', item%crval2, ', CDELT2: ', item%cdelt2, ', CRPIX2: ', item%crpix2
      print *, 'CRVAL3: ', item%crval3, ', CDELT3: ', item%cdelt3, ', CRPIX3: ', item%crpix3
      print *, 'CUNIT1: ', trim(item%cunit1), ', CTYPE1: ', trim(item%ctype1)
      print *, 'CUNIT2: ', trim(item%cunit2), ', CTYPE2: ', trim(item%ctype2)
      print *, 'CUNIT3: ', trim(item%cunit3), ', CTYPE3: ', trim(item%ctype3)
      print *, 'CD1_1: ', item%cd1_1, 'CD1_2: ', item%cd1_2
      print *, 'CD2_1: ', item%cd2_1, 'CD2_2: ', item%cd2_2
      print *, 'BIN_FCT1: ', item%bin_fct1, 'BIN_FCT2: ', item%bin_fct2
      print *, 'IS_STOKES: ', item%is_stokes, ', IS_OPTICAL: ', item%is_optical,&
      & ', IS_XRAY: ', item%is_xray, ', IS_SPECTRUM: ', item%is_spectrum, ', FLUX: ', trim(item%flux)
      print *, 'has_frequency:', item%has_frequency,&
      & ', has_velocity:', item%has_velocity,&
      & ', frame_multiplier = ', item%frame_multiplier
      print *, 'dmin:', item%dmin, 'dmax:', item%dmax, 'dmedian:', item%dmedian
      print *, 'dmad:', item%dmad, 'dmadP:', item%dmadP, 'dmadN:', item%dmadN, 'video:', item%video

      if (item%naxes(3) .gt. 1) then
         ! print *, 'frame_min:', item%frame_min
         ! print *, 'frame_max:', item%frame_max
         ! print *, 'frame_median:', item%frame_median

         ! print *, 'mean spectrum:', item%mean_spectrum
         ! print *, 'integrated spectrum:', item%integrated_spectrum
      end if

   end subroutine print_dataset

   ! increment the reference count
   subroutine increment_refcount(ptr) BIND(C, name='increment_refcount')
      type(c_ptr), intent(in), value :: ptr

      type(dataset), pointer :: item
      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the ref. mutex
      rc = c_pthread_mutex_lock(item%ref_mtx)

      item%ref = item%ref + 1

      ! unlock the ref. mutex
      rc = c_pthread_mutex_unlock(item%ref_mtx)

   end subroutine increment_refcount

   subroutine set_error_status(item, error)
      type(dataset), pointer, intent(inout) :: item
      logical, intent(in) :: error

      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%error_mtx)

      item%error = error

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%error_mtx)

   end subroutine set_error_status

   subroutine set_error_status_C(ptr, val) BIND(C, name='set_error_status_C')
      type(c_ptr), intent(in), value :: ptr
      logical(kind=c_bool), intent(in), value :: val

      type(dataset), pointer :: item
      logical :: error

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      error = val
      call set_error_status(item, error)

   end subroutine set_error_status_C

   ! CFITSIO cannot read the last block of a file without the final 2880-byte padding: having failed to read <n> pixels
   ! (after skipping the first <first> ones), try again without CFITSIO. <status> becomes 0 if all the pixels are there.
   subroutine read_unpadded_pixels(unit, filename, bitpix, first, n, dst, status)
      integer, intent(in) :: unit, bitpix
      character(len=*), intent(in) :: filename
      integer(kind=8), intent(in) :: first, n
      real(kind=c_float), intent(out) :: dst(*)
      integer, intent(inout) :: status

      integer :: headstart, datastart, dataend, rc
      real(kind=8) :: bscale, bzero
      character(len=80) :: comment

      ! clear the CFITSIO error messages
      call ftcmsg

      rc = 0
      call ftghad(unit, headstart, datastart, dataend, rc)
      if (rc .ne. 0) return

      rc = 0
      call ftgkyd(unit, 'BSCALE', bscale, comment, rc)
      if (rc .ne. 0) bscale = 1.0d0

      rc = 0
      call ftgkyd(unit, 'BZERO', bzero, comment, rc)
      if (rc .ne. 0) bzero = 0.0d0

      if (read_fits_pixels(trim(filename)//c_null_char, int(datastart, kind=8) + first*(abs(bitpix)/8), n, bitpix,&
      & bscale, bzero, dst) .eq. 0) status = 0
   end subroutine read_unpadded_pixels

   ! some of the FITS data could not be read: the dataset must be neither displayed nor cached
   subroutine set_read_error(ptr) BIND(C, name='set_read_error')
      type(c_ptr), intent(in), value :: ptr

      type(dataset), pointer :: item
      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%error_mtx)

      item%read_error = .true.
      item%error = .true.

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%error_mtx)

   end subroutine set_read_error

   integer(c_int) function get_read_error(ptr) BIND(C, name='get_read_error')
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      get_read_error = 0

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%error_mtx)

      if (item%read_error) get_read_error = 1

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%error_mtx)

   end function get_read_error

   subroutine set_ok_status(item, ok)
      type(dataset), pointer, intent(inout) :: item
      logical, intent(in) :: ok

      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%ok_mtx)

      item%ok = ok

      if (ok) then
         ! lock the mutex
         rc = c_pthread_mutex_lock(item%timestamp_mtx)

         ! start the timeout timer
         call system_clock(item%timestamp)

         ! unlock the mutex
         rc = c_pthread_mutex_unlock(item%timestamp_mtx)
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%ok_mtx)

   end subroutine set_ok_status

   subroutine set_image_status(item, image)
      type(dataset), pointer, intent(inout) :: item
      logical, intent(in) :: image

      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%image_mtx)

      item%image = image

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%image_mtx)

   end subroutine set_image_status

   subroutine set_video_status(item, video)
      type(dataset), pointer, intent(inout) :: item
      logical, intent(in) :: video

      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%video_mtx)

      item%video = video

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%video_mtx)

   end subroutine set_video_status

   subroutine set_header_status(item, header)
      type(dataset), pointer, intent(inout) :: item
      logical, intent(in) :: header

      integer rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%header_mtx)

      item%header = header

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%header_mtx)

   end subroutine set_header_status

   subroutine reset_clock(item)
      type(dataset), pointer, intent(inout) :: item

      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      call system_clock(item%start_time)

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)

   end subroutine reset_clock

   subroutine update_progress(item, progress)
      type(dataset), pointer, intent(inout) :: item
      integer, intent(in), value :: progress
      integer(8) finish
      real elapsed

      integer(kind=8) :: current, total
      integer(kind=c_int) :: rc
      integer :: max_planes, k

      ! take a time measurement
      call system_clock(finish)
      elapsed = real(finish - item%start_time)/real(item%crate)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      if (item%total .gt. 0 .and. item%progress .lt. item%total) then
         ! cap the progress at 100% to prevent extra progress updates from <submit_progress_counter>
         ! from going over the <total>
         item%progress = min(item%total, item%progress + int(progress, kind=8))
         item%elapsed = elapsed
      end if

      ! print *, 'update_progress: ', progress, ' ' , item%progress, ' ', item%elapsed

      current = item%progress
      total = item%total

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)

      if ((current .eq. total) .and. (total .gt. 0)) then
         print *, "current:", current, "total:", total

         call set_ok_status(item, .true.)

         ! only for data cubes
         if (item%naxis .gt. 2 .and. item%naxes(3) .gt. 1 .and. (.not. item%video)) then
            ! take max_planes from the item pixels
            max_planes = size(item%compressed, 2)

            do k = 1, max_planes
               if (allocated(item%frame_min)) item%dmin(k) = minval(item%frame_min(:, k))
               if (allocated(item%frame_max)) item%dmax(k) = maxval(item%frame_max(:, k))
               if (allocated(item%frame_median)) item%dmedian(k) = &
               &median(pack(item%frame_median(:, k),.not. ieee_is_nan(item%frame_median(:, k)))) ! extract non-NaN values
            end do

            !print *, 'frame_min:', item%frame_min
            !print *, 'frame_max:', item%frame_max
            !print *, 'frame_median:', item%frame_median
            !print *, 'dmin:', item%dmin, 'dmax:', item%dmax, 'dmedian:', item%dmedian

            ! launch a pthread, passing the FORTRAN <item> dataset via a C pointer
            ! rc = c_pthread_create(thread=pid, &
            !   attr=c_null_ptr, &
            !   start_routine=c_funloc(global_statistics), &
            !   arg=c_loc(item))
            ! detach a thread
            !if (rc .eq. 0) rc = c_pthread_detach(pid)

            rc = my_pthread_create_detached(start_routine=c_funloc(global_statistics), arg=c_loc(item))
         else
            call print_dataset(item)
         end if

      end if

   end subroutine update_progress

   subroutine print_progress(item)
      type(dataset), pointer, intent(inout) :: item
      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      print *, 'progress:', item%progress, 'out of total:', item%total

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)

   end subroutine print_progress

   subroutine set_progress(item, progress, total)
      type(dataset), pointer, intent(inout) :: item
      integer(kind=8), intent(in) :: progress, total
      integer(8) finish
      real elapsed

      integer(kind=c_int) :: rc

      ! take a time measurement
      call system_clock(finish)
      elapsed = real(finish - item%start_time)/real(item%crate)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      item%progress = progress
      item%total = total
      item%elapsed = elapsed

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)

   end subroutine set_progress

   integer(c_int) function get_error_status(ptr) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) then
         get_error_status = 1
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%error_mtx)

      if (item%error) then
         get_error_status = 1
      else
         get_error_status = 0
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%error_mtx)

      return
   end function get_error_status

   integer(c_int) function get_ok_status(ptr) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) then
         get_ok_status = 0
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%ok_mtx)

      if (item%ok) then
         get_ok_status = 1
      else
         get_ok_status = 0
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%ok_mtx)

      return
   end function get_ok_status

   integer(c_int) function get_image_status(ptr) BIND(C, name='get_image_status')
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) then
         get_image_status = 0
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%image_mtx)

      if (item%image) then
         get_image_status = 1
      else
         get_image_status = 0
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%image_mtx)

      return
   end function get_image_status

   integer(c_int) function get_video_status(ptr) BIND(C, name='get_video_status')
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) then
         get_video_status = 0
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%video_mtx)

      if (item%video) then
         get_video_status = 1
      else
         get_video_status = 0
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%video_mtx)

      return
   end function get_video_status

   integer(c_int) function get_header_status(ptr) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer rc

      if (.not. c_associated(ptr)) then
         get_header_status = 0
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%header_mtx)

      if (item%header) then
         get_header_status = 1
      else
         get_header_status = 0
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%header_mtx)

      return
   end function get_header_status

   real(c_float) function get_progress(ptr) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (get_header_status(ptr) .ne. 1) then
         get_progress = 0.0
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      if (item%total .gt. 0) then
         get_progress = 100.0*real(item%progress)/real(item%total)
      else
         get_progress = 0.0
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)
   end function get_progress

   real(c_float) function get_elapsed(ptr) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (get_header_status(ptr) .ne. 1) then
         get_elapsed = 0.0
         return
      end if

      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      get_elapsed = item%elapsed

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)
   end function get_elapsed

   subroutine update_timestamp(ptr) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item

      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%timestamp_mtx)

      ! re-set the timeout timer
      call system_clock(item%timestamp)

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%timestamp_mtx)

   end subroutine update_timestamp

   ! void submit_channel_range(void *ptr, int idx, int progress, int no_planes, float *frame_min, float *frame_max, float *frame_median, float *mean_spectrum, float *integrated_spectrum);
   subroutine submit_channel_range(ptr, idx, N, no_planes, frame_min, frame_max, frame_median,&
   &mean_spectrum, integrated_spectrum) BIND(C, name='submit_channel_range')
      type(C_PTR), intent(in), value :: ptr
      integer(c_int), intent(in), value :: idx, N, no_planes
      real(kind=c_float), dimension(*), intent(in) :: frame_min, frame_max, frame_median, mean_spectrum, integrated_spectrum

      type(dataset), pointer :: item
      integer :: plane

      if (idx .lt. 1) return

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! print *, "submit_channel_range: idx:", idx, "progress (N):", N, "no_planes:", no_planes

      if (size(item%frame_min, 2) .ne. no_planes .or. &
         size(item%frame_max, 2) .ne. no_planes .or. &
         size(item%frame_median, 2) .ne. no_planes .or. &
         size(item%mean_spectrum, 2) .ne. no_planes .or. &
         size(item%integrated_spectrum, 2) .ne. no_planes) then
         print *, "submit_channel_range: invalid number of planes:", no_planes
         return
      end if

      if (idx + N - 1 > size(item%frame_min, 1)) then
         print *, "submit_channel_range::frame_min index out of bounds:", idx, "N:", N,&
         & "size:", size(item%frame_min, 1)
         return
      end if

      if (idx + N - 1 > size(item%frame_max, 1)) then
         print *, "submit_channel_range::frame_max index out of bounds:", idx, "N:", N,&
         & "size:", size(item%frame_max, 1)
         return
      end if

      if (idx + N - 1 > size(item%frame_median, 1)) then
         print *, "submit_channel_range::frame_median index out of bounds:", idx, "N:", N,&
         & "size:", size(item%frame_median, 1)
         return
      end if

      if (idx + N - 1 > size(item%mean_spectrum, 1)) then
         print *, "submit_channel_range::mean_spectrum index out of bounds:", idx, "N:", N,&
         & "size:", size(item%mean_spectrum, 1)
         return
      end if

      if (idx + N - 1 > size(item%integrated_spectrum, 1)) then
         print *, "submit_channel_range::integrated_spectrum index out of bounds:", idx, "N:", N,&
         & "size:", size(item%integrated_spectrum, 1)
         return
      end if

      ! no need for a mutex as no other thread will be accessing this array range (unless a dataset is being deleted ...)

      do plane = 1, no_planes
         item%frame_min(idx:idx + N - 1, plane) = frame_min(1 + (plane - 1)*N:plane*N) ! was 1:N
      end do

      do plane = 1, no_planes
         item%frame_max(idx:idx + N - 1, plane) = frame_max(1 + (plane - 1)*N:plane*N) ! was 1:N
      end do

      do plane = 1, no_planes
         item%frame_median(idx:idx + N - 1, plane) = frame_median(1 + (plane - 1)*N:plane*N) ! was 1:N
      end do

      do plane = 1, no_planes
         item%mean_spectrum(idx:idx + N - 1, plane) = mean_spectrum(1 + (plane - 1)*N:plane*N) ! was 1:N
      end do

      do plane = 1, no_planes
         item%integrated_spectrum(idx:idx + N - 1, plane) = integrated_spectrum(1 + (plane - 1)*N:plane*N) ! was 1:N
      end do

   end subroutine submit_channel_range

   subroutine get_channel_range_C(ptr, progress, startindex, endindex, status) BIND(C, name='get_channel_range_C')
      type(C_PTR), intent(in), value :: ptr
      integer(c_int), intent(in), value :: progress
      integer(c_int), intent(out) :: status, startindex, endindex

      type(dataset), pointer :: item

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      if (progress .gt. 0) call update_progress(item, progress)

      call get_channel_range(item, startindex, endindex, status)

   end subroutine get_channel_range_C

   subroutine notify_root(ptr, root, dir, dir_len) BIND(C, name='notify_root')
      type(C_PTR), intent(in), value :: ptr, root
      integer(kind=c_size_t), intent(in), value :: dir_len
      character(kind=c_char), dimension(dir_len), intent(in) :: dir

      type(dataset), pointer :: item
      integer :: i
      integer(kind=c_int) :: counter, rc, channels, decision

      ! copies, valid after deleting the dataset
      character(kind=c_char), dimension(:), allocatable :: datasetid
      character(len=:), allocatable :: uri, flux

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! try to obtain a lock on the loading mutex
      rc = c_pthread_mutex_trylock(item%loading_mtx)

      if (rc .ne. 0) then
         print *, "notify_root: failed to lock the loading mutex / another loading is in progress, rc:", rc
         return
      end if

      ! applicable to *FITS DATA CUBES* only
      if (item%naxes(3) .le. 1) then
         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! there is no point in sending anything if the root itself is NULL
      if (.not. c_associated(root)) then
         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! if no planes have been allocated do nothing
      if (.not. allocated(item%compressed)) then
         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! count the number of valid 2D planes (associated pointers)
      counter = 0

      do i = 1, item%naxes(3)
         if (associated(item%compressed(i, 1)%ptr)) counter = counter + 1
      end do

      ! tell the root which channels are already here
      channels = counter
      if (get_error_status(ptr) .eq. 1) channels = CACHE_VOTE_NONE

      decision = cache_vote_client(root, item%datasetid, size(item%datasetid), channels, cache_vote_token())

      if (decision .eq. CACHE_DISCARD .and. allocated(item%uri) .and. allocated(item%requested_flux)) then
         ! the channels are going to be shared out again
         datasetid = item%datasetid
         uri = item%uri
         flux = item%requested_flux

         ! do not write the discarded channels to the cache
         item%cache = .false.

         rc = c_pthread_mutex_unlock(item%loading_mtx)

         ! do not access <item> from now on
         if (detach_dataset(datasetid, size(datasetid), ptr) .eq. 1) then
            call load_dataset_or_fits(datasetid, size(datasetid, kind=c_size_t), uri, len(uri, kind=c_size_t),&
            & flux, len(flux, kind=c_size_t), root, dir, dir_len, .true.)
         end if

         return
      end if

      ! submit a progress report to the root node (unless these channels have already been reported)
      if (decision .eq. CACHE_USE .or. decision .eq. CACHE_INDEPENDENT) call submit_progress_counter(item, counter, root)

      ! unlock the loading mutex
      rc = c_pthread_mutex_unlock(item%loading_mtx)

   end subroutine notify_root

   subroutine submit_progress_counter(item, counter, root)
      type(dataset), pointer, intent(in) :: item
      integer(c_int), intent(inout) :: counter
      type(C_PTR), intent(in), value :: root

      integer :: repeat

      ! there is no point in sending anything if the root itself is NULL
      if (.not. c_associated(root)) return

      repeat = 0
      do while (counter .gt. 0)

         counter = counter - submit_progress(root, item%datasetid, size(item%datasetid), counter)

         ! wait a while upon a submission failure
         if (counter .gt. 0) then
            repeat = repeat + 1
            print *, item%datasetid, "::'submit_progress' failed, counter = ", counter, ", #repeats:", repeat
            ! call sleep(1) ! 1 sec.
            call msleep(1000) ! 1 sec. ! ifort
         end if

         ! break the loop after 60s
         if (repeat .gt. 60) then
            print *, item%datasetid, ":: breaking the final 'submit_progress' loop, counter = ", counter
            exit
         end if

      end do

   end subroutine submit_progress_counter

   subroutine update_progress_C(ptr, progress) BIND(C, name='update_progress_C')
      type(C_PTR), intent(in), value :: ptr
      integer(c_int), intent(in), value :: progress

      type(dataset), pointer :: item

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      if (progress .gt. 0) call update_progress(item, progress)

   end subroutine update_progress_C

   subroutine get_channel_range(item, startindex, endindex, status)
      type(dataset), pointer, intent(inout) :: item
      integer, intent(out) :: status, startindex, endindex

      integer(kind=c_int) :: rc

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%error_mtx)

      ! check the error
      if (item%error) then
         startindex = 0
         endindex = 0
         status = -2

         ! unlock the mutex and exit subroutine
         rc = c_pthread_mutex_unlock(item%error_mtx)
         return
      else
         ! unlock the mutex
         rc = c_pthread_mutex_unlock(item%error_mtx)
      end if

      ! there has been no error up until now, continue

      ! lock the mutex
      rc = c_pthread_mutex_lock(item%progress_mtx)

      if (.not. item%header) then
         startindex = 0
         endindex = 0

         ! header is not available yet
         status = 1
      else
         if (item%cursor .gt. item%naxes(3)) then
            ! an error, no more channels to allocate
            startindex = 0
            endindex = 0

            ! an end of channels
            status = -1 ! end of AXIS3
         else
            startindex = item%cursor
            endindex = min(startindex + item%CHANNEL_BLOCK - 1, item%naxes(3))

            ! move the cursor forward
            item%cursor = item%cursor + item%CHANNEL_BLOCK

            ! natural geometric progression
            item%CHANNEL_BLOCK = min(nint(GOLDEN_RATIO*item%CHANNEL_BLOCK), MAX_CHANNEL_BLOCK)

            ! status OK
            status = 0
         end if
      end if

      ! unlock the mutex
      rc = c_pthread_mutex_unlock(item%progress_mtx)

   end subroutine get_channel_range

   function count_cache_levels(dir, dir_len) result(entries)
      use, intrinsic :: iso_c_binding
      implicit none

      integer(kind=c_size_t), intent(in), value :: dir_len
      character(kind=c_char), dimension(dir_len), intent(in) :: dir

      integer :: i, entries

      ! by default there is at least one cache entry
      entries = 1

      ! count the number of ':' characters
      do i = 1, int(dir_len, kind=4)
         if (dir(i) .eq. ':') entries = entries + 1
      end do

   end function count_cache_levels

   subroutine load_fits_header(datasetid, datasetid_len, filepath, filepath_len, flux, flux_len) bind(C)
      use, intrinsic :: iso_c_binding
      implicit none

      integer(kind=c_size_t), intent(in), value :: datasetid_len, filepath_len, flux_len
      character(kind=c_char), dimension(datasetid_len), intent(in) :: datasetid
      character(kind=c_char), dimension(filepath_len), intent(in) :: filepath
      character(kind=c_char), dimension(flux_len), intent(in) :: flux

      character(len=filepath_len) :: strFilename
      character(len=flux_len) :: strFlux

      type(dataset), pointer :: item
      integer :: i
      integer(kind=c_int) :: rc

      print *, "[load_fits_header] datasetid: '", datasetid, "', flux: '", flux, "', filepath: '", filepath, "'"

      do i = 1, int(filepath_len, kind=4)
         strFilename(i:i) = filepath(i)
      end do

      do i = 1, int(flux_len, kind=4)
         strFlux(i:i) = flux(i)
      end do

      allocate (item)

      ! init mutexes
      rc = c_pthread_mutex_init(item%header_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%error_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%ok_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%progress_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%image_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%video_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%timestamp_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%ref_mtx, c_null_ptr)

      ! init and lock the loading mutex
      rc = c_pthread_mutex_init(item%loading_mtx, c_null_ptr)
      rc = c_pthread_mutex_lock(item%loading_mtx)

      item%datasetid = datasetid
      item%progress = 0
      item%elapsed = 0
      allocate (item%uri, source=strFilename) ! is it needed ?
      call set_ok_status(item, .false.)
      call set_error_status(item, .false.)
      call set_header_status(item, .false.)
      item%cache = .false. ! disable caching of this dataset

      ! start the timer
      call system_clock(count=item%start_time, count_rate=item%crate, count_max=item%cmax)

      ! re-set the timeout timer
      call system_clock(item%timestamp)

      call insert_dataset(item%datasetid, size(item%datasetid), c_loc(item))

      print *, '[INFO] load_fits_header: parsing '//strFilename//'; FLUX: '//strFlux

      ! reset the strings
      item%frameid = ''
      item%object = ''
      item%line = ''
      item%filter = ''
      item%date_obs = ''
      item%btype = ''
      item%bunit = ''
      item%radesys = ''
      item%specsys = ''
      item%timesys = ''
      item%ra = ''
      item%dec = ''

      ! special handling for the flux
      ! test the first character for 'N' ('NULL')
      if (allocated(item%flux)) deallocate (item%flux)
      if (strFlux(1:1) .ne. 'N') allocate (item%flux, source=strFlux)

      item%cunit1 = ''
      item%cunit2 = ''
      item%cunit3 = ''

      item%ctype1 = ''
      item%ctype2 = ''
      item%ctype3 = ''

      item%dmin = ieee_value(0.0, ieee_quiet_nan)
      item%dmax = ieee_value(0.0, ieee_quiet_nan)
      item%dmedian = ieee_value(0.0, ieee_quiet_nan)

      item%dmad = ieee_value(0.0, ieee_quiet_nan)
      item%dmadN = ieee_value(0.0, ieee_quiet_nan)
      item%dmadP = ieee_value(0.0, ieee_quiet_nan)

      ! the rest will be handled in the 'read_fits_header' subroutine, which is called from the main C thread

      ! unlock the loading mutex
      rc = c_pthread_mutex_unlock(item%loading_mtx)
   end subroutine load_fits_header

   subroutine load_fits_file(datasetid, datasetid_len, filepath, filepath_len, flux, flux_len, root, dir, dir_len) bind(C)
      use, intrinsic :: iso_c_binding
      implicit none

      integer(kind=c_size_t), intent(in), value :: datasetid_len, filepath_len, flux_len
      character(kind=c_char), dimension(datasetid_len), intent(in) :: datasetid
      character(kind=c_char), dimension(filepath_len), intent(in) :: filepath
      character(kind=c_char), dimension(flux_len), intent(in) :: flux
      type(c_ptr), intent(in), value :: root
      integer(kind=c_size_t), intent(in), value :: dir_len
      character(kind=c_char), dimension(dir_len), intent(in) :: dir

      call load_dataset_or_fits(datasetid, datasetid_len, filepath, filepath_len, flux, flux_len, root, dir, dir_len, .false.)

   end subroutine load_fits_file

   ! remove a dataset from all the levels of the (local) cache
   subroutine remove_cached_dataset(datasetid, dir)
      implicit none

      character(kind=c_char), dimension(:), intent(in) :: datasetid, dir

      character(len=:), allocatable :: path
      integer :: i

      path = ''

      do i = 1, size(dir) + 1
         if (i .le. size(dir)) then
            if (dir(i) .ne. ':') then
               path = path//dir(i)
               cycle
            end if
         end if

         if (len(path) .gt. 0) call rmcache(path//'/'//transfer(datasetid, repeat(' ', size(datasetid)))//c_null_char)
         path = ''
      end do

   end subroutine remove_cached_dataset

   ! <discard>: the root has already decided to discard the cache
   subroutine load_dataset_or_fits(datasetid, datasetid_len, filepath, filepath_len, flux, flux_len, root,&
   & dir, dir_len, discard)
      use, intrinsic :: iso_c_binding
      implicit none

      logical, intent(in) :: discard

      integer(kind=c_size_t), intent(in), value :: datasetid_len, filepath_len, flux_len
      character(kind=c_char), dimension(datasetid_len), intent(in) :: datasetid
      character(kind=c_char), dimension(filepath_len), intent(in) :: filepath
      character(kind=c_char), dimension(flux_len), intent(in) :: flux

      ! the pointer will be passed back to C when requesting FITS file channel ranges
      ! from the root node and submitting results to the cluster root
      type(c_ptr), intent(in), value :: root

      integer(kind=c_size_t), intent(in), value :: dir_len
      character(kind=c_char), dimension(dir_len), intent(in) :: dir

      character(len=filepath_len) :: strFilename
      character(len=flux_len) :: strFlux

      ! handle hierarchical cache
      character(len=:), allocatable :: cache
      integer :: cache_idx, cache_len

      integer :: i, rc
      logical :: bSuccess, bDamaged, bCluster

      ! cluster
      integer(kind=c_int) :: channels, decision
      integer(kind=c_int64_t) :: token
      integer(kind=8) :: index_size

      type(dataset), pointer :: item

      integer(8) :: start, finish, crate, cmax
      real :: elapsed

      print *, "[load_fits_file] datasetid: '", datasetid, "', flux: '", flux, "', filepath: '", filepath, "'"

      if (.not. c_associated(root)) then
         print *, "[load_fits_file] :: ROOT NODE"
      else
         print *, "[load_fits_file] :: CLIENT NODE"
      end if

      do i = 1, int(filepath_len, kind=4)
         strFilename(i:i) = filepath(i)
      end do

      do i = 1, int(flux_len, kind=4)
         strFlux(i:i) = flux(i)
      end do

      allocate (item)

      ! init mutexes
      rc = c_pthread_mutex_init(item%header_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%error_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%ok_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%progress_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%image_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%video_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%timestamp_mtx, c_null_ptr)
      rc = c_pthread_mutex_init(item%ref_mtx, c_null_ptr)

      ! init and lock the loading mutex
      rc = c_pthread_mutex_init(item%loading_mtx, c_null_ptr)
      rc = c_pthread_mutex_lock(item%loading_mtx)

      item%datasetid = datasetid
      item%progress = 0
      item%elapsed = 0
      allocate (item%uri, source=strFilename) ! is it needed ?
      allocate (item%requested_flux, source=strFlux)
      call set_ok_status(item, .false.)
      call set_error_status(item, .false.)
      call set_header_status(item, .false.)

      ! start the timer
      call system_clock(count=item%start_time, count_rate=item%crate, count_max=item%cmax)

      ! re-set the timeout timer
      call system_clock(item%timestamp)

      bCluster = c_associated(root) .or. get_cluster_size() .gt. 0

      ! the other nodes can start reporting as soon as the dataset becomes visible
      if (bCluster .and. .not. c_associated(root)) call cache_vote_begin(item%datasetid, size(item%datasetid), c_loc(item))

      call insert_dataset(item%datasetid, size(item%datasetid), c_loc(item))

      ! start the timer
      call system_clock(count=start, count_rate=crate, count_max=cmax)

      allocate (character(dir_len + 1 + datasetid_len)::cache)

      cache_idx = 1
      cache_len = 0
      bSuccess = .false.
      bDamaged = .false.
      decision = CACHE_INDEPENDENT
      token = 0

      if (discard) decision = CACHE_DISCARD

      if (bCluster) then
         token = cache_vote_token()

         ! the dataset might have only just expired, wait until its cache has been written
         do while (cache_write_in_progress(item%datasetid, size(item%datasetid)) .ne. 0)
            if (c_associated(root) .and. .not. discard) then
               rc = cache_vote_client(root, item%datasetid, size(item%datasetid), CACHE_VOTE_BUSY, token)
            end if

            call msleep(250)
         end do
      end if

      do while (cache_idx .lt. dir_len .and. .not. discard)
         ! try each successive cache
         cache_len = 0

         do i = 1, int(dir_len, kind=4)
            if (cache_idx .gt. dir_len) exit

            if (dir(cache_idx) .eq. ':') then
               cache_idx = cache_idx + 1
               exit
            end if

            cache(i:i) = dir(cache_idx)
            cache_len = cache_len + 1
            cache_idx = cache_idx + 1
         end do

         print *, 'cache directory: ', cache(1:cache_len)

         ! append a slash
         cache_len = cache_len + 1
         cache(cache_len:cache_len) = '/'

         ! and append the datasetid
         do i = 1, int(datasetid_len, kind=4)
            cache(cache_len + i:cache_len + i) = datasetid(i)
         end do

         cache_len = cache_len + int(datasetid_len, kind=4)

         print *, 'trying a cache file: ', cache(1:cache_len)

         ! try each cache directory
         call load_dataset(item, cache(1:cache_len), root, bSuccess, bDamaged)

         if (bSuccess) exit

         if (bDamaged) then
            print *, '[WARNING] a damaged cache: ', cache(1:cache_len)

            call rmcache(cache(1:cache_len)//c_null_char)
         end if
      end do

      ! each cluster node caches different channels: re-reading the FITS file on just one node would duplicate
      ! the channels held by the others, so either all the nodes use their caches or none of them does
      if (bCluster .and. .not. discard) then
         channels = CACHE_VOTE_NONE

         if (bSuccess) then
            if (item%naxis .eq. 1 .or. item%naxis .eq. 2 .or. item%naxes(3) .eq. 1) then
               channels = CACHE_VOTE_NOT_CUBE
            else
               ! already validated by <load_dataset>
               INQUIRE (FILE=cache(1:cache_len)//'/index', SIZE=index_size)
               channels = int(index_size/4, kind=c_int)
            end if
         end if

         if (c_associated(root)) then
            decision = cache_vote_client(root, item%datasetid, size(item%datasetid), channels, token)
         else
            decision = cache_vote_root(item%datasetid, size(item%datasetid), channels, item%naxes(3))
         end if

         print *, item%datasetid, ': cached channels:', channels, ', cluster decision:', decision
      end if

      if (bCluster .and. decision .eq. CACHE_DISCARD) then
         call remove_cached_dataset(datasetid, dir)

         bSuccess = .false.

         ! otherwise the global statistics would not be calculated after reading the FITS file
         item%video = .false.
      end if

      if (bSuccess .and. decision .ne. CACHE_ERROR) then
         ! everything else needed by the clients is already in place
         if (allocated(item%hdr)) call set_header_status(item, .true.)
         call set_image_status(item, .true.)
      end if

      ! if the cache file cannot be found / read, use the underlying FITS file
      if (decision .eq. CACHE_ERROR) then
         print *, 'CRITICAL ERROR: the cluster nodes do not hold all the channels of ', item%datasetid
         bSuccess = .false.
      else if (.not. bSuccess) then
         call read_fits_file(item, strFilename, strFlux, root, bSuccess)
      else
         !if (item%naxis .eq. 2 .or. item%naxes(3) .eq. 1) then
         if (item%naxis .eq. 1 .or. item%naxis .eq. 2 .or. item%naxes(3) .eq. 1) then
            call update_progress(item, 1)
         else
            ! if it's a 3D cube restore the channel information too
            call load_cube(item, cache(1:cache_len), root, bSuccess)

            if (.not. bSuccess) then
               ! the FITS file will be used the next time the dataset is opened (by all the cluster nodes)
               call rmcache(cache(1:cache_len)//c_null_char)

               if (c_associated(root)) call submit_read_error(root, item%datasetid, size(item%datasetid))
            end if
         end if
      end if

      ! end the timer
      call system_clock(finish)
      elapsed = real(finish - start)/real(crate)

      print *, "finished loading ", item%datasetid, ", bSuccess: ", bSuccess, ", elapsed time: ", elapsed, " [s]"

      ! reset the timeout clock
      call reset_clock(item)

      ! set the error status upon failure
      if (.not. bSuccess) then
         ! start the timer and set the timestamp
         call system_clock(count=item%start_time, count_rate=item%crate, count_max=item%cmax)

         ! lock the mutex
         rc = c_pthread_mutex_lock(item%timestamp_mtx)

         ! re-set the timeout timer
         call system_clock(item%timestamp)

         ! unlock the mutex
         rc = c_pthread_mutex_unlock(item%timestamp_mtx)

         call set_error_status(item, .true.)
      end if

      ! unlock the loading mutex
      rc = c_pthread_mutex_unlock(item%loading_mtx)

   end subroutine load_dataset_or_fits

   subroutine parse_fits_header(item, unit, naxis, naxes, bitpix)
      implicit none

      type(dataset), pointer, intent(inout) :: item
      integer, intent(in) :: unit
      integer, intent(inout) :: naxis, bitpix
      integer, intent(inout) :: naxes(4)

      integer :: i, j, status, nkeys, nspace, hdutype
      character :: record*80, key*10, value*70, comment*70

      status = 0
      j = 0

      record = ''
      key = ''
      value = ''
      comment = ''

      bitpix = 0
      naxis = 0
      naxes = (/0, 0, 0, 0/)

      j = 0
100   continue
      j = j + 1

      print *, 'Header listing for HDU', j

      ! The FTGHSP subroutine returns the number of existing keywords in the
      ! current header data unit(CHDU), not counting the required END keyword,
      call ftghsp(unit, nkeys, nspace, status)

      ! Read each 80 - character keyword record, and print it out.
      block
         integer pos

         ! allocate a header character array
         ! one extra character to hold the C '\0'
         if (.not. allocated(item%hdr)) allocate (item%hdr(80*nkeys + 1))
         item%hdr = c_null_char
         print *, 'item%hdr::allocated space for', (80*nkeys + 1), 'characters; size:', size(item%hdr)

         do i = 1, nkeys
            status = 0; call ftgrec(unit, i, record, status)

            ! split the record into a key and a value
            !key = record(1:10)
            !value = record(11:80)

            ! print *, record
            ! print *, key, '-->', value

            ! copy the characters one by one
            ! Fortran string operations are frustrating
            do pos = 1, 80
               item%hdr(pos + (i - 1)*80) = record(pos:pos)
            end do

            ! print *, record, '<--->', item%hdr(1 + (i - 1)*80:i*80)

            pos = index(record, 'ASTRO-F')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'logistic'
            end if

            pos = index(record, 'HSCPIPE')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'ratio'
            end if

            call lower_case(record)

            pos = index(record, 'suzaku')
            if (pos .ne. 0) go to 110

            pos = index(record, 'hitomi')
            if (pos .ne. 0) go to 110

            pos = index(record, 'x-ray')
            if (pos .ne. 0) go to 110

            cycle

            ! enable X-RAY settings
110         block
               item%is_optical = .false.
               item%is_xray = .true.
               item%flux = 'legacy'
               item%ignrval = -1.0
            end block

         end do

      end block

      ! Print out an END record, and a blank line to mark the end of the header.
      if (status .eq. 0) then
         ! print *, 'END'
         ! print *, ' '
      end if

      status = 0; call FTGKYS(unit, 'FRAMEID', item%frameid, comment, status)

      ! further examine the datasetid for any hints
      if (status .eq. 0 .and. LEN_TRIM(value) .gt. 0) then
         block
            integer pos

            pos = index(item%frameid, 'SUPM')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'ratio'
            end if

            pos = index(item%frameid, 'MCSM')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'ratio'
            end if
         end block
      end if

      status = 0; call FTGKYS(unit, 'BTYPE', item%btype, comment, status)

      status = 0; call FTGKYS(unit, 'BUNIT', item%bunit, comment, status)

      status = 0; call FTGKYD(unit, 'IGNRVAL', item%ignrval, comment, status)
      if (status .ne. 0 .and. .not. item%is_xray) item%ignrval = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CRVAL1', item%crval1, comment, status)
      if (status .ne. 0) item%crval1 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CDELT1', item%cdelt1, comment, status)
      if (status .ne. 0) item%cdelt1 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CRPIX1', item%crpix1, comment, status)
      if (status .ne. 0) item%crpix1 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CRVAL2', item%crval2, comment, status)
      if (status .ne. 0) item%crval2 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CDELT2', item%cdelt2, comment, status)
      if (status .ne. 0) item%cdelt2 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CRPIX2', item%crpix2, comment, status)
      if (status .ne. 0) item%crpix2 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CRVAL3', item%crval3, comment, status)
      if (status .ne. 0) item%crval3 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CDELT3', item%cdelt3, comment, status)
      if (status .ne. 0) item%cdelt3 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CRPIX3', item%crpix3, comment, status)
      if (status .ne. 0) item%crpix3 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'BMAJ', item%bmaj, comment, status)
      if (status .ne. 0) item%bmaj = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'BMIN', item%bmin, comment, status)
      if (status .ne. 0) item%bmin = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'BPA', item%bpa, comment, status)
      if (status .ne. 0) item%bpa = ieee_value(0.D0, ieee_quiet_nan)

      ! either keyword is valid
      status = 0; call FTGKYD(unit, 'RESTFRQ', item%restfrq, comment, status)
      status = 0; call FTGKYD(unit, 'RESTFREQ', item%restfrq, comment, status)

      status = 0; call FTGKYD(unit, 'OBSRA', item%obsra, comment, status)
      if (status .ne. 0) item%obsra = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'OBSDEC', item%obsdec, comment, status)
      if (status .ne. 0) item%obsdec = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'DATAMIN', item%datamin, comment, status)
      ! if (status .ne. 0) item%datamin = ieee_value(0.D0, ieee_quiet_nan)
      if (status .ne. 0) item%datamin = -1.0D30

      status = 0; call FTGKYD(unit, 'DATAMAX', item%datamax, comment, status)
      ! if (status .ne. 0) item%datamax = ieee_value(0.D0, ieee_quiet_nan)
      if (status .ne. 0) item%datamax = 1.0D30

      ! either keyword is valid
      status = 0; call FTGKYS(unit, 'LINE', item%line, comment, status)
      status = 0; call FTGKYS(unit, 'J_LINE', item%line, comment, status)

      status = 0; call FTGKYS(unit, 'FILTER', item%filter, comment, status)

      status = 0; call FTGKYS(unit, 'RA', item%ra, comment, status)

      status = 0; call FTGKYS(unit, 'DEC', item%dec, comment, status)

      status = 0; call FTGKYS(unit, 'RADESYS', item%radesys, comment, status)

      status = 0; call FTGKYS(unit, 'RADECSYS', item%radesys, comment, status)

      status = 0; call FTGKYS(unit, 'SPECSYS', item%specsys, comment, status)

      status = 0; call FTGKYS(unit, 'TIMESYS', item%timesys, comment, status)

      status = 0; call FTGKYS(unit, 'OBJECT', item%object, comment, status)

      ! Subaru HSC also uses 'DATE-AVG' for the observation mid-point, so try that first
      status = 0; call FTGKYS(unit, 'DATE-AVG', item%date_obs, comment, status)

      status = 0; call FTGKYS(unit, 'DATE-OBS', item%date_obs, comment, status)

      status = 0; call FTGKYS(unit, 'CUNIT1', item%cunit1, comment, status)

      status = 0; call FTGKYS(unit, 'CUNIT2', item%cunit2, comment, status)

      status = 0; call FTGKYS(unit, 'CUNIT3', item%cunit3, comment, status)

      status = 0; call FTGKYS(unit, 'CTYPE1', item%ctype1, comment, status)

      status = 0; call FTGKYS(unit, 'CTYPE2', item%ctype2, comment, status)

      status = 0; call FTGKYS(unit, 'CTYPE3', item%ctype3, comment, status)

      status = 0; call FTGKYD(unit, 'CD1_1', item%cd1_1, comment, status)
      if (status .ne. 0) item%cd1_1 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CD1_2', item%cd1_2, comment, status)
      if (status .ne. 0) item%cd1_2 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CD2_1', item%cd2_1, comment, status)
      if (status .ne. 0) item%cd2_1 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYD(unit, 'CD2_2', item%cd2_2, comment, status)
      if (status .ne. 0) item%cd2_2 = ieee_value(0.D0, ieee_quiet_nan)

      status = 0; call FTGKYJ(unit, 'BIN-FCT1', item%bin_fct1, comment, status)

      status = 0; call FTGKYJ(unit, 'BIN-FCT2', item%bin_fct2, comment, status)

      status = 0; call FTGKYS(unit, 'CTYPE4', value, comment, status)

      ! handle the Stokes parameters
      if (status .eq. 0 .and. LEN_TRIM(value) .gt. 0) then
         ! first convert the value to lower case
         call lower_case(value)

         block
            integer pos

            pos = index(value, 'stokes')
            if (pos .ne. 0) item%is_stokes = .true.
         end block

      end if

      status = 0; call FTGKYS(unit, 'TELESCOP', value, comment, status)

      ! handle the telescope
      if (status .eq. 0 .and. LEN_TRIM(value) .gt. 0) then
         ! first convert the value to lower case
         call lower_case(value)

         block
            integer pos

            pos = index(value, 'alma')
            if (pos .ne. 0) item%is_optical = .false.

            pos = index(value, 'aste')
            if (pos .ne. 0) item%is_optical = .false.

            pos = index(value, 'vla')
            if (pos .ne. 0) item%is_optical = .false.

            pos = index(value, 'ska')
            if (pos .ne. 0) item%is_optical = .false.

            pos = index(value, 'nro')
            if (pos .ne. 0) item%is_optical = .false.

            pos = index(value, 'nro45')
            if (pos .ne. 0) then
               item%is_optical = .false.
               item%flux = 'logistic'
            end if

            pos = index(value, 'subaru')
            if (pos .ne. 0) item%is_optical = .true.

            pos = index(value, 'chandra')
            if (pos .ne. 0) then
               item%is_optical = .false.
               item%is_xray = .true.
            end if

            pos = index(value, 'kiso')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'ratio'
            end if
         end block

      end if

      status = 0; call FTGKYS(unit, 'INSTRUME', value, comment, status)

      ! Fall back to HIERARCH variant if not found, or if value is blank
      if (status .ne. 0 .or. LEN_TRIM(value) .eq. 0) then
         status = 0
         call FTGKYS(unit, 'HIERARCH INSTRUMENT', value, comment, status)
      end if

      ! handle the instrument
      if (status .eq. 0 .and. LEN_TRIM(value) .gt. 0) then
         ! first convert the value to lower case
         call lower_case(value)

         block
            integer pos

            pos = index(value, 'hds')
            if (pos .ne. 0) item%is_spectrum = .true.

            pos = index(value, 'hsc')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'ratio'
            end if

            pos = index(value, 'hyper suprime-cam')
            if (pos .ne. 0) then
               item%is_optical = .true.
               item%flux = 'ratio'
            end if
         end block
      end if

      ! Try moving to the next extension in the FITS file, if it exists.
      ! The FTMRHD subroutine attempts to move to the next HDU, as specified by
      ! the second parameter.This subroutine moves by a relative number of
      ! HDUs from the current HDU.The related FTMAHD routine may be used to
      ! move to an absolute HDU number in the FITS file.If the end - of - file is
      ! encountered when trying to move to the specified extension, then a
      ! status = 107 is returned.

      ! reset the status
      status = 0

      !  Determine the size of the data cube
      ! new subroutines (! LL for kind=8)
      call FTGIPR(unit, 4, bitpix, naxis, naxes, status)
      print *, 'FTGIPR :: bitpix:', bitpix, ' naxis:', naxis, ' naxes:', naxes, ' status:', status

      if (status .ne. 0 .or. naxis .eq. 0) then
         ! do this only if naxis is still 0
         call ftmrhd(unit, 1, hdutype, status)

         if (status .eq. 0) then
            ! reset the header
            if (allocated(item%hdr)) then
               print *, 'DEALLOCATING item%hdr'
               deallocate (item%hdr)
            end if

            ! success, so jump back and print out keywords in this extension
            print *, "GO TO 100"
            go to 100

         else if (status .eq. 107) then
            ! hit end of file, so quit
            status = 0
         end if
      end if

   end subroutine parse_fits_header

   subroutine read_fits_header(ptr, unit, filesize) BIND(C, name='read_fits_header')
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: ptr
      integer(kind=c_int), intent(in), value :: unit
      integer(kind=c_size_t), intent(in), value :: filesize

      ! FITS header
      integer naxis, bitpix
      integer naxes(4)
      integer(kind=8) :: npixels

      integer :: i, j, start, end, max_planes
      integer(kind=c_int) :: rc
      logical :: bSuccess

      type(dataset), pointer :: item

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the loading mutex
      rc = c_pthread_mutex_lock(item%loading_mtx)

      naxis = 0
      naxes = (/0, 0, 0, 0/)
      bSuccess = .false.

      ! reset the FITS header
      if (allocated(item%hdr)) deallocate (item%hdr)

      ! read the FITS header
      call parse_fits_header(item, unit, naxis, naxes, bitpix)

      !  Check that it found at least both NAXIS1 and NAXIS2 keywords.
      ! HDS only has 1 axis, so we need to check for NAXIS1
      if (naxis .lt. 1) then
         print *, 'READIMAGE failed to read the NAXISn keywords.'
         call set_error_status(item, .true.)

         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! force the second dimension to be 1 for 1D images (e.g. spectra)
      if (naxis .eq. 1) naxes(2) = 1

      ! detect the FITS header types and units (frequency, velocity)
      call frame_reference_type(item)
      call frame_reference_unit(item)

      item%bitpix = bitpix
      item%naxis = naxis
      item%naxes = naxes

      if (ieee_is_nan(item%ignrval)) then
         item%ignrval = -1.0E30
      end if

      ! start the timer
      call system_clock(count=item%start_time, count_rate=item%crate, count_max=item%cmax)

      if (item%is_stokes) then
         ! up to 4 planes: Stokes I, Q, U and V
         max_planes = min(4, naxes(4))
      else
         max_planes = 1
      end if

      ! reset the progress
      ! progress is being handled differently for URL-based datasets
      ! the total is now given by the number of pixels in the FITS file (including polarisation planes)
      if (naxis .eq. 1) then
         npixels = int(naxes(1), kind=8)
      else if (naxis .eq. 2) then
         npixels = int(naxes(1), kind=8)*int(naxes(2), kind=8)
      else if (naxis .eq. 3) then
         npixels = int(naxes(1), kind=8)*int(naxes(2), kind=8)*int(naxes(3), kind=8)
      else if (naxis .eq. 4) then
         npixels = int(naxes(1), kind=8)*int(naxes(2), kind=8)*int(naxes(3), kind=8)*int(naxes(4), kind=8)
      else
         npixels = 0
      end if

      item%filesize = filesize

      if (item%is_spectrum) item%datamin = 0.0

      call set_progress(item, int(0, kind=8), npixels)
      call set_header_status(item, .true.)

      ! only for data cubes
      if (naxis .gt. 2 .and. naxes(3) .gt. 1) then
         ! the whole range
         start = 1
         end = naxes(3)

         if (allocated(item%compressed)) deallocate (item%compressed)
         allocate (item%compressed(start:end, max_planes))

         do j = 1, max_planes
            do i = start, end
               nullify (item%compressed(i, j)%ptr)
            end do
         end do

         if (allocated(item%frame_min)) deallocate (item%frame_min)
         allocate (item%frame_min(start:end, max_planes))

         if (allocated(item%frame_max)) deallocate (item%frame_max)
         allocate (item%frame_max(start:end, max_planes))

         if (allocated(item%frame_median)) deallocate (item%frame_median)
         allocate (item%frame_median(start:end, max_planes))

         ! spectra
         if (allocated(item%mean_spectrum)) deallocate (item%mean_spectrum)
         allocate (item%mean_spectrum(naxes(3), max_planes))

         if (allocated(item%integrated_spectrum)) deallocate (item%integrated_spectrum)
         allocate (item%integrated_spectrum(naxes(3), max_planes))

         ! zero-out the spectra
         item%mean_spectrum = 0.0
         item%integrated_spectrum = 0.0

         item%frame_min = 1.0E30
         item%frame_max = -1.0E30
         item%frame_median = ieee_value(0.0, ieee_quiet_nan)
      end if

      bSuccess = .true.
      print *, 'read_fits_header bSuccess:', bSuccess

      ! unlock the loading mutex
      rc = c_pthread_mutex_unlock(item%loading_mtx)

   end subroutine read_fits_header

   subroutine read_fits_file(item, filename, flux, root, bSuccess)
      use omp_lib
      implicit none

      type(dataset), pointer, intent(inout) :: item
      character(len=*), intent(in) :: filename, flux
      ! the pointer will be passed back to C when requesting FITS file ranges
      ! from the root node and submitting results to the cluster root
      type(c_ptr), intent(in) :: root
      logical, intent(out) ::  bSuccess

      integer status, group, unit, readwrite, blocksize, i, k, max_planes ! k goes over the polarisation planes (up to 4)
      integer naxis, bitpix
      integer cn, cm
      integer(kind=8) :: npixels, j, plane_offset
      integer naxes(4)
      integer cluster_size, max_threads, tid, frame, plane
      integer(c_int) :: start, end, num_per_node
      integer :: total_per_node
      integer, dimension(4) :: fpixels, lpixels, incs
      logical test_ignrval

      real :: nullval, tmp
      character :: record*80, key*10, value*70, comment*70
      logical :: anynull

      ! local buffers
      real(kind=4), allocatable :: local_buffer(:)
      logical(kind=1), allocatable :: local_mask(:)

      ! shared variables
      real(kind=4), allocatable :: pixels(:, :)
      logical(kind=1), allocatable :: mask(:)

      ! thread-local variables
      real(kind=c_float), allocatable, target :: thread_buffer(:)
      real(kind=c_float), allocatable, target :: thread_pixels(:, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:)
      real(kind=c_float), allocatable :: thread_arr(:, :)
      real(kind=c_float), allocatable :: thread_data(:)
      logical(kind=c_bool), allocatable, target :: data_mask(:)
      real(kind=c_float), target :: res(4)
      logical thread_bSuccess

      real mean_spec_val, int_spec_val
      real(kind=8) :: cdelt3
      real frame_min, frame_max, frame_median

      ! local statistics
      real(kind=4) :: dmin(4), dmax(4)

      ! OpenMP multi-threading
      integer, dimension(:), allocatable :: thread_units
      integer :: num_units
      logical :: unpadded

      integer(kind=c_int) :: rc

      if (.not. c_associated(root)) then
         print *, '[INFO] read_fits_file: opening '//filename//'; FLUX: '//flux
      end if

      ! print *, "[read_fits_file]::'", filename, "'", ", flux:'", flux, "'"

      naxis = 0
      naxes = (/0, 0, 0, 0/)
      bSuccess = .false.
      total_per_node = 0

      record = ''
      key = ''
      value = ''
      comment = ''

      ! reset the strings
      item%frameid = ''
      item%object = ''
      item%line = ''
      item%filter = ''
      item%date_obs = ''
      item%btype = ''
      item%bunit = ''
      item%radesys = ''
      item%specsys = ''
      item%timesys = ''
      item%ra = ''
      item%dec = ''

      ! special handling for the flux
      ! test the first character for 'N' ('NULL')
      if (allocated(item%flux)) deallocate (item%flux)
      if (flux(1:1) .ne. 'N') allocate (item%flux, source=flux)

      item%cunit1 = ''
      item%cunit2 = ''
      item%cunit3 = ''

      item%ctype1 = ''
      item%ctype2 = ''
      item%ctype3 = ''

      item%dmin = ieee_value(0.0, ieee_quiet_nan)
      item%dmax = ieee_value(0.0, ieee_quiet_nan)
      item%dmedian = ieee_value(0.0, ieee_quiet_nan)

      item%dmad = ieee_value(0.0, ieee_quiet_nan)
      item%dmadN = ieee_value(0.0, ieee_quiet_nan)
      item%dmadP = ieee_value(0.0, ieee_quiet_nan)

      ! reset the FITS header
      if (allocated(item%hdr)) deallocate (item%hdr)

      ! The STATUS parameter must always be initialized.
      status = 0

      rc = c_pthread_mutex_lock(file_unit_mtx)

      ! Get an unused Logical Unit Number to use to open the FITS file.
      call ftgiou(unit, status)

      if (status .ne. 0) then
         rc = c_pthread_mutex_unlock(file_unit_mtx)
         return
      end if

      item%unit = unit

      ! open the FITS file, with read - only access.The returned BLOCKSIZE
      ! parameter is obsolete and should be ignored.
      readwrite = 0
      call ftopen(unit, filename, readwrite, blocksize, status)

      if (status .ne. 0) then
         ! free the unit before another thread can obtain it, and forget it so that it is not closed again later
         rc = 0; call ftfiou(unit, rc)
         item%unit = -1
      end if

      rc = c_pthread_mutex_unlock(file_unit_mtx)

      if (status .ne. 0) then
         return
      end if

      ! obtain file size
      inquire (FILE=filename, SIZE=item%filesize)
      print *, 'filename: ', filename, ', filesize:', item%filesize

      ! read the FITS header
      call parse_fits_header(item, unit, naxis, naxes, bitpix)

      !  Check that it found at least both NAXIS1 and NAXIS2 keywords.
      ! HDS only has 1 axis, so we need to check for NAXIS1 only.
      if (naxis .lt. 1) then
         print *, 'READIMAGE failed to read the NAXISn keywords.'
         go to 200
      end if

      ! force the second dimension to be 1 for 1D images (e.g. spectra)
      if (naxis .eq. 1) naxes(2) = 1

      ! detect the FITS header types and units (frequency, velocity)
      call frame_reference_type(item)
      call frame_reference_unit(item)

      item%bitpix = bitpix
      item%naxis = naxis
      item%naxes = naxes

      if (item%is_spectrum) item%datamin = 0.0

      ! start the timer
      call system_clock(count=item%start_time, count_rate=item%crate, count_max=item%cmax)

      ! reset the progress
      if (naxis .eq. 1 .or. naxis .eq. 2 .or. naxes(3) .eq. 1) then
         call set_progress(item, int(0, kind=8), int(1, kind=8))
      else
         call set_progress(item, int(0, kind=8), int(naxes(3), kind=8))
      end if

      print *, 'BITPIX:', bitpix, 'NAXIS:', naxis, 'NAXES:', naxes
      print *, '#no. pixels:', naxes(1)*naxes(2)

      group = 1
      nullval = 0

      dmin = 1.0E30
      dmax = -1.0E30

      ! allocate the buffer
      npixels = int(naxes(1), kind=8)*int(naxes(2), kind=8)

      ! by default compressed is dimension(naxes(1)/DIM, naxes(2)/DIM)
      cn = naxes(1)/DIM
      cm = naxes(2)/DIM

      ! but the input dimensions might not be divisible by 4
      if (mod(naxes(1), DIM) .ne. 0) cn = cn + 1
      if (mod(naxes(2), DIM) .ne. 0) cm = cm + 1

      ! now read the 3D FITS data cube (successive 2D planes)
      if (npixels .eq. 0) then
         ! skip memory allocation / reading
         go to 200
      end if

      ! should we be checking values against ignrval ?
      if (ieee_is_nan(item%ignrval)) then
         test_ignrval = .false.
         item%ignrval = -1.0E30
      else
         test_ignrval = .true.
      end if

      if (item%is_stokes) then
         ! up to 4 planes: Stokes I, Q, U and V
         max_planes = min(4, naxes(4))
      else
         max_planes = 1
      end if

      ! calculate the range for each image
      if (naxis .eq. 1 .or. naxis .eq. 2 .or. naxes(3) .eq. 1) then
         call set_header_status(item, .true.)

         ! read a 2D image on the root node only
         ! client nodes can skip 2D images
         if (c_associated(root)) then
            bSuccess = .true. ! setting this to .true. prevents the error from getting set further on
            return
         end if

         total_per_node = total_per_node + 1

         ! starting bounds
         fpixels = (/1, 1, 1, 1/)

         if (item%is_stokes) then
            ! ending bounds
            lpixels = (/naxes(1), naxes(2), 1, naxes(4)/)

            ! local intensity pixels
            allocate (local_buffer(npixels*int(naxes(4), kind=8)))
         else
            ! ending bounds
            lpixels = (/naxes(1), naxes(2), 1, 1/)

            ! local pixels
            allocate (local_buffer(npixels))
         end if

         ! local mask
         allocate (local_mask(npixels))
         local_mask = .true.

         ! do not skip over any pixels
         incs = 1

         ! reset the status
         status = 0

         ! use a code capable of supporting very large 2D images
         call ftgsve(unit, group, naxis, naxes, fpixels, lpixels, incs, nullval, local_buffer, anynull, status)

         if (status .ne. 0) call read_unpadded_pixels(unit, filename, bitpix, 0_8,&
         & size(local_buffer, kind=8), local_buffer, status)

         ! abort upon an error
         if (status .ne. 0) then
            call set_read_error(c_loc(item))
            go to 200
         end if

         ! go through all planes
         do k = 1, max_planes
            plane_offset = int(k - 1, kind=8)*npixels

            ! calculate the min/max values
            do j = 1, npixels

               tmp = local_buffer(j + plane_offset)

               if ((.not. ieee_is_nan(tmp)) .and. (tmp .ge. item%datamin) .and. (tmp .le. item%datamax)) then
                  if (test_ignrval) then
                     if (abs(tmp - item%ignrval) .le. epsilon(tmp)) then
                        ! skip the IGNRVAL pixels
                        local_buffer(j + plane_offset) = 0.0
                        local_mask(j) = .false.
                        cycle
                     end if
                  end if

                  dmin(k) = min(dmin(k), tmp)
                  dmax(k) = max(dmax(k), tmp)
               else
                  local_buffer(j + plane_offset) = 0.0
                  local_mask(j) = .false.
               end if

            end do
         end do

         item%dmin = dmin
         item%dmax = dmax

         call update_progress(item, 1)

         ! pixels: naxes(1) x naxes(2) x max_planes
         item%pixels = reshape(local_buffer, (/naxes(1), naxes(2), max_planes/))
         ! mask: naxes(1) x naxes(2)
         item%mask = reshape(local_mask, naxes(1:2))

         call set_image_status(item, .true.)
      else
         ! read a range of 2D planes in parallel on each cluster node

         ! get the number of extra nodes in a cluster (0 for a single node)
         cluster_size = get_cluster_size()

         ! interleave computation with disk access
         ! cap the number of threads to avoid system overload
         if (cluster_size .eq. 0) then
            ! a single node, increase the number of threads but cap it
            ! cap the number of threads for NFS-mounted file systems
            max_threads = min(get_max_threads(), 16)
         else
            max_threads = min(get_max_threads(), 4)
         end if

         print *, "<read_fits_file> max_threads:", max_threads, "cluster_size:", cluster_size, "max_planes:", max_planes

         ! initially the whole range
         start = 1
         end = naxes(3)
         total_per_node = 0

         if (allocated(item%compressed)) deallocate (item%compressed)
         allocate (item%compressed(start:end, max_planes))

         do j = 1, max_planes
            do i = start, end
               nullify (item%compressed(i, j)%ptr)
            end do
         end do

         if (allocated(item%frame_min)) deallocate (item%frame_min)
         allocate (item%frame_min(start:end, max_planes))

         if (allocated(item%frame_max)) deallocate (item%frame_max)
         allocate (item%frame_max(start:end, max_planes))

         if (allocated(item%frame_median)) deallocate (item%frame_median)
         allocate (item%frame_median(start:end, max_planes))

         ! spectra
         if (allocated(item%mean_spectrum)) deallocate (item%mean_spectrum)
         allocate (item%mean_spectrum(naxes(3), max_planes))

         if (allocated(item%integrated_spectrum)) deallocate (item%integrated_spectrum)
         allocate (item%integrated_spectrum(naxes(3), max_planes))

         allocate (pixels(npixels, max_planes))
         allocate (mask(npixels))

         pixels = 0.0
         mask = .false.
         thread_bSuccess = .true.

         call get_cdelt3(item, cdelt3)

         ! zero-out the spectra
         item%mean_spectrum = 0.0
         item%integrated_spectrum = 0.0

         item%frame_min = 1.0E30
         item%frame_max = -1.0E30
         item%frame_median = ieee_value(0.0, ieee_quiet_nan)

         print *, '<read_fits_file> cube array allocations completed'
         call set_header_status(item, .true.)

         ! allocate the thread-local FITS file units
         if (.not. allocated(thread_units)) then
            allocate (thread_units(max_threads))
            thread_units = -1
            num_units = 0

            ! open the thread-local FITS file if necessary
            do i = 1, max_threads
               if (thread_units(i) .eq. -1) then
                  ! The STATUS parameter must always be initialized.
                  status = 0

                  rc = c_pthread_mutex_lock(file_unit_mtx)

                  ! Get an unused Logical Unit Number to use to open the FITS file.
                  call ftgiou(unit, status)

                  if (status .ne. 0) then
                     rc = c_pthread_mutex_unlock(file_unit_mtx)
                     cycle
                  end if

                  ! open the FITS file, with read - only access.The returned BLOCKSIZE
                  ! parameter is obsolete and should be ignored.
                  readwrite = 0
                  call ftopen(unit, filename, readwrite, blocksize, status)

                  ! free the unit before another thread can obtain it
                  if (status .ne. 0) then
                     rc = 0; call ftfiou(unit, rc)
                  end if

                  rc = c_pthread_mutex_unlock(file_unit_mtx)

                  if (status .ne. 0) then
                     print *, 'thread ', i, ': error opening '//filename
                     cycle
                  end if

                  num_units = num_units + 1
                  thread_units(num_units) = unit
               end if
            end do

            ! only use as many threads as there are open files (each thread needs its own)
            if (num_units .eq. 0) then
               print *, 'CRITICAL ERROR: no FITS file units available for '//filename
               unit = item%unit
               deallocate (thread_units)
               if (c_associated(root)) call submit_read_error(root, item%datasetid, size(item%datasetid))
               call set_read_error(c_loc(item))
               go to 200
            end if

            max_threads = num_units
         end if

         !$omp PARALLEL DEFAULT(SHARED) SHARED(item)&
         !$omp& SHARED(thread_units, group, naxis, naxes, nullval)&
         !$omp& PRIVATE(tid, start, end, frame, num_per_node, anynull, status)&
         !$omp& PRIVATE(j, plane, plane_offset, fpixels, lpixels, incs, tmp, frame_min, frame_max, frame_median)&
         !$omp& PRIVATE(mean_spec_val, int_spec_val)&
         !$omp& PRIVATE(thread_buffer, thread_pixels, thread_mask, thread_arr)&
         !$omp& PRIVATE(thread_data, data_mask, res, unpadded)&
         !$omp& REDUCTION(.and.:thread_bSuccess)&
         !$omp& REDUCTION(max:dmax)&
         !$omp& REDUCTION(min:dmin)&
         !$omp& REDUCTION(+:total_per_node)&
         !$omp& NUM_THREADS(max_threads)
         tid = 1 + OMP_GET_THREAD_NUM()

         ! reset the private variables
         start = 0
         end = 0
         num_per_node = 0
         total_per_node = 0
         unpadded = .false.

         ! allocate thread buffers
         allocate (thread_buffer(npixels))
         allocate (thread_arr(item%naxes(1), item%naxes(2)))
         allocate (thread_data(npixels))
         allocate (data_mask(npixels))

         allocate (thread_pixels(npixels, max_planes))
         allocate (thread_mask(npixels))

         thread_pixels = 0.0
         thread_mask = .false.

         do
            ! update the progress with work done so far
            if (num_per_node .gt. 0) then
               call update_progress(item, num_per_node)
               num_per_node = 0
            end if

            ! dynamically request / get the range blocks
            if (.not. c_associated(root)) then
               ! a direct (local) request
               call get_channel_range(item, start, end, status)
            else
               ! submit work completed in the previous step (<num_per_node>)
               ! fetch the range from the root node via HTTP
               ! a C function defined in http.c
               call fetch_channel_range(root, item%datasetid, size(item%datasetid), start, end, max_planes, naxes(3), status,&
               &c_loc(item%frame_min), c_loc(item%frame_max), c_loc(item%frame_median),&
               &c_loc(item%mean_spectrum), c_loc(item%integrated_spectrum))
            end if

            ! LOOP EXIT
            ! -2 : a catastrophic error
            ! -1 : end of FITS file (no more work to do)

            ! LOOP CONTINUE
            ! 0 : OK
            ! 1 : accepted, header not ready yet
            if (status .lt. 0) then
               ! print *, "status = ", status
               exit ! one comparison handles it all, neat!
            end if

            ! process the block
            if ((start .gt. 0) .and. (end .gt. 0)) then
               num_per_node = end - start + 1
               ! print *, "TID", tid, 'START', start, 'END', end, 'NUM_PER_NODE', num_per_node

               ! get a current OpenMP thread (starting from 0 as in C)
               tid = 1 + OMP_GET_THREAD_NUM()

               ! a "plain" DO LOOP
               do frame = start, end
                  ! do not waste time if a read error has already occurred
                  if (.not. thread_bSuccess) exit

                  total_per_node = total_per_node + 1

                  do plane = 1, max_planes

                     ! starting bounds
                     fpixels = (/1, 1, frame, plane/)

                     ! ending bounds
                     lpixels = (/naxes(1), naxes(2), frame, plane/)

                     ! do not skip over any pixels
                     incs = 1

                     ! reset the status
                     status = 0

                     if (thread_units(tid) .ne. -1) then
                        if (.not. unpadded) then
                           call ftgsve(thread_units(tid), group, naxis, naxes,&
                           & fpixels, lpixels, incs, nullval, thread_buffer(:), anynull, status)

                           ! CFITSIO reports an incomplete block only once, then it returns the invalid block
                           ! from its buffer without any errors: do not use this unit again
                           if (status .ne. 0) unpadded = .true.
                        else
                           status = 108 ! READ_ERROR
                        end if

                        if (unpadded) call read_unpadded_pixels(thread_units(tid), filename, bitpix,&
                        & (int(plane - 1, kind=8)*naxes(3) + frame - 1)*npixels, npixels, thread_buffer, status)
                     else
                        thread_bSuccess = .false.
                        cycle
                     end if

                     ! abort upon errors
                     if (status .ne. 0) then
                        print *, 'error reading frame', frame
                        thread_bSuccess = .false.

                        if (status .gt. 0) then
                           call printerror(status)
                        end if

                        cycle
                     else
                        thread_bSuccess = thread_bSuccess .and. .true.
                     end if

                     frame_min = 1.0E30
                     frame_max = -1.0E30

                     res = (/frame_min, frame_max, 0.0, 0.0/)

                     ! the 'infamous' AVX-512 slowdown on the Apple Mac Pro ... a shame ...
                     call make_image_spectrumF32(c_loc(thread_buffer),&
                     & c_loc(thread_pixels(:, plane)), c_loc(thread_mask),&
                     &c_loc(data_mask), item%ignrval, item%datamin, item%datamax, cdelt3, c_loc(res), npixels)

                     frame_min = res(1)
                     frame_max = res(2)
                     mean_spec_val = res(3)
                     int_spec_val = res(4)

                     !print *, 'frame', frame, 'plane', plane, 'min', frame_min, 'max', !frame_max,&
                     !& 'mean_spec_val', mean_spec_val, 'int_spec_val', int_spec_val

                     item%frame_min(frame, plane) = frame_min
                     item%frame_max(frame, plane) = frame_max
                     ! item%frame_median(frame, plane) = median(pack(thread_buffer, data_mask))
                     item%frame_median(frame, plane) = hist_quantile(pack(thread_buffer, data_mask), frame_min, frame_max, 0.5)

                     dmin(plane) = min(dmin(plane), frame_min)
                     dmax(plane) = max(dmax(plane), frame_max)

                     item%mean_spectrum(frame, plane) = mean_spec_val
                     item%integrated_spectrum(frame, plane) = int_spec_val

                     ! compress the pixels
                     if (allocated(item%compressed) .and. allocated(thread_arr)) then
                        block
                           real :: ignrval, datamin, datamax

                           if (ieee_is_nan(item%ignrval)) then
                              ignrval = -1.0E30
                           else
                              ignrval = real(item%ignrval, kind=4)
                           end if

                           datamin = real(item%datamin, kind=4)
                           datamax = real(item%datamax, kind=4)

                           thread_arr(:, :) = reshape(thread_buffer, item%naxes(1:2))
                           item%compressed(frame, plane)%ptr => to_fixed(thread_arr(:, :),&
                           & frame_min, frame_max, ignrval, datamin, datamax)
                        end block
                     end if
                  end do
               end do

               ! an incomplete FITS file: do not report this block as done, stop all the other threads / nodes
               if (.not. thread_bSuccess) then
                  num_per_node = 0
                  call set_read_error(c_loc(item))

                  ! the root node hands out the work, it has to know too
                  if (c_associated(root)) call submit_read_error(root, item%datasetid, size(item%datasetid))

                  exit
               end if
            else
               ! no work done at this step
               start = 0
               end = 0
               num_per_node = 0
            end if
         end do

         !$omp critical
         pixels = pixels + thread_pixels
         mask = mask .or. thread_mask
         !$omp end critical

         ! release thread buffers
         if (allocated(thread_buffer)) deallocate (thread_buffer)
         if (allocated(thread_pixels)) deallocate (thread_pixels)
         if (allocated(thread_mask)) deallocate (thread_mask)
         if (allocated(thread_arr)) deallocate (thread_arr)
         if (allocated(thread_data)) deallocate (thread_data)
         if (allocated(data_mask)) deallocate (data_mask)

         !$omp END PARALLEL

         ! close any remaining thread file units
         if (allocated(thread_units)) then
            do i = 1, size(thread_units)
               if (thread_units(i) .eq. -1) cycle

               status = 0; call ftclos(thread_units(i), status)
               status = 0; call ftfiou(thread_units(i), status)
            end do

            deallocate (thread_units)
         end if

         if (.not. thread_bSuccess) then
            print *, 'CRITICAL ERROR: cannot read all the channels, the FITS file may be incomplete: '//filename

            unit = item%unit
            status = 0
            go to 200
         end if

         item%pixels = reshape(pixels, (/naxes(1), naxes(2), max_planes/))
         item%mask = reshape(mask, naxes(1:2))

         call set_image_status(item, .true.)
      end if

      print *, "total_per_node:", total_per_node
      call print_progress(item)

      bSuccess = .true.
      return

      ! The FITS file must always be closed before exiting the program.
      ! Any unit numbers allocated with FTGIOU must be freed with FTFIOU.
200   rc = 0
      call ftclos(unit, rc)
      rc = 0
      call ftfiou(unit, rc)

      ! the unit may be re-used by another dataset, do not close it again
      item%unit = -1

      call set_error_status(item, .true.)

      ! Check for any error, and if so print out error messages.
      ! The PRINTERROR subroutine is listed near the end of this file.
      if (status .gt. 0) then
         call printerror(status)
         return
      end if

   end subroutine read_fits_file

   !*************************************************************************
   subroutine printerror(status)

      ! This subroutine prints out the descriptive text corresponding to the
      ! error status value and prints out the contents of the internal
      ! error message stack generated by FITSIO whenever an error occurs.

      integer status
      character errtext*30, errmessage*80

      ! Check if status is OK(no error); if so, simply return
      if (status .le. 0) return

      ! The FTGERR subroutine returns a descriptive 30 - character text string that
      ! corresponds to the integer error status number.A complete list of all
      ! the error numbers can be found in the back of the FITSIO User's Guide.
      call ftgerr(status, errtext)
      print *, 'FITSIO Error Status =', status, ': ', errtext

      ! FITSIO usually generates an internal stack of error messages whenever
      ! an error occurs.These messages provide much more information on the
      ! cause of the problem than can be provided by the single integer error
      ! status value.The FTGMSG subroutine retrieves the oldest message from
      ! the stack and shifts any remaining messages on the stack down one
      ! position.FTGMSG is called repeatedly until a blank message is
      ! returned, which indicates that the stack is empty.Each error message
      ! may be up to 80 characters in length.Another subroutine, called
      ! FTCMSG, is available to simply clear the whole error message stack in
      ! cases where one is not interested in the contents.
      call ftgmsg(errmessage)
      do while (errmessage .ne. ' ')
         print *, errmessage
         call ftgmsg(errmessage)
      end do
   end subroutine printerror

   ! extern void process_frame(void *item, int frame, int plane, float *data, float *pixels, bool *mask, int64_t npixels);
   subroutine process_frame(ptr, frame, plane, data, cpixels, cmask, npixels, noplanes) BIND(C, name='process_frame')
      type(C_PTR), intent(in), value :: ptr
      integer(kind=c_int), intent(in), value :: frame, plane, noplanes
      integer(kind=c_int64_t), intent(in), value :: npixels
      real(kind=c_float), intent(in), target :: data(npixels)
      real(kind=c_float), intent(inout), target :: cpixels(npixels, noplanes)
      logical(kind=c_bool), intent(inout), target :: cmask(npixels)

      ! auxiliary arrays
      logical(kind=c_bool), target :: data_mask(npixels)
      real(kind=c_float), target :: res(4)

      integer :: max_planes
      real mean_spec_val, int_spec_val
      real(kind=8) :: cdelt3
      real frame_min, frame_max

      type(dataset), pointer :: item
      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      ! lock the loading mutex
      rc = c_pthread_mutex_lock(item%loading_mtx)

      ! return if there is no header
      if (get_header_status(ptr) .ne. 1) then
         call set_error_status(item, .true.)

         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! get max_planes
      if (item%is_stokes) then
         max_planes = min(4, item%naxes(4))
      else
         max_planes = 1
      end if

      print *, item%datasetid, "::process_frame:", frame, plane, npixels, max_planes, noplanes

      ! cross-check max_planes and noplanes
      if (noplanes .ne. max_planes) then
         print *, 'process_frame: noplanes mismatch:', noplanes, 'expected:', max_planes
         call set_error_status(item, .true.)

         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! first process the frame irrespective whether or not it is 2D or 3D

      call get_cdelt3(item, cdelt3)

      frame_min = 1.0E30
      frame_max = -1.0E30

      res = (/frame_min, frame_max, 0.0, 0.0/)

      call make_image_spectrumF32(c_loc(data), c_loc(cpixels(:, plane)), c_loc(cmask), &
      &c_loc(data_mask), item%ignrval, item%datamin, item%datamax, cdelt3, c_loc(res), npixels)

      frame_min = res(1)
      frame_max = res(2)
      mean_spec_val = res(3)
      int_spec_val = res(4)

      ! print *, 'frame', frame, 'min', frame_min, 'max', frame_max,&
      ! & 'mean_spec_val', mean_spec_val, 'int_spec_val', int_spec_val

      ! a 1D HDS spectrum or a 2D image
      if (item%naxis .eq. 1 .or. item%naxis .eq. 2 .or. item%naxes(3) .eq. 1) then
         item%dmin(plane) = frame_min
         item%dmax(plane) = frame_max

         if (plane .eq. max_planes) then
            item%pixels = reshape(cpixels, (/item%naxes(1), item%naxes(2), max_planes/))
            item%mask = reshape(cmask, item%naxes(1:2))

            call set_image_status(item, .true.)
         end if

         ! unlock the loading mutex
         rc = c_pthread_mutex_unlock(item%loading_mtx)
         return
      end if

      ! a data cube

      item%frame_min(frame, plane) = frame_min
      item%frame_max(frame, plane) = frame_max
      item%frame_median(frame, plane) = hist_quantile(pack(data, data_mask), frame_min, frame_max, 0.5)

      item%mean_spectrum(frame, plane) = mean_spec_val
      item%integrated_spectrum(frame, plane) = int_spec_val

      ! compress the pixels
      if (allocated(item%compressed)) then
         block
            real :: ignrval, datamin, datamax

            if (ieee_is_nan(item%ignrval)) then
               ignrval = -1.0E30
            else
               ignrval = real(item%ignrval, kind=4)
            end if

            datamin = real(item%datamin, kind=4)
            datamax = real(item%datamax, kind=4)

            item%compressed(frame, plane)%ptr => to_fixed_concurrent(reshape(data, item%naxes(1:2)),&
            & frame_min, frame_max, ignrval, datamin, datamax)
         end block
      end if

      ! check if it's the last frame
      if (frame .eq. item%naxes(3) .and. plane .eq. max_planes) then
         item%pixels = reshape(cpixels, (/item%naxes(1), item%naxes(2), max_planes/))
         item%mask = reshape(cmask, item%naxes(1:2))

         call set_image_status(item, .true.)
      end if

      ! unlock the loading mutex
      rc = c_pthread_mutex_unlock(item%loading_mtx)

   end subroutine process_frame

   elemental subroutine lower_case(word)
      ! convert a word to lower case
      character(len=*), intent(in out) :: word
      integer                            :: i, ic, nlen
      nlen = len(word)
      do i = 1, nlen
         ic = ichar(word(i:i))
         if (ic >= 65 .and. ic < 90) word(i:i) = char(ic + 32)
      end do
   end subroutine lower_case

   subroutine frame_reference_type(item)
      type(dataset), pointer, intent(inout) :: item
      integer pos

      pos = index(item%ctype3, 'F')
      if (pos .ne. 0) item%has_frequency = .true.

      pos = index(item%ctype3, 'f')
      if (pos .ne. 0) item%has_frequency = .true.

      pos = index(item%ctype3, 'V')
      if (pos .ne. 0) item%has_velocity = .true.

      pos = index(item%ctype3, 'v')
      if (pos .ne. 0) item%has_velocity = .true.

   end subroutine frame_reference_type

   subroutine frame_reference_unit(item)
      type(dataset), pointer, intent(inout) :: item

      if (trim(item%cunit3) .eq. 'Hz') then
         item%has_frequency = .true.
         item%frame_multiplier = 1.0D0
         return
      end if

      if (trim(item%cunit3) .eq. 'kHz') then
         item%has_frequency = .true.
         item%frame_multiplier = 1.0D3
         return
      end if

      if (trim(item%cunit3) .eq. 'MHz') then
         item%has_frequency = .true.
         item%frame_multiplier = 1.0D6
         return
      end if

      if (trim(item%cunit3) .eq. 'GHz') then
         item%has_frequency = .true.
         item%frame_multiplier = 1.0D9
         return
      end if

      if (trim(item%cunit3) .eq. 'THz') then
         item%has_frequency = .true.
         item%frame_multiplier = 1.0D12
         return
      end if

      if (trim(item%cunit3) .eq. 'm/s') then
         item%has_velocity = .true.
         item%frame_multiplier = 1.0D0
         return
      end if

      if (trim(item%cunit3) .eq. 'km/s') then
         item%has_velocity = .true.
         item%frame_multiplier = 1.0D3
         return
      end if
   end subroutine frame_reference_unit

   subroutine get_cdelt3(item, cdelt3)
      type(dataset), pointer, intent(in) :: item
      real(kind=8), intent(out) :: cdelt3

      if (item%has_velocity) then
         ! the channel width [km/s]: always positive, otherwise descending velocity axes would flip the sign of the intensities
         cdelt3 = abs(item%cdelt3*item%frame_multiplier/1000.0)
      else
         cdelt3 = 1.0
      end if

   end subroutine get_cdelt3

   subroutine get_spectrum_range_C(ptr, frame_start, frame_end, ref_freq, first, last) BIND(C, name='get_spectrum_range_C')
      type(C_PTR), intent(in), value :: ptr
      real(kind=c_double), intent(in), value :: frame_start, frame_end, ref_freq
      integer(kind=c_int), intent(out) :: first, last
      type(dataset), pointer :: item

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      call get_spectrum_range(item, frame_start, frame_end, ref_freq, first, last)

   end subroutine get_spectrum_range_C

   ! converts a range on the spectral axis into (first, last) 1-based channels
   ! the viewer always sends axis values: [Hz], [m/s], or the header's own units if the axis type is unknown
   subroutine get_spectrum_range(item, frame_start, frame_end, ref_freq, first, last)
      type(dataset), pointer, intent(in) :: item
      real(kind=8), intent(in) :: frame_start, frame_end, ref_freq
      integer, intent(out) :: first, last

      first = 1
      last = 1

      if (item%naxes(3) .le. 1) return

      if (item%has_velocity .and. ref_freq .gt. 0.0) then
         ! frequencies on a velocity axis
         call get_channel_bounds(item, freq2vel(frame_start, ref_freq), freq2vel(frame_end, ref_freq), first, last)
         return
      end if

      if (item%has_frequency .and. (.not. item%has_velocity)) then
         ! no valid frequencies: use the whole range
         if (.not. (frame_start .gt. 0.0 .and. frame_end .gt. 0.0)) then
            last = item%naxes(3)
            return
         end if
      end if

      call get_channel_bounds(item, frame_start, frame_end, first, last)

   end subroutine get_spectrum_range

   real(kind=8) function relativistic_rest_frequency(f, deltaV)
      real(kind=8), intent(in) :: f, deltaV
      real(kind=8) :: beta, tmp

      ! the speed of light [m/s]
      real(kind=8), parameter :: c = 299792458.0

      beta = deltaV/c
      tmp = sqrt((1.0 + beta)/(1.0 - beta))

      relativistic_rest_frequency = f*tmp
      return

   end function relativistic_rest_frequency

   real(kind=8) function Einstein_velocity_addition(v1, v2)
      real(kind=8), intent(in) :: v1, v2
      ! the speed of light [m/s]
      real(kind=8), parameter :: c = 299792458.0

      Einstein_velocity_addition = (v1 + v2)/(1.0 + v1*v2/(c**2))
      return
   end function Einstein_velocity_addition

   real(kind=8) function Einstein_relative_velocity(f, f0, deltaV)
      real(kind=8), intent(in) :: f, f0, deltaV
      real(kind=8) :: fRatio, v

      ! the speed of light [m/s]
      real(kind=8), parameter :: c = 299792458.0

      fRatio = f/f0
      v = (1.0 - fRatio**2)/(1.0 + fRatio**2)*c

      Einstein_relative_velocity = Einstein_velocity_addition(v, deltaV)
      return
   end function Einstein_relative_velocity

   subroutine get_frame2freq_vel(item, frame, ref_freq, deltaV, rest, f, v)
      type(dataset), pointer, intent(in) :: item
      integer, intent(in) :: frame
      real(kind=8), intent(in) :: ref_freq, deltaV
      logical(kind=c_bool), intent(in) :: rest
      real(kind=8), intent(out) :: f, v

      ! the speed of light [m/s]
      real(kind=8), parameter :: c = 299792458.0

      logical :: has_frequency, has_velocity
      real(kind=8) :: val

      ! by default assume the worst case
      f = ieee_value(0.0, ieee_quiet_nan)
      v = ieee_value(0.0, ieee_quiet_nan)

      has_frequency = item%has_frequency
      has_velocity = item%has_velocity
      if (ref_freq .gt. 0.0) has_frequency = .true.

      if (has_velocity .and. has_frequency) then
         ! go from v to f then apply a deltaV correction to v
         v = item%crval3*item%frame_multiplier +&
         &item%cdelt3*item%frame_multiplier*(real(frame) - item%crpix3) ! [m/s]

         f = ref_freq*sqrt((1.0 - v/c)/(1.0 + v/c)) ! [Hz]
         if (rest) f = relativistic_rest_frequency(f, deltaV)

         ! find the corresponding velocity
         v = Einstein_relative_velocity(f, ref_freq, deltaV)

         ! unit conversion
         f = f/1.0e9 ! [GHz]
         v = v/1.0e3 ! [km/s]
         return
      end if

      ! handle the remaining cases
      val = item%crval3*item%frame_multiplier + item%cdelt3*item%frame_multiplier*(real(frame) - item%crpix3)

      if (has_frequency) then

         if (rest) then
            f = relativistic_rest_frequency(val, deltaV)
         else
            f = val
         end if

         ! find the corresponding velocity
         v = Einstein_relative_velocity(f, ref_freq, deltaV)

         ! unit conversion
         f = f/1.0e9 ! [GHz]
         v = v/1.0e3 ! [km/s]
         return
      end if

      if (has_velocity) then
         ! there is no frequency information, only velocity
         ! what about deltaV ???

         ! unit conversion
         v = val/1.0e3 ! [km/s]
         return
      end if

   end subroutine get_frame2freq_vel

   subroutine get_frequency_range(ptr, freq_start, freq_end) bind(c)
      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item
      real(kind=c_double) :: freq_start, freq_end

      ! the speed of light [m/s]
      real(kind=8), parameter :: c = 299792458.0
      real(kind=8) :: f1, f2, v1, v2

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      if (item%has_velocity) then

         v1 = item%crval3*item%frame_multiplier + item%cdelt3*item%frame_multiplier*(1.0 - item%crpix3)
         v2 = item%crval3*item%frame_multiplier + item%cdelt3*item%frame_multiplier*(item%naxes(3) - item%crpix3)

         f1 = item%restfrq*sqrt((1.0 - v1/c)/(1.0 + v1/c))
         f2 = item%restfrq*sqrt((1.0 - v2/c)/(1.0 + v2/c))

         freq_start = MIN(f1, f2)/1.0E9 ! [Hz -> GHz]
         freq_end = MAX(f1, f2)/1.0E9 ! [Hz -> GHz]

         return
      end if

      if (item%has_frequency) then

         f1 = item%crval3*item%frame_multiplier + item%cdelt3*item%frame_multiplier*(1.0 - item%crpix3)
         f2 = item%crval3*item%frame_multiplier + item%cdelt3*item%frame_multiplier*(item%naxes(3) - item%crpix3)

         freq_start = MIN(f1, f2)/1.0E9 ! [Hz -> GHz]
         freq_end = MAX(f1, f2)/1.0E9 ! [Hz -> GHz]

         return
      end if

   end subroutine get_frequency_range

   ! the relativistic velocity [m/s]
   pure real(kind=8) function freq2vel(freq, ref_freq)
      real(kind=8), intent(in) :: freq, ref_freq

      ! the speed of light [m/s]
      real(kind=8), parameter :: c = 299792458.0
      real(kind=8) :: fRatio

      fRatio = freq/ref_freq
      freq2vel = (1.0 - fRatio*fRatio)/(1.0 + fRatio*fRatio)*c

   end function freq2vel

   subroutine get_channel_bounds(item, value_start, value_end, first, last)
      type(dataset), pointer, intent(in) :: item
      real(kind=8), intent(in) :: value_start, value_end
      integer, intent(out) :: first, last

      real(kind=8) :: crval3, cdelt3, x1, x2, depth

      ! by default use the whole range
      first = 1
      last = item%naxes(3)

      crval3 = item%crval3*item%frame_multiplier
      cdelt3 = item%cdelt3*item%frame_multiplier

      ! the sign of cdelt3 takes care of descending axes
      if (abs(cdelt3) .gt. 0.0) then
         x1 = item%crpix3 + (value_start - crval3)/cdelt3
         x2 = item%crpix3 + (value_end - crval3)/cdelt3
      else
         return
      end if

      ! an undefined axis (i.e. no CRVAL3 or CRPIX3 in the header) or an invalid request
      if (ieee_is_nan(x1) .or. ieee_is_nan(x2)) return

      ! clamp each end before the integer conversion
      depth = real(item%naxes(3), kind=8)
      x1 = max(1.0d0, min(depth, x1))
      x2 = max(1.0d0, min(depth, x2))

      first = nint(min(x1, x2))
      last = nint(max(x1, x2))

   end subroutine get_channel_bounds

   subroutine make_image_statistics(item, width, height, pixels, mask, outhist, tone, plane, moments)
      use, intrinsic :: iso_c_binding
      implicit none

      type(dataset), pointer, intent(in) :: item
      integer, intent(in) :: width, height
      real(kind=c_float), dimension(width, height), intent(in) :: pixels
      logical(kind=c_bool), dimension(width, height), intent(in) :: mask
      integer, intent(out) :: outhist(:)
      type(image_tone_mapping), intent(inout) :: tone ! this needs to be *INOUT* (tone%flux!!!)
      integer, value :: plane
      logical, value, optional :: moments

      real, dimension(:), allocatable :: data
      integer, allocatable :: hist(:)
      character(len=:), allocatable :: flux
      real pmin, pmax, pmedian
      real mad, madP, madN
      integer countP, countN
      real pixel
      integer i, j, n
      real u, v
      real black, white, sensitivity, ratio_sensitivity

      if (.not. present(moments)) moments = .false.

      tone%pmin = 0.0
      tone%pmax = 0.0
      tone%pmedian = 0.0
      tone%black = 0.0
      tone%white = 0.0
      tone%sensitivity = 0.0
      tone%ratio_sensitivity = 0.0

      if (item%naxis .eq. 2 .or. item%naxes(3) .eq. 1) then
         pmin = item%dmin(plane)
         pmax = item%dmax(plane)
      else
         pmin = 1.0E30
         pmax = -1.0E30

         do j = 1, height
            do i = 1, width
               if (mask(i, j)) then
                  pixel = pixels(i, j)

                  pmin = min(pmin, pixel)
                  pmax = max(pmax, pixel)
               end if
            end do
         end do
      end if

      ! pick non-NaN valid pixels only according to mask
      data = pack(pixels, mask)

      n = size(data)

      if (n .eq. 0) return

      if(moments) then
         ! pmin, pmax override: estimate the 0.1% and 99.9% quantiles, getting rid of outliers, and then make a histogram
         pmin = hist_quantile(data, pmin, pmax, 0.001, 5)
         pmax = hist_quantile(data, pmin, pmax, 0.999, 5)
      end if

      ! make a histogram with a range given by [pmin, pmax]
      call make_histogram(hist, data, pmin, pmax)

      pmedian = hist_quantile(data, pmin, pmax, 0.5, 5) ! a multi-pass median estimation
      print *, 'plane:', plane, 'pmin =', pmin, 'pmax =', pmax, 'hist. median =', pmedian

      ! pmedian = median(data)
      ! print *, '50th quantile (median) = ', pmedian

      ! now the deviations from the median
      mad = 0.0; madP = 0.0; madN = 0.0
      countP = 0; countN = 0

      do i = 1, n
         pixel = data(i)
         mad = mad + abs(pixel - pmedian)

         if (pixel > pmedian) then
            madP = madP + (pixel - pmedian)
            countP = countP + 1
         end if

         if (pixel < pmedian) then
            madN = madN + (pmedian - pixel)
            countN = countN + 1
         end if
      end do

      mad = mad/real(n)
      if (countP > 0) madP = madP/real(countP)
      if (countN > 0) madN = madN/real(countN)

      print *, 'plane:', plane, 'image pixels range pmin = ', pmin, ', pmax = ', pmax, ', median = ', pmedian
      print *, 'plane:', plane, 'mad = ', mad, ', madP = ', madP, ', madN = ', madN

      ! ALMAWebQL v2 - style
      if(moments) then
         black = hist_quantile(data, pmin, pmax, 0.01, 5) ! 0.01 or 0.05
         white = hist_quantile(data, pmin, pmax, 0.99, 5) ! 0.99 or 0.95
         sensitivity = 10.0/(white - black)
      else
         u = 7.5
         black = max(pmin, pmedian - u*madN)
         white = min(pmax, pmedian + u*madP)
         sensitivity = 1.0/(white - black)
      end if

      ratio_sensitivity = sensitivity

      if (item%is_optical .and. .not. item%is_spectrum) then
         ! SubaruWebQL-style
         u = 0.5
         v = 15.0
         black = max(pmin, pmedian - u*madN)
         white = min(pmax, pmedian + u*madP)
         sensitivity = 1.0/(v*mad)
         ratio_sensitivity = auto_brightness(data, black, sensitivity)
      end if

      !if (.not. allocated(tone%flux)) then
      if (tone%flux(1) .eq. c_null_char) then
         ! histogram classifier
         block
            use classifier

            integer(kind=8), dimension(NBINS) :: cdf
            real(c_float), dimension(NBINS), target :: Slot
            integer(c_int) tone_mapping

            integer(kind=8) total

            ! the first histogram item
            total = hist(1)
            cdf(1) = hist(1)

            ! the remaining items
            do i = 2, NBINS
               cdf(i) = cdf(i - 1) + hist(i)
               total = total + hist(i)
            end do

            Slot = real(cdf)/real(total)

            tone_mapping = histogram_classifier(c_loc(Slot))

            select case (tone_mapping)
             case (0)
               flux = 'legacy'
             case (1)
               flux = 'linear'
             case (2)
               flux = 'logistic'
             case (3)
               flux = 'ratio'
             case (4)
               flux = 'square'
             case default
               flux = 'legacy'
            end select

            if (allocated(flux)) then
               do i = 1, min(len_trim(flux), size(tone%flux) - 1)
                  tone%flux(i) = flux(i:i)
               end do
            end if
         end block
      end if

      print *, 'plane:', plane, 'flux: ', tone%flux, ', black = ', black, ', white = ', white,&
      & ', sensitivity = ', sensitivity, ', ratio sensitivity = ', ratio_sensitivity

      tone%pmin = pmin
      tone%pmax = pmax
      tone%pmedian = pmedian
      tone%black = black
      tone%white = white
      tone%sensitivity = sensitivity
      tone%ratio_sensitivity = ratio_sensitivity

      outhist = hist

   end subroutine make_image_statistics

   function auto_brightness(data, black, sensitivity) result(ratio_sensitivity)
      real, dimension(:), intent(in) :: data
      real, intent(in) :: black, sensitivity

      real, parameter :: target_brightness = 0.05
      integer, parameter :: max_iter = 20

      real :: a, b, ratio_sensitivity
      real :: a_brightness, b_brightness, brightness
      integer :: iter

      a = 0.001*sensitivity
      b = 100.0*sensitivity

      ! perform the first step manually (verify that br(a) <= target_brightness <= br(b) )
      a_brightness = calculate_brightness(data, black, a)
      b_brightness = calculate_brightness(data, black, b)

      print *, "A_BR.:", a_brightness, ", B_BR.:", b_brightness, ", TARGET:", target_brightness

      if (target_brightness .lt. a_brightness .or. target_brightness .gt. b_brightness) then
         ratio_sensitivity = sensitivity
         return
      end if

      ! a bi-section algorithm
      iter = 0
      do while (iter .lt. max_iter)
         ratio_sensitivity = 0.5*(a + b)
         brightness = calculate_brightness(data, black, ratio_sensitivity)

         print *, "iteration:", iter, ", sensitivity:", ratio_sensitivity, ", brightness:", brightness&
         &, ", divergence:", abs(target_brightness - brightness)

         if (brightness .gt. target_brightness) b = ratio_sensitivity
         if (brightness .lt. target_brightness) a = ratio_sensitivity

         if (abs(target_brightness - brightness) .lt. 0.1*target_brightness) exit

         iter = iter + 1
      end do

      ! an approximate solution
      ratio_sensitivity = 0.5*(a + b)

      print *, "bi-section sensitivity = ", ratio_sensitivity

   end function auto_brightness

   function get_brightness(data, black, sensitivity) result(brightness)
      real, dimension(:), intent(in) :: data
      real, intent(in) :: black, sensitivity

      real :: brightness, pixel
      integer :: i, n

      brightness = 0.0
      n = size(data)

      do i = 1, n
         pixel = 5.0*(data(i) - black)*sensitivity
         if (pixel .gt. 0.0) brightness = brightness + pixel/(1.0 + pixel)
      end do

      brightness = brightness/n

   end function get_brightness

   function calculate_brightness(data, black, sensitivity) result(brightness)
      use omp_lib

      real(c_float), dimension(:), intent(in), target :: data
      real(c_float), intent(in) :: black, sensitivity

      integer, parameter :: max_work_size = 1024*1024

      real(c_float) :: brightness
      integer ::  num_threads, max_threads, tid, work_size
      integer(kind=c_int) :: start, total_size

      ! default values
      brightness = 0.0
      total_size = size(data)

      ! OK, do it all in one go since large images are getting downsized anyway
      brightness = brightness_ratio(c_loc(data), black, sensitivity, 0, total_size)/total_size
      return

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()
      work_size = min(total_size/max_threads, max_work_size)
      num_threads = total_size/work_size

      !$omp PARALLEL DEFAULT(SHARED) SHARED(data, num_threads)&
      !$omp& PRIVATE(tid, work_size, start)&
      !$omp& REDUCTION(+:brightness)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do tid = 1, num_threads
         work_size = total_size/num_threads
         start = (tid - 1)*work_size ! C-style array 0-start

         ! handle the last thread
         if (tid .eq. num_threads) work_size = total_size - start

         brightness = brightness_ratio(c_loc(data), black, sensitivity, start, work_size)
      end do
      !$omp END DO
      !$omp END PARALLEL

      brightness = brightness/total_size

   end function calculate_brightness

   subroutine make_histogram(hist, data, pmin, pmax)
      integer, allocatable, intent(out) :: hist(:)
      real, dimension(:), intent(in) :: data
      real, intent(in) :: pmin, pmax
      integer i, index, n
      real value

      if (.not. allocated(hist)) allocate (hist(NBINS))

      ! reset the histogram
      hist = 0

      n = size(data)

      do i = 1, n
         ! bin the value to [0,1]
         value = (data(i) - pmin)/(pmax - pmin)

         ! get a histogram bin index
         index = 1 + int(value*NBINS)

         ! clamp the index to within [1,NBINS]
         ! (rounding errors might cause an out-of-bounds index value)
         index = max(min(index, NBINS), 1)
         hist(index) = hist(index) + 1
      end do

   end subroutine make_histogram

   ! a recursive multi-pass histogram-based quantile estimation
   recursive function rec_hist_quantile(X, DMIN, DMAX, Q, HIST, NPASS) result(quant)
      implicit none

      real, dimension(:), intent(in), target :: X
      real, intent(in) :: DMIN, DMAX, Q
      integer, allocatable, intent(inout) :: HIST(:)
      integer :: NPASS

      integer :: i, N

      ! statistics
      integer :: cumulative, previous_cumulative, target
      real :: quant, bin_start, bin_end, bin_width

      N = size(X)
      target = nint(Q*real(N))

      call make_histogram(HIST, X, DMIN, DMAX)

      ! find the bin with the median
      previous_cumulative = 0
      cumulative = 0

      do i = 1, N
         if (cumulative .ge. target) exit ! we've got the bin with the median

         previous_cumulative = cumulative
         cumulative = cumulative + HIST(i)
      end do

      i = i - 1

      bin_start = DMIN + real(i - 1)*(DMAX - DMIN)/NBINS
      bin_end = DMIN + i*(DMAX - DMIN)/NBINS
      bin_width = (DMAX - DMIN)/NBINS

      if (NPASS .eq. 1) then
         !if (HIST(i) .eq. 0) then
         !med = bin_start + 0.5*bin_width
         !return
         !end if

         quant = bin_start + bin_width*(real(target) - real(previous_cumulative))/real(HIST(i))
      else
         quant = rec_hist_quantile(X, bin_start, bin_end, Q, HIST, NPASS - 1)
      end if

   end function rec_hist_quantile

   ! histogram-based quantile estimation
   function hist_quantile(X, DMIN, DMAX, Q, PASSES) result(quant)
      use quantile_mod
      implicit none

      real, dimension(:), intent(in), target :: X
      real, intent(in) :: DMIN, DMAX, Q
      integer, intent(in), optional :: PASSES
      integer :: N

      integer, allocatable :: hist(:)
      integer :: PCOUNT
      real :: quant

      ! timing
      integer(8) :: start_t, finish_t, crate, cmax
      real :: elapsed

      N = size(X)

      if (N .lt. 1) then
         quant = ieee_value(0.0, ieee_quiet_nan)
         return
      end if

      if (N .eq. 1) then
         quant = X(1)
         return
      end if

      if (present(PASSES)) then
         PCOUNT = PASSES
      else
         PCOUNT = 1
      end if

      ! start the timer
      call system_clock(count=start_t, count_rate=crate, count_max=cmax)

      quant = rec_hist_quantile(X, DMIN, DMAX, Q, hist, PCOUNT)

      ! check if the quant value is finite, otherwise fall back to simple quantile
      if (.not. ieee_is_finite(quant)) then
         quant = quantile(nint(Q*N), X) ! was median(X) for Q=0.5
      end if

      ! end the timer
      call system_clock(finish_t)
      elapsed = real(finish_t - start_t)/real(crate)

      ! print *, 'histogram elapsed time:', 1000*elapsed, ' [ms]', '; quantile:', quant

   end function hist_quantile

   ! --------------------------------------------------------------------
   ! REAL FUNCTION  median() :
   !    This function receives an array X of N entries, sorts it
   !    and computes the median.
   !    The returned value is of REAL type.
   ! --------------------------------------------------------------------

   real function median(X)
      use quantile_mod
      implicit none

      real, dimension(:), intent(in), target :: X
      integer :: N

      ! timing
      integer(8) :: start_t, finish_t, crate, cmax
      real :: elapsed

      N = size(X)

      if (N .lt. 1) then
         median = ieee_value(0.0, ieee_quiet_nan)
         return
      end if

      if (N .eq. 1) then
         median = X(1)
         return
      end if

      ! start the timer
      call system_clock(count=start_t, count_rate=crate, count_max=cmax)

      median = quantile(N/2, X)

      ! end the timer
      call system_clock(finish_t)
      elapsed = real(finish_t - start_t)/real(crate)

      ! print *, 'quantile elapsed time:', 1000*elapsed, ' [ms]', '; median:', median

   end function median

   subroutine inherent_image_dimensions_C(ptr, width, height) BIND(C, name='inherent_image_dimensions_C')
      type(C_PTR), intent(in), value :: ptr
      integer(c_int), intent(out) :: width, height
      type(dataset), pointer :: item

      width = 0
      height = 0

      if (get_image_status(ptr) .eq. 0) return

      call c_f_pointer(ptr, item)

      call inherent_image_dimensions(item, width, height)

      return
   end subroutine inherent_image_dimensions_C

   subroutine inherent_image_dimensions(item, width, height)
      type(dataset), pointer, intent(in) :: item
      integer, intent(out) :: width, height

      integer :: x1, x2, y1, y2 ! unused

      if (.not. allocated(item%mask)) then
         width = 0
         height = 0
         return
      end if

      call inherent_image_dimensions_from_mask(item%mask, width, height, x1, x2, y1, y2)

   end subroutine inherent_image_dimensions

   subroutine inherent_image_dimensions_from_mask(mask, width, height, x1, x2, y1, y2)
      use, intrinsic :: iso_c_binding
      implicit none

      logical(kind=c_bool), dimension(:, :), intent(in) :: mask
      integer, intent(out) :: width, height
      integer, intent(out) :: x1, x2, y1, y2

      integer :: k
      integer, dimension(2) :: dims

      ! get the dimensions from the mask
      dims = shape(mask)
      width = dims(1)
      height = dims(2)

      x1 = 1; x2 = width
      y1 = 1; y2 = height

      ! go through the 2D image mask item%mask
      ! truncating the NaN values along the X & Y axes

      ! x1
      do k = 1, width
         x1 = k

         if (any(mask(k, :))) exit
      end do

      ! x2
      do k = width, 1, -1
         x2 = k

         if (any(mask(k, :))) exit
      end do

      ! y1
      do k = 1, height
         y1 = k

         if (any(mask(:, k))) exit
      end do

      ! y2
      do k = height, 1, -1
         y2 = k

         if (any(mask(:, k))) exit
      end do

      print *, 'original dimensions:', width, height

      ! do not return negative dimensions if the entire mask is .false.
      width = max(x2 - x1 + 1, 0)
      height = max(y2 - y1 + 1, 0)

      print *, 'inherent dimensions:', width, height

   end subroutine inherent_image_dimensions_from_mask

   subroutine calculate_global_statistics_C(ptr, dmedian, sumP, countP, sumN, countN, first, last)&
   & BIND(C, name='calculate_global_statistics_C')
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: ptr
      real(c_float), intent(in) :: dmedian(4)
      real(c_float), intent(out) :: sumP(4), sumN(4)
      integer(c_int64_t), intent(out) :: countP(4), countN(4)
      integer(c_int), intent(in), value :: first, last

      type(dataset), pointer :: item

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      call calculate_global_statistics(item, dmedian, sumP, countP, sumN, countN, first, last)

   end subroutine calculate_global_statistics_C

   subroutine calculate_global_statistics(item, dmedian, sumP, countP, sumN, countN, first, last)
      use omp_lib
      use, intrinsic :: iso_c_binding
      implicit none

      type(dataset), pointer, intent(in) :: item
      real(c_float), intent(in) :: dmedian(4)
      real(c_float), intent(out) :: sumP(4), sumN(4)
      integer(c_int64_t), intent(out) :: countP(4), countN(4)
      integer, intent(in) :: first, last ! FITS data cube frame range

      integer :: k, max_planes

      integer :: max_threads, frame
      integer(c_int) :: width, height
      real(c_float) :: thread_sumP(4), thread_sumN(4)
      integer(c_int64_t) :: thread_countP(4), thread_countN(4)

      ! take max_planes from the item pixels
      max_planes = size(item%compressed, 2)

      sumP = 0.0
      countP = 0
      sumN = 0.0
      countN = 0

      if (.not. allocated(item%compressed)) return

      ! range validation
      if (first .lt. 1) return
      if (last .gt. item%naxes(3)) return

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      thread_sumP = 0.0
      thread_countP = 0
      thread_sumN = 0.0
      thread_countN = 0

      width = item%naxes(1)
      height = item%naxes(2)

      ! iterate through all the available planes
      !$omp PARALLEL DEFAULT(SHARED) SHARED(item)&
      !$omp& PRIVATE(frame, k)&
      !$omp& REDUCTION(+:thread_sumP,thread_countP)&
      !$omp& REDUCTION(+:thread_sumN,thread_countN)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last
         do k = 1, max_planes
            ! skip frames for which there is no data on this node
            if (.not. associated(item%compressed(frame, k)%ptr)) cycle

            ! call Intel SPMD C
            call make_global_statistics(c_loc(item%compressed(frame, k)%ptr), width, height,&
            &dmedian(k), thread_sumP(k), thread_countP(k), thread_sumN(k), thread_countN(k))
         end do
      end do
      !$omp END DO
      !$omp END PARALLEL

      sumP = thread_sumP
      countP = thread_countP
      sumN = thread_sumN
      countN = thread_countN

   end subroutine calculate_global_statistics

   function get_screen_scale(x) result(scale)
      integer, intent(in) :: x
      real scale

      scale = floor(0.9*real(x))

   end function get_screen_scale

   function get_image_scale_square(width, height, img_width, img_height) result(scale)
      integer, intent(in) :: width, height
      integer, intent(in) :: img_width, img_height
      real scale, screen_dimension, image_dimension

      screen_dimension = get_screen_scale(min(width, height))
      image_dimension = max(img_width, img_height)
      scale = screen_dimension/image_dimension
   end function get_image_scale_square

   function get_image_scale(width, height, img_width, img_height) result(scale)
      integer, intent(in) :: width, height
      integer, intent(in) :: img_width, img_height
      real scale

      if (img_width .eq. img_height) then
         scale = get_image_scale_square(width, height, img_width, img_height)
         return
      end if

      if (img_height .lt. img_width) then
         block
            real screen_dimension, image_dimension
            real new_image_width

            screen_dimension = 0.9*real(height)
            image_dimension = img_height
            scale = screen_dimension/image_dimension
            new_image_width = scale*img_width

            if (new_image_width .gt. 0.8*real(width)) then
               screen_dimension = 0.8*real(width)
               image_dimension = img_width
               scale = screen_dimension/image_dimension
            end if

         end block

         return
      end if

      if (img_width .lt. img_height) then
         block
            real screen_dimension, image_dimension
            real new_image_height

            screen_dimension = 0.8*real(width)
            image_dimension = img_width
            scale = screen_dimension/image_dimension
            new_image_height = scale*img_height

            if (new_image_height > 0.9*real(height)) then
               screen_dimension = 0.9*real(height)
               image_dimension = img_height
               scale = screen_dimension/image_dimension
            end if

         end block

         return
      end if

      ! default scale
      scale = 1.0
      return
   end function get_image_scale

   function get_pv_screen_scale(x) result(scale)
      integer, intent(in) :: x
      real scale

      scale = floor(0.95*real(x))

   end function get_pv_screen_scale

   function get_pv_image_scale_square(width, height, img_width, img_height) result(scale)
      integer, intent(in) :: width, height
      integer, intent(in) :: img_width, img_height
      real scale, screen_dimension, image_dimension

      screen_dimension = get_pv_screen_scale(min(width, height))
      image_dimension = max(img_width, img_height)
      scale = screen_dimension/image_dimension
   end function get_pv_image_scale_square

   function get_pv_image_scale(width, height, img_width, img_height) result(scale)
      integer, intent(in) :: width, height
      integer, intent(in) :: img_width, img_height
      real scale

      if (img_width .eq. img_height) then
         scale = get_pv_image_scale_square(width, height, img_width, img_height)
         return
      end if

      if (img_height .lt. img_width) then
         block
            real screen_dimension, image_dimension
            real new_image_width

            screen_dimension = 0.95*real(height)
            image_dimension = img_height
            scale = screen_dimension/image_dimension
            new_image_width = scale*img_width

            if (new_image_width .gt. 0.95*real(width)) then
               screen_dimension = 0.95*real(width)
               image_dimension = img_width
               scale = screen_dimension/image_dimension
            end if

         end block

         return
      end if

      if (img_width .lt. img_height) then
         block
            real screen_dimension, image_dimension
            real new_image_height

            screen_dimension = 0.95*real(width)
            image_dimension = img_width
            scale = screen_dimension/image_dimension
            new_image_height = scale*img_height

            if (new_image_height > 0.95*real(height)) then
               screen_dimension = 0.95*real(height)
               image_dimension = img_height
               scale = screen_dimension/image_dimension
            end if

         end block

         return
      end if

      ! default scale
      scale = 1.0
      return
   end function get_pv_image_scale

   type(C_PTR) function get_json(item, hist, no_planes)
      implicit none

      type(dataset), pointer, intent(in) :: item
      integer, target, intent(in) :: hist(NBINS, 4)
      integer, intent(in) :: no_planes

      type(C_PTR) :: json
      integer(kind=8) :: headersize, filesize
      integer :: i

      ! make headersize a multiple of 2880
      headersize = 2880*((size(item%hdr, kind=8) - 1)/2880 + 1)

      filesize = 1
      ! iterate over naxes
      do i = 1, item%naxis
         filesize = filesize*item%naxes(i)
      end do

      ! calculate the FITS file size
      filesize = nint(real(headersize) + real(filesize)*real(abs(item%bitpix)/8), kind=8)

      ! make filesize a multiple of 2880
      filesize = 2880*((filesize - 1)/2880 + 1)

      json = begin_json()

      ! misc. values
      call add_json_integer(json, 'width'//c_null_char, item%naxes(1))
      call add_json_integer(json, 'height'//c_null_char, item%naxes(2))
      call add_json_integer(json, 'depth'//c_null_char, item%naxes(3))
      call add_json_integer(json, 'polarisation'//c_null_char, item%naxes(4))
      call add_json_long(json, 'filesize'//c_null_char, filesize)
      call add_json_integer(json, 'BITPIX'//c_null_char, item%bitpix)
      call add_json_double(json, 'IGNRVAL'//c_null_char, item%ignrval)
      call add_json_logical(json, 'is_stokes'//c_null_char, logical(item%is_stokes, kind=c_bool))
      call add_json_logical(json, 'is_optical'//c_null_char, logical(item%is_optical, kind=c_bool))
      call add_json_logical(json, 'is_spectrum'//c_null_char, logical(item%is_spectrum, kind=c_bool))

      call add_json_double(json, 'CD1_1'//c_null_char, item%cd1_1)
      call add_json_double(json, 'CD1_2'//c_null_char, item%cd1_2)
      call add_json_double(json, 'CD2_1'//c_null_char, item%cd2_1)
      call add_json_double(json, 'CD2_2'//c_null_char, item%cd2_2)

      call add_json_double(json, 'CRVAL1'//c_null_char, item%crval1)
      call add_json_double(json, 'CDELT1'//c_null_char, item%cdelt1)
      call add_json_double(json, 'CRPIX1'//c_null_char, item%crpix1)
      call add_json_string(json, 'CUNIT1'//c_null_char, trim(item%cunit1)//c_null_char)
      call add_json_string(json, 'CTYPE1'//c_null_char, trim(item%ctype1)//c_null_char)

      call add_json_double(json, 'CRVAL2'//c_null_char, item%crval2)
      call add_json_double(json, 'CDELT2'//c_null_char, item%cdelt2)
      call add_json_double(json, 'CRPIX2'//c_null_char, item%crpix2)
      call add_json_string(json, 'CUNIT2'//c_null_char, trim(item%cunit2)//c_null_char)
      call add_json_string(json, 'CTYPE2'//c_null_char, trim(item%ctype2)//c_null_char)

      call add_json_double(json, 'CRVAL3'//c_null_char, item%crval3)
      call add_json_double(json, 'CDELT3'//c_null_char, item%cdelt3)
      call add_json_double(json, 'CRPIX3'//c_null_char, item%crpix3)
      call add_json_string(json, 'CUNIT3'//c_null_char, trim(item%cunit3)//c_null_char)
      call add_json_string(json, 'CTYPE3'//c_null_char, trim(item%ctype3)//c_null_char)

      call add_json_integer(json, 'BINFCT1'//c_null_char, item%bin_fct1)
      call add_json_integer(json, 'BINFCT2'//c_null_char, item%bin_fct2)

      call add_json_double(json, 'BMAJ'//c_null_char, item%bmaj)
      call add_json_double(json, 'BMIN'//c_null_char, item%bmin)
      call add_json_double(json, 'BPA'//c_null_char, item%bpa)

      call add_json_string(json, 'BUNIT'//c_null_char, trim(item%bunit)//c_null_char)
      call add_json_string(json, 'BTYPE'//c_null_char, trim(item%btype)//c_null_char)
      call add_json_string(json, 'SPECSYS'//c_null_char, trim(item%specsys)//c_null_char)

      call add_json_double(json, 'RESTFRQ'//c_null_char, item%restfrq)
      call add_json_double(json, 'OBSRA'//c_null_char, item%obsra)
      call add_json_double(json, 'OBSDEC'//c_null_char, item%obsdec)
      call add_json_string(json, 'RA'//c_null_char, trim(item%ra)//c_null_char)
      call add_json_string(json, 'DEC'//c_null_char, trim(item%dec)//c_null_char)
      call add_json_string(json, 'RADESYS'//c_null_char, trim(item%radesys)//c_null_char)

      call add_json_string(json, 'OBJECT'//c_null_char, trim(item%object)//c_null_char)
      call add_json_string(json, 'DATEOBS'//c_null_char, trim(item%date_obs)//c_null_char)
      call add_json_string(json, 'TIMESYS'//c_null_char, trim(item%timesys)//c_null_char)
      call add_json_string(json, 'LINE'//c_null_char, trim(item%line)//c_null_char)
      call add_json_string(json, 'FILTER'//c_null_char, trim(item%filter)//c_null_char)

      ! specify the histogram dimensions
      call add_json_integer(json, 'histogram_width'//c_null_char, size(hist, 1))
      call add_json_integer(json, 'histogram_height'//c_null_char, no_planes)
      call add_json_integer_array(json, 'histogram_array'//c_null_char, c_loc(hist), size(hist, 1)*no_planes)

      call end_json(json)

      get_json = json
   end function get_json

   subroutine get_inner_dimensions(ptr, width, height, fits_width, fits_height, inner_width, inner_height, scale) bind(c)
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: ptr
      integer(c_int), intent(in), value :: width, height
      integer(c_int), intent(out) :: fits_width, fits_height, inner_width, inner_height
      real(c_float), intent(out) :: scale

      type(dataset), pointer :: item

      type(inner_dims_req_t), target :: inner_dims
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      fits_width = item%naxes(1)
      fits_height = item%naxes(2)

      ! fill-in the inner_dims
      inner_dims%datasetid = c_loc(item%datasetid)
      inner_dims%len = size(item%datasetid)
      inner_dims%width = 0
      inner_dims%height = 0

      ! launch a pthread
      pid = my_pthread_create(start_routine=c_funloc(fetch_inner_dimensions), arg=c_loc(inner_dims), rc=rc)

      ! get the inner image bounding box (excluding NaNs)
      call inherent_image_dimensions(item, inner_width, inner_height)

      ! join a thread
      rc = my_pthread_join(pid)

      ! synchronise with the cluster
      inner_width = max(inner_width, inner_dims%width)
      inner_height = max(inner_height, inner_dims%height)

      ! get the downscaled image dimensions
      scale = get_image_scale(width, height, inner_width, inner_height)

   end subroutine get_inner_dimensions

   subroutine image_spectrum_request(ptr, width, height, precision, fetch_data, fd) bind(C)
      use :: unix_pthread
      use omp_lib
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item
      integer(kind=c_int), intent(in), value :: width, height, precision, fetch_data, fd

      real(kind=c_float), dimension(:, :, :), allocatable, target :: pixels
      logical(kind=c_bool), dimension(:, :), allocatable, target :: mask
      real(kind=c_float), dimension(:, :), allocatable, target :: intensity, angle ! optional polarisation

      ! image histogram
      integer :: hist(NBINS, 4) ! up to 4 planes

      ! image tone mapping
      type(image_tone_mapping), target :: tone(4) ! up to 4 planes

      type(C_PTR) :: json

      type(inner_dims_req_t), target :: inner_dims
      type(image_req_t), target :: image_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc, pixels_rc(4) ! up to 4 planes

      integer :: inner_width, inner_height
      integer :: img_width, img_height
      integer :: max_planes, i, j
      real :: scale
      integer :: xmin, xmax, ymin, ymax

      type(resize_task_t), target :: pixels_task(4) ! up to 4 planes
      type(c_ptr) :: pixels_pid(4) ! up to 4 planes

      ! timing
      real(8) :: t1, t2 ! OpenMP TIME

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      print *, '"', item%datasetId, '", width', width, ', height', height, ', precision', precision,&
      & ', fetch_data', fetch_data, ', pipe write end', fd

      if (.not. allocated(item%pixels)) return
      if (.not. allocated(item%mask)) return

      ! obtain max_planes from the third dimension of item%pixels
      max_planes = size(item%pixels, 3)
      print *, 'image_spectrum_request: max_planes = ', max_planes

      do i = 1, max_planes
         tone(i)%flux = c_null_char ! a C-style null-terminated string

         if (allocated(item%flux)) then
            ! allocate (tone(i)%flux, source=item%flux)
            do j = 1, min(len_trim(item%flux), size(tone(i)%flux) - 1)
               tone(i)%flux(j) = item%flux(j:j)
            end do
         end if
      end do

      ! init pid to null
      pid = c_null_ptr

      ! only for data cubes
      if (item%naxis .gt. 2 .and. item%naxes(3) .gt. 1) then
         ! fill-in the inner_dims
         inner_dims%datasetid = c_loc(item%datasetid)
         inner_dims%len = size(item%datasetid)
         inner_dims%width = 0
         inner_dims%height = 0

         ! launch a pthread
         pid = my_pthread_create(start_routine=c_funloc(fetch_inner_dimensions), arg=c_loc(inner_dims), rc=rc)
      end if

      ! get the inner image bounding box (excluding NaNs)
      call inherent_image_dimensions(item, inner_width, inner_height)

      ! only for data cubes
      if (item%naxis .gt. 2 .and. item%naxes(3) .gt. 1) then
         ! join a thread
         rc = my_pthread_join(pid)

         ! synchronise with the cluster
         inner_width = max(inner_width, inner_dims%width)
         inner_height = max(inner_height, inner_dims%height)
      end if

      ! get the downscaled image dimensions
      scale = get_image_scale(width, height, inner_width, inner_height)

      ! do not downsize HDS spectra, set scale to 1.0
      if (item%is_spectrum) then
         if (item%naxes(2) .gt. 1 .and. trim(item%ctype1) .eq. 'PIXEL') then
            ! downsizing; use scale 'as-is'
         else
            ! disable downsizing
            scale = 1.0
         end if
      end if

      if (scale .lt. 1.0) then
         img_width = floor(scale*item%naxes(1))
         img_height = floor(scale*item%naxes(2))

         allocate (pixels(img_width, img_height, max_planes))
         allocate (mask(img_width, img_height))

         ! downscale item%pixels and item%mask into pixels, mask

         t1 = omp_get_wtime()

         do i = 1, max_planes
            pixels_task(i)%pSrc = c_loc(item%pixels(:, :, i))
            pixels_task(i)%srcWidth = item%naxes(1)
            pixels_task(i)%srcHeight = item%naxes(2)

            pixels_task(i)%pDest = c_loc(pixels(:, :, i))
            pixels_task(i)%dstWidth = img_width
            pixels_task(i)%dstHeight = img_height

            if (scale .gt. 0.2) then
               pixels_task(i)%numLobes = 3
            else
               pixels_task(i)%numLobes = 0
            end if

            ! launch a pthread to resize pixels
            pixels_pid(i) = my_pthread_create(start_routine=c_funloc(launch_resize_task), arg=c_loc(pixels_task(i)),&
            & rc=pixels_rc(i))
         end do

         ! Boolean mask: the naive Nearest-Neighbour method
         call resizeNearest(c_loc(item%mask), item%naxes(1), item%naxes(2), c_loc(mask), img_width, img_height)
         ! call resizeMask(item%mask, item%naxes(1), item%naxes(2), mask, img_width, img_height)

         ! join pixels thread(s)
         do i = 1, max_planes
            rc = my_pthread_join(pixels_pid(i))
         end do

         t2 = omp_get_wtime()

         print *, 'resize pixels/mask elapsed time:', 1000*(t2 - t1), '[ms]'

      else
         img_width = item%naxes(1)
         img_height = item%naxes(2)

         ! make a copy of item%pixels / item%mask
         allocate (pixels(img_width, img_height, max_planes), source=item%pixels(:, :, :))
         allocate (mask(img_width, img_height), source=item%mask)
      end if

      print *, 'scale = ', scale, 'image dimensions:', img_width, 'x', img_height

      ! only for data cubes
      if (item%naxis .gt. 2 .and. item%naxes(3) .gt. 1) then
         ! fetch/gather pixels/mask from other cluster nodes (3D cubes only, depth > 1)
         image_req%datasetid = c_loc(item%datasetid)
         image_req%len = size(item%datasetid)
         image_req%pixels = c_loc(pixels)
         image_req%mask = c_loc(mask)
         image_req%width = img_width
         image_req%height = img_height
         image_req%no_planes = max_planes

         ! launch a pthread
         pid = my_pthread_create(start_routine=c_funloc(fetch_image), arg=c_loc(image_req), rc=rc)

         ! join a thread (wait for the results)
         rc = my_pthread_join(pid)
      end if

      if (allocated(item%flux)) then
         print *, "image_spectrum_request::flux=", item%flux
      else
         print *, "image_spectrum_request::flux is not allocated"
      end if

      ! make image histograms, decide on the tone mapping type (flux) etc.
      ! use OpenMP to parallelise the loop
      !$omp parallel do default(shared) private(i)
      do i = 1, max_planes
         call make_image_statistics(item, img_width, img_height, pixels(:, :, i), mask, hist(:, i), tone(i), i)
      end do
      !$omp end parallel do

      call write_image_spectrum(fd, max_planes, c_loc(tone), img_width, img_height, precision, c_loc(pixels), c_loc(mask))

      ! optional polarisation
      if (item%is_stokes .and. max_planes .ge. 3) then
         ! get the min/max spatial range
         call inherent_image_dimensions_from_mask(mask, inner_width, inner_height, xmin, xmax, ymin, ymax)

         ! obtain the polarisation intensity and angle
         call DownsizePolarizationSIMD(item%hdr, item%naxes(1), item%naxes(2), pixels, mask, img_width, img_height, xmin,&
         &ymin, xmax, ymax, 50, intensity, angle)

         ! send the polarisation data
         call write_polarisation(fd, size(intensity, 1), size(intensity, 2), 50, c_loc(intensity), c_loc(angle), precision)
      else
         ! send dummy polarisation information
         call write_polarisation(fd, 0, 0, 0, c_null_ptr, c_null_ptr, 0)
      end if

      deallocate (pixels)
      deallocate (mask)

      if (fetch_data .eq. 1) then

         ! JSON string
         json = get_json(item, hist, max_planes)
         call write_json(fd, json)
         call delete_json(json)

         ! FITS header
         if (allocated(item%hdr)) then
            print *, 'FITS header size:', size(item%hdr)
            ! print *, item%hdr
            call write_header(fd, item%hdr, size(item%hdr))
            ! call write_header(fd, 'NULL'//c_null_char)
         else
            call write_header(fd, 'NULL', 4)
         end if

         ! send ZFP-compressed spectra
         print *, 'calling image_spectrum_request subroutine'

         ! mean spectrum
         if (allocated(item%mean_spectrum)) then
            call write_spectrum(fd, size(item%mean_spectrum, 2), c_loc(item%mean_spectrum), size(item%mean_spectrum, 1),&
            & ZFP_HIGH_PRECISION)
         end if

         ! integrated spectrum
         if (allocated(item%integrated_spectrum)) then
            call write_spectrum(fd, size(item%integrated_spectrum, 2), c_loc(item%integrated_spectrum),&
            & size(item%integrated_spectrum, 1), ZFP_HIGH_PRECISION)
         end if
      end if

   end subroutine image_spectrum_request

   subroutine image_request(ptr, width, height, fd) bind(C)
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: ptr
      type(dataset), pointer :: item
      integer(kind=c_int), intent(in), value :: width, height, fd

      real(kind=c_float), dimension(:, :, :), allocatable, target :: pixels
      logical(kind=c_bool), dimension(:, :), allocatable, target :: mask
      integer :: i, max_planes

      type(resize_task_t), target :: task(4)
      type(c_ptr) :: task_pid(4)
      integer(kind=c_int) :: task_rc(4), rc

      real :: scale, s1, s2
      integer(kind=c_size_t) :: written

      if (.not. c_associated(ptr)) return
      call c_f_pointer(ptr, item)

      if (.not. allocated(item%pixels)) return
      if (.not. allocated(item%mask)) return

      ! obtain max_planes from the third dimension of item%pixels
      max_planes = size(item%pixels, 3)

      ! check the image dimensions; downscaling may not be necessary
      if ((width .lt. item%naxes(1)) .or. (height .lt. item%naxes(2))) then
         ! downscale item%pixels and item%mask into pixels, mask

         allocate (pixels(width, height, max_planes))
         allocate (mask(width, height))

         ! s1 and s2 should be pretty much the same (within a rounding error)
         s1 = real(width)/real(item%naxes(1))
         s2 = real(height)/real(item%naxes(2))
         scale = 0.5*(s1 + s2)

         do i = 1, max_planes
            task(i)%pSrc = c_loc(item%pixels(:, :, i))
            task(i)%srcWidth = item%naxes(1)
            task(i)%srcHeight = item%naxes(2)

            task(i)%pDest = c_loc(pixels(:, :, i))
            task(i)%dstWidth = width
            task(i)%dstHeight = height

            if (scale .gt. 0.2) then
               task%numLobes = 3
            else
               task%numLobes = 0
            end if

            ! launch a pthread to resize pixels
            task_pid(i) = my_pthread_create(start_routine=c_funloc(launch_resize_task), arg=c_loc(task(i)), rc=task_rc(i))
         end do

         ! Boolean mask: the naive Nearest-Neighbour method
         call resizeNearest(c_loc(item%mask), item%naxes(1), item%naxes(2), c_loc(mask), width, height)
         ! call resizeMask(item%mask, item%naxes(1), item%naxes(2), mask, width, height)

         ! join pixels thread(s)
         do i = 1, max_planes
            rc = my_pthread_join(task_pid(i))
         end do

         ! send pixels
         written = chunked_write(fd, c_loc(pixels), sizeof(pixels))

         ! send mask
         written = chunked_write(fd, c_loc(mask), sizeof(mask))

         deallocate (pixels)
         deallocate (mask)
      else
         ! send item%pixels 'as-is'
         written = chunked_write(fd, c_loc(item%pixels), sizeof(item%pixels))

         ! send item%mask 'as-is'
         written = chunked_write(fd, c_loc(item%mask), sizeof(item%mask))
      end if

   end subroutine image_request

   ! the number of points to which a spectrum should be reduced given the display width <dx> sent by the client
   pure integer function spectrum_threshold(dx, length) result(threshold)
      implicit none

      integer, intent(in) :: dx, length

      threshold = dx/2

      ! LTTB needs at least three points; without a sensible width keep the whole spectrum
      if (threshold .lt. 3) threshold = length

   end function spectrum_threshold

   subroutine LTTB(data, threshold, spectrum)
      implicit NONE

      real, intent(in) :: data(:)
      integer, intent(in) :: threshold
      real, intent(out) :: spectrum(:)

      ! internal variables
      integer i, sampledIndex, a, nextA, dataLength
      real maxAreaPoint, maxArea, area, every

      ! print *, 'downsizing spectrum with Largest-Triangle-Three-Buckets'

      dataLength = size(data)

      ! always add the first point
      spectrum(1) = data(1)
      sampledIndex = 1
      a = 0
      nextA = 0
      maxAreaPoint = 0.0

      ! Bucket size. Leave room for start and end data points
      every = real(dataLength - 2)/real(threshold - 2)

      do i = 0, threshold - 2 - 1
         block
            integer avgRangeStart, avgRangeEnd, avgRangeLength
            real avgX, avgY, pointAX, pointAY
            integer rangeOffs, rangeTo

            avgRangeStart = floor((i + 1)*every) + 1
            avgRangeEnd = floor((i + 2)*every) + 1
            avgRangeEnd = min(avgRangeEnd, dataLength)
            avgRangeLength = avgRangeEnd - avgRangeStart

            avgX = 0.0
            avgY = 0.0

            do while (avgRangeStart < avgRangeEnd)
               avgX = avgX + avgRangeStart
               avgY = avgY + data(1 + avgRangeStart)
               avgRangeStart = avgRangeStart + 1
            end do

            avgX = avgX/avgRangeLength
            avgY = avgY/avgRangeLength

            ! Get the range for this bucket
            rangeOffs = floor((i + 0)*every) + 1
            rangeTo = floor((i + 1)*every) + 1

            ! Point a
            pointAX = a
            pointAY = data(1 + a)

            maxArea = -1

            do while (rangeOffs < rangeTo)
               ! Calculate triangle area over three buckets
               area = abs((pointAX - avgX)*(data(1 + rangeOffs) - pointAY) -&
               &(pointAX - rangeOffs)*(avgY - pointAY))*0.5

               if (area .gt. maxArea) then
                  maxArea = area
                  maxAreaPoint = data(1 + rangeOffs)
                  nextA = rangeOffs ! Next a is this b
               end if

               rangeOffs = rangeOffs + 1
            end do

            spectrum(1 + sampledIndex) = maxAreaPoint ! Pick this point from the bucket
            sampledIndex = sampledIndex + 1
            a = nextA ! This a is the next a (chosen b)
         end block
      end do

      ! always add the last element
      spectrum(1 + sampledIndex) = data(dataLength)
      sampledIndex = sampledIndex + 1

   end subroutine LTTB

   subroutine pix_to_world(item, x, y, ra, dec)
      implicit none

      type(dataset), pointer, intent(in) :: item
      real, intent(in) :: x, y
      real(kind=c_double), intent(out) :: ra, dec

      ! N/A by default
      ra = ieee_value(0.0, ieee_quiet_nan)
      dec = ieee_value(0.0, ieee_quiet_nan)

      if (index(item%ctype1, 'RA') .ne. 0 .or. index(item%ctype1, 'GLON') .ne. 0 .or. index(item%ctype1, 'ELON') .ne. 0) then
         ra = item%crval1 + (x - item%crpix1)*item%cdelt1 ! [deg]
      end if

      if (index(item%ctype2, 'DEC') .ne. 0 .or. index(item%ctype2, 'GLAT') .ne. 0 .or. index(item%ctype2, 'ELAT') .ne. 0) then
         dec = item%crval2 + (y - item%crpix2)*item%cdelt2 ! [deg]
      end if
   end subroutine pix_to_world

   subroutine pix2sky(wcs, x, y, ra, dec)
      implicit none

      type(c_ptr), intent(inout) :: wcs
      real(kind=c_float), intent(in) :: x, y
      real(kind=c_double), intent(out) :: ra, dec

      type(wcsprm_head_t), pointer :: head
      real(kind=c_double), allocatable :: pixcrd(:), imgcrd(:), world(:)
      real(kind=c_double) :: phi(1), theta(1)
      integer(kind=c_int) :: STATUS, STAT(1), naxis

      ! N/A by default
      ra = ieee_value(0.0, ieee_quiet_nan)
      dec = ieee_value(0.0, ieee_quiet_nan)

      if (.not. c_associated(wcs)) return
      call c_f_pointer(wcs, head)

      naxis = head%naxis
      if (naxis .lt. 2) return

      ! wcsp2s reads / writes *ALL* the axes in the FITS header (i.e. 3 or 4 for data cubes), not just the first two
      allocate (pixcrd(naxis), imgcrd(naxis), world(naxis))

      ! wcslib uses 1-indexing for pixel coordinates
      pixcrd = 1.0d0 ! the first channel / polarisation
      pixcrd(1) = real(x, kind=c_double) ! FORTRAN is 1-indexed
      pixcrd(2) = real(y, kind=c_double)

      ! print *, 'pixcrd = ', pixcrd
      STATUS = WCSP2S(wcs, 1, naxis, pixcrd, imgcrd, phi, theta, world, STAT)
      ! print *, STATUS, STAT, 'world = ', world

      if (STATUS .eq. 0) then
         ra = world(1)
         dec = world(2)
      end if

   end subroutine pix2sky

   recursive subroutine launch_resize_task(user) BIND(C, name='launch_resize_task')
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user
      type(resize_task_t), pointer :: task

      if (.not. c_associated(user)) return
      call c_f_pointer(user, task)

      if (task%numLobes .gt. 0) then
         ! use Lanczos
         call resizeLanczos(task%pSrc, task%srcWidth, task%srcHeight, task%pDest, task%dstWidth, task%dstHeight, task%numLobes)
      else
         ! use Super
         call resizeSuper(task%pSrc, task%srcWidth, task%srcHeight, task%pDest, task%dstWidth, task%dstHeight)
      end if

      nullify (task)

   end subroutine launch_resize_task

   pure function FPeq(a, b)
      implicit none

      real(kind=c_double), intent(in) :: a, b
      logical :: FPeq

      real(kind=c_double), parameter :: eps = 1.0d-6

      FPeq = abs(a - b) .lt. eps

   end function FPeq

   pure function spoint_vector3d(lng, lat) result(v)
      implicit none

      real(kind=c_double), intent(in) :: lng, lat
      real(kind=c_double), dimension(3) :: v

      v(1) = cos(lat)*cos(lng)
      v(2) = cos(lat)*sin(lng)
      v(3) = sin(lat)

   end function spoint_vector3d

   pure function vector3d_cross(v1, v2) result(v)
      implicit none

      real(kind=c_double), dimension(3), intent(in) :: v1, v2
      real(kind=c_double), dimension(3) :: v

      v(1) = v1(2)*v2(3) - v1(3)*v2(2)
      v(2) = v1(3)*v2(1) - v1(1)*v2(3)
      v(3) = v1(1)*v2(2) - v1(2)*v2(1)

   end function vector3d_cross

   pure function vector3d_length(v)
      implicit none

      real(kind=c_double), dimension(3), intent(in) :: v
      real(kind=c_double) :: vector3d_length

      vector3d_length = sqrt(v(1)**2 + v(2)**2 + v(3)**2)

   end function vector3d_length

   pure function AngularDistance(p1lng, p1lat, p2lng, p2lat) result(distance)
      implicit none

      real(kind=c_double), intent(in) :: p1lng, p1lat, p2lng, p2lat
      real(kind=c_double) :: distance

      real(kind=c_double) :: dl, f
      real(kind=c_double), dimension(3) :: v1, v2, v3

      dl = p1lng - p2lng
      f = ((sin(p1lat)*sin(p2lat) + cos(p1lat)*cos(p2lat)*cos(dl)))

      if (FPeq(f, 1.0D0)) then
         ! for small distance
         v1 = spoint_vector3d(p1lng, p1lat)
         v2 = spoint_vector3d(p2lng, p2lat)
         v3 = vector3d_cross(v1, v2)
         distance = vector3d_length(v3)
      else
         distance = acos(f)
      end if

   end function AngularDistance

   recursive subroutine spectrum_request_simd(user) BIND(C, name='spectrum_request_simd')
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(spectrum_request_f), pointer :: req

      ! output variables
      real(kind=c_float), dimension(:), allocatable, target :: spectrum, cluster_spectrum

      integer :: first, last, length
      integer :: dimx, dimy
      integer :: max_threads, frame, tid
      integer(c_int) :: x1, x2, y1, y2, plane, max_planes, width, height, average
      real(c_float) :: cx, cy, rx, ry, r, r2
      real(kind=8) :: cdelt3

      ! WCS
      integer :: NKEYRC, RELAX, CTRL, NREJECT, STATUS, IERR, NWCS
      type(C_PTR) :: WCSP
      real(kind=c_double), parameter :: deg2rad = 0.0174532925199432957692369076848861271344287188854172545609719144017d0
      real(kind=c_double), parameter :: rad2deg = 57.2957795130823208767981548141051703324054724665643215491602438614d0

      real(kind=c_double) :: lng, lat;
      real(kind=c_double) :: ra1, dec1, ra2, dec2
      real(kind=c_double) :: beam_width, beam_height
      real(kind=c_double) :: frequency, velocity
      logical(kind=c_bool) :: header

      ! cluster
      type(image_spectrum_request_t), target :: cluster_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) return
      call c_f_pointer(req%ptr, item)

      print *, 'CSV spectrum for ', item%datasetid,&
      &', x1:', req%x1, ', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2, ', plane:', req%plane,&
      &', beam:', req%beam, ', intensity:', req%intensity, ', frame_start:', req%frame_start,&
      & ', frame_end:', req%frame_end, ', ref_freq:', req%ref_freq, ', deltaV:', req%deltaV,&
      &', rest:', req%rest, ', seq_id:', req%seq_id, ', timestamp:', req%timestamp, ', fd:', req%fd

      ! only applicable to FITS data cubes
      if (.not. allocated(item%compressed)) goto 8000

      ! get max_planes
      max_planes = size(item%compressed, 2)

      plane = max(req%plane, 1)
      plane = min(plane, max_planes)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1

      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3), 'plane:', plane

      ! manually override image dimensions if they are not available
      if (req%x1 .eq. -1) req%x1 = 1
      if (req%y1 .eq. -1) req%y1 = 1
      if (req%x2 .eq. -1) req%x2 = item%naxes(1)
      if (req%y2 .eq. -1) req%y2 = item%naxes(2)

      ! sanity checks
      x1 = max(1, req%x1)
      y1 = max(1, req%y1)
      x2 = min(item%naxes(1), req%x2)
      y2 = min(item%naxes(2), req%y2)

      dimx = abs(x2 - x1) + 1
      dimy = abs(y2 - y1) + 1

      ! calculate the centre and squared radius
      cx = 0.5*abs(x1 + x2)
      cy = 0.5*abs(y1 + y2)

      rx = 0.5*abs(x2 - x1)
      ry = 0.5*abs(y2 - y1)

      ! r = 0.5*min(abs(x2 - x1), abs(y2 - y1))
      r = min(abs(cx - x1), abs(cy - y1)) + 1
      r2 = r*r

      if (req%intensity .eq. mean) then
         average = 1
      else
         average = 0
      end if

      width = item%naxes(1)
      height = item%naxes(2)

      ! launch a cluster thread (check if the number of cluster nodes is .gt. 0)
      allocate (cluster_spectrum(first:last))
      cluster_spectrum = 0.0

      cluster_req%datasetid = c_loc(item%datasetid)
      cluster_req%len = size(item%datasetid)

      ! inputs
      cluster_req%image = .false.
      cluster_req%x1 = x1
      cluster_req%y1 = y1
      cluster_req%x2 = x2
      cluster_req%y2 = y2
      cluster_req%plane = plane
      cluster_req%beam = req%beam
      cluster_req%intensity = req%intensity
      cluster_req%frame_start = req%frame_start
      cluster_req%frame_end = req%frame_end
      cluster_req%ref_freq = req%ref_freq
      cluster_req%median = ieee_value(0.0, ieee_quiet_nan) ! unused

      ! outputs
      cluster_req%pixels = c_null_ptr
      cluster_req%mask = c_null_ptr
      cluster_req%spectrum = c_loc(cluster_spectrum)

      cluster_req%dimx = dimx
      cluster_req%dimy = dimy
      cluster_req%length = size(cluster_spectrum)
      cluster_req%no_planes = 1
      cluster_req%sumP = 0.0 ! unused
      cluster_req%sumN = 0.0 ! unused
      cluster_req%countP = 0 ! unused
      cluster_req%countN = 0 ! unused
      cluster_req%valid = .false.

      ! launch a thread
      pid = my_pthread_create(start_routine=c_funloc(fetch_realtime_image_spectrum), arg=c_loc(cluster_req), rc=rc)
      ! end of cluster

      ! allocate and zero-out the spectrum
      allocate (spectrum(first:last))
      spectrum = 0.0

      call get_cdelt3(item, cdelt3)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, spectrum)&
      !$omp& PRIVATE(tid, frame)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last

         ! skip frames for which there is no data on this node
         if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

         ! get a current OpenMP thread (starting from 0 as in C)
         tid = 1 + OMP_GET_THREAD_NUM()

         if (req%beam .eq. square) then
            spectrum(frame) = viewport_spectrum_rect(c_loc(item%compressed(frame, plane)%ptr),&
            &width, height, item%frame_min(frame, plane), item%frame_max(frame, plane),&
            &x1 - 1, x2 - 1, y1 - 1, y2 - 1, average, cdelt3)
         end if

         if (req%beam .eq. circle) then
            spectrum(frame) = viewport_spectrum_circle(c_loc(item%compressed(frame, plane)%ptr),&
            &width, height, item%frame_min(frame, plane), item%frame_max(frame, plane), &
            &x1 - 1, x2 - 1, y1 - 1, y2 - 1, cx - 1, cy - 1, r2, average, cdelt3)
         end if

      end do
      !$omp END DO
      !$omp END PARALLEL

      ! join a thread
      rc = my_pthread_join(pid)

      ! combine the spectra from other cluster nodes (if any)
      if (cluster_req%valid) spectrum = spectrum + cluster_spectrum

      ! WCSLIB
      NKEYRC = (size(item%hdr) - 1)/80

      RELAX = 2**20 - 1 ! WCSHDR_all
      CTRL = 2

      IERR = WCSPIH(item%hdr, NKEYRC, RELAX, CTRL, NREJECT, NWCS, WCSP)
      print *, 'WCSPIH: ', IERR, NREJECT, NWCS

      IF (IERR .EQ. 0) THEN
         call pix2sky(WCSP, cx, cy, lng, lat)

         ! beam_width
         call pix2sky(WCSP, cx - rx, cy, ra1, dec1)
         call pix2sky(WCSP, cx + rx, cy, ra2, dec2)

         ! convert ra, dec from degrees to radians
         ra1 = ra1*deg2rad
         dec1 = dec1*deg2rad

         ra2 = ra2*deg2rad
         dec2 = dec2*deg2rad

         ! convert from radians to degrees
         beam_width = AngularDistance(ra1, dec1, ra2, dec2)*rad2deg

         ! beam_height
         call pix2sky(WCSP, cx, cy - ry, ra1, dec1)
         call pix2sky(WCSP, cx, cy + ry, ra2, dec2)

         ! convert ra, dec from degrees to radians
         ra1 = ra1*deg2rad
         dec1 = dec1*deg2rad

         ra2 = ra2*deg2rad
         dec2 = dec2*deg2rad

         ! convert from radians to degrees
         beam_height = AngularDistance(ra1, dec1, ra2, dec2)*rad2deg

         ! Free the WCSPRM structs and the memory allocated for them.
         STATUS = WCSVFREE(NWCS, WCSP)
      ELSE
         print *, 'WCSPIH error: ', IERR

         ! a backup method
         call pix_to_world(item, cx, cy, lng, lat)
         call pix_to_world(item, cx - rx, cy - ry, ra1, dec1)
         call pix_to_world(item, cx + rx, cy + ry, ra2, dec2)
         beam_width = abs(ra2 - ra1) ! [deg]
         beam_height = abs(dec2 - dec1) ! [deg]
      END IF

      print *, 'lng: ', lng, ', lat: ', lat, ', beam_width: ', beam_width, ', beam_height: ', beam_height

      ! write the CSV header lines (prepended by #)
      if (req%fd .ne. -1) then
         call write_csv_comments(req%fd, plane, logical(item%is_stokes, kind=c_bool), max_planes, req%ra, req%dec,&
         & lng, lat, req%beam, beam_width, beam_height, cx, cy, dimx, dimy, req%deltaV, req%ref_freq,&
         & trim(item%specsys)//c_null_char)
      end if

      ! force a CSV header output
      header = .true.

      ! write out the spectrum line by line
      do frame = first, last
         call get_frame2freq_vel(item, frame, req%ref_freq, req%deltaV, req%rest, frequency, velocity)
         ! print *, "channel:", frame, "f [GHz]: ", frequency, "v [km/s]:", velocity, "intensity: ", spectrum(frame)

         if (req%fd .ne. -1) then
            call write_csv_row(req%fd, frame, frequency, velocity, spectrum(frame),&
            &req%intensity, req%rest, trim(item%bunit)//c_null_char, logical(item%has_velocity, kind=c_bool), header)
         end if

         ! the header row is no longer needed
         if (header) header = .false.
      end do

8000  if (req%fd .ne. -1) call close_pipe(req%fd)
      nullify (item)
      call free(req%ra)
      call free(req%dec)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      return
   end subroutine spectrum_request_simd

   recursive subroutine realtime_image_spectrum_request_simd(user) BIND(C, name='realtime_image_spectrum_request_simd')
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(image_spectrum_request_f), pointer :: req

      ! output variables
      real(kind=c_float), allocatable, target :: pixels(:, :, :), view_pixels(:, :, :)
      real(kind=c_double), allocatable, target :: pixels_I(:, :), pixels_Iv(:, :), pixels_Iv2(:, :)
      logical(kind=c_bool), allocatable, target :: mask(:, :), view_mask(:, :)
      real(kind=c_float), dimension(:), allocatable, target :: spectrum, reduced_spectrum, cluster_spectrum

      integer :: first, last, plane, length, threshold, k, max_planes
      integer :: max_threads, frame, tid
      integer(c_int) :: x1, x2, y1, y2, width, height, average
      real(c_float) :: cx, cy, r, r2
      real(c_float) :: spec
      real(kind=8) :: cdelt3
      real(kind=c_double) :: freq, vel

      real(kind=c_double), allocatable, target :: thread_I(:, :, :), thread_Iv(:, :, :), thread_Iv2(:, :, :)
      real(kind=c_float), allocatable, target :: thread_pixels(:, :, :, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :, :)

      integer :: dimx, dimy, native_size, viewport_size
      integer(c_int) :: precision
      real :: scale

      type(resize_task_t), target :: pixels_task(4)
      type(c_ptr) :: task_pid(4)

      ! cluster
      type(image_spectrum_request_t), target :: cluster_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc, task_rc(4)

      ! moment cluster
      type(image_moment_request_t), target :: moment_req
      type(c_ptr) :: moment_pid
      integer(kind=c_int) :: moment_rc

      ! OpenMP thread-local variables
      real(c_float) :: thread_sumP, thread_sumN
      integer(c_int64_t) :: thread_countP, thread_countN

      type(C_PTR) :: json

      ! timing
      integer(8) :: start_t, finish_t, crate, cmax
      real(c_float) :: elapsed

      ! start the timer
      call system_clock(count=start_t, count_rate=crate, count_max=cmax)

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) then
         call release_session(req%session) ! decrement the session reference counter
         return
      end if
      call c_f_pointer(req%ptr, item)

      ! ifort
      !print *, 'realtime_image_spectrum for ', item%datasetid,&
      !&', dx:', req%dx, ', image:', req%image, ', quality:', req%quality, ', x1:', req%x1, &
      !&', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2, ', plane:', req%plane, ', width:', req%width, &
      !&', height', req%height, ', beam:', req%beam, ', intensity:', req%intensity,&
      !&', frame_start:', req%frame_start, ', frame_end:', req%frame_end, ', ref_freq:', &
      !& req%ref_freq, ', seq_id:', req%seq_id, ', timestamp:', req%timestamp, ', fd:', req%fd

      ! respond with a 2D viewport if req%image .eq. .true.
      if (.not. allocated(item%compressed)) then
         ! check if the item is an HDS spectrum, in which case we can still respond with X-Y cross-hair spectra
         if (item%is_spectrum) then
            ! print *, 'realtime_image_spectrum for ', item%datasetid, ', x:', req%x, ', y:', req%y
            call realtime_hds_spectrum_request(item, req)
         end if

         if (req%image) then
            call realtime_viewport_request(item, req)
         end if

         nullify (item)
         call release_session(req%session) ! decrement the session reference counter
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory

         return
      end if

      ! get max_planes
      max_planes = size(item%compressed, 2)

      plane = max(req%plane, 1)
      plane = min(plane, max_planes)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1
      !print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3), 'plane:', plane ! ifort

      ! obtain viewport dimensions (even going beyond the dims of pixels&mask)
      dimx = abs(req%x2 - req%x1) + 1
      dimy = abs(req%y2 - req%y1) + 1

      ! sanity checks
      x1 = max(1, req%x1)
      y1 = max(1, req%y1)
      x2 = min(item%naxes(1), req%x2)
      y2 = min(item%naxes(2), req%y2)

      ! calculate the centre and squared radius
      cx = 0.5*abs(x1 + x2)
      cy = 0.5*abs(y1 + y2)
      ! r = 0.5*min(abs(x2 - x1), abs(y2 - y1))
      r = min(abs(cx - x1), abs(cy - y1)) + 1
      r2 = r*r

      if (req%intensity .eq. mean) then
         average = 1
      else
         average = 0
      end if

      width = item%naxes(1)
      height = item%naxes(2)

      call get_cdelt3(item, cdelt3)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! do we need the viewport?
      if (req%image) then
         allocate (pixels(dimx, dimy, max_planes))
         allocate (mask(dimx, dimy))

         pixels = 0.0
         mask = .false.

         allocate (thread_pixels(dimx, dimy, max_planes, max_threads))
         allocate (thread_mask(dimx, dimy, max_threads))

         thread_pixels = 0.0
         thread_mask = .false.

         if (req%intensity .eq. velocity .or. req%intensity .eq. dispersion .or. req%intensity .eq. maximum) then
            ! allocate thread-local buffers common for all higher moments
            allocate (thread_I(dimx, dimy, max_threads))
            allocate (pixels_I(dimx, dimy))

            if (req%intensity .ne. maximum) then
               pixels_I = 0.0
               thread_I = 0.0
            else
               pixels_I = -1.0E30
               thread_I = -1.0E30
            end if

            ! velocity / dispersion
            if (req%intensity .eq. velocity .or. req%intensity .eq. dispersion) then
               allocate (pixels_Iv(dimx, dimy))
               allocate (thread_Iv(dimx, dimy, max_threads))

               pixels_Iv = 0.0
               thread_Iv = 0.0
            end if

            ! dispersion
            if (req%intensity .eq. dispersion) then
               allocate (pixels_Iv2(dimx, dimy))
               allocate (thread_Iv2(dimx, dimy, max_threads))

               pixels_Iv2 = 0.0
               thread_Iv2 = 0.0
            end if

            moment_req%datasetid = c_loc(item%datasetid)
            moment_req%len = size(item%datasetid)

            ! inputs
            moment_req%x1 = req%x1
            moment_req%y1 = req%y1
            moment_req%x2 = req%x2
            moment_req%y2 = req%y2
            moment_req%intensity = req%intensity
            moment_req%frame_start = req%frame_start
            moment_req%frame_end = req%frame_end
            moment_req%ref_freq = req%ref_freq
            moment_req%deltaV = req%deltaV
            moment_req%rest = req%rest

            ! outputs
            moment_req%pixels_I = c_loc(pixels_I)

            if (req%intensity .eq. velocity) then
               moment_req%pixels_Iv = c_loc(pixels_Iv)
            else if (req%intensity .eq. dispersion) then
               moment_req%pixels_Iv = c_loc(pixels_Iv)
               moment_req%pixels_Iv2 = c_loc(pixels_Iv2)
            else
               moment_req%pixels_Iv = c_null_ptr
               moment_req%pixels_Iv2 = c_null_ptr
            end if

            moment_req%mask = c_loc(mask)
            moment_req%dimx = dimx
            moment_req%dimy = dimy

            ! launch a thread
            moment_pid = my_pthread_create(start_routine=c_funloc(fetch_realtime_image_moments),&
            & arg=c_loc(moment_req), rc=moment_rc)
            ! end of cluster
         else
            moment_pid = c_null_ptr
         end if
      end if

      ! launch a cluster thread (check if the number of cluster nodes is .gt. 0)
      allocate (cluster_spectrum(first:last))
      cluster_spectrum = 0.0

      cluster_req%datasetid = c_loc(item%datasetid)
      cluster_req%len = size(item%datasetid)

      ! inputs
      cluster_req%image = req%image
      cluster_req%x1 = req%x1
      cluster_req%y1 = req%y1
      cluster_req%x2 = req%x2
      cluster_req%y2 = req%y2
      cluster_req%plane = plane
      cluster_req%beam = req%beam
      cluster_req%intensity = req%intensity
      cluster_req%frame_start = req%frame_start
      cluster_req%frame_end = req%frame_end
      cluster_req%ref_freq = req%ref_freq
      cluster_req%median = ieee_value(0.0, ieee_quiet_nan) ! unused

      ! outputs
      cluster_req%spectrum = c_loc(cluster_spectrum)

      if (req%image) then
         cluster_req%pixels = c_loc(pixels)
         cluster_req%mask = c_loc(mask)
      else
         cluster_req%pixels = c_null_ptr
         cluster_req%mask = c_null_ptr
      end if

      cluster_req%dimx = dimx
      cluster_req%dimy = dimy
      cluster_req%length = size(cluster_spectrum)
      cluster_req%no_planes = max_planes
      cluster_req%sumP = 0.0 ! unused
      cluster_req%sumN = 0.0 ! unused
      cluster_req%countP = 0 ! unused
      cluster_req%countN = 0 ! unused
      cluster_req%valid = .false.

      ! launch a thread
      pid = my_pthread_create(start_routine=c_funloc(fetch_realtime_image_spectrum), arg=c_loc(cluster_req), rc=rc)
      ! end of cluster

      ! allocate and zero-out the spectrum
      allocate (spectrum(first:last))
      spectrum = 0.0

      thread_sumP = 0.0
      thread_countP = 0
      thread_sumN = 0.0
      thread_countN = 0

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, spectrum)&
      !$omp& SHARED(thread_pixels, thread_mask, thread_I, thread_Iv, thread_Iv2) PRIVATE(tid, frame, k, spec, freq, vel)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last

         ! skip frames for which there is no data on this node
         if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

         ! get a current OpenMP thread (starting from 0 as in C)
         tid = 1 + OMP_GET_THREAD_NUM()

         if (.not. req%image) then
            if (req%beam .eq. square) then
               spectrum(frame) = viewport_spectrum_rect(c_loc(item%compressed(frame, plane)%ptr),&
               &width, height, item%frame_min(frame, plane), item%frame_max(frame, plane),&
               &x1 - 1, x2 - 1, y1 - 1, y2 - 1, average, cdelt3)
            end if

            if (req%beam .eq. circle) then
               spectrum(frame) = viewport_spectrum_circle(c_loc(item%compressed(frame, plane)%ptr),&
               &width, height, item%frame_min(frame, plane), item%frame_max(frame, plane), &
               &x1 - 1, x2 - 1, y1 - 1, y2 - 1, cx - 1, cy - 1, r2, average, cdelt3)
            end if
         else
            if (req%intensity .eq. mean .or. req%intensity .eq. integrated) then
               do k = 1, max_planes
                  spec = 0.0

                  if (req%beam .eq. square) then
                     spec = viewport_image_spectrum_rect(c_loc(item%compressed(frame, k)%ptr),&
                     &width, height, item%frame_min(frame, k), item%frame_max(frame, k),&
                     &c_loc(thread_pixels(:, :, k, tid)), c_loc(thread_mask(:, :, tid)), dimx, &
                     &x1 - 1, x2 - 1, y1 - 1, y2 - 1, x1 - req%x1, y1 - req%y1, average, cdelt3, req%median(k),&
                     &thread_sumP, thread_countP, thread_sumN, thread_countN)
                  end if

                  if (req%beam .eq. circle) then
                     spec = viewport_image_spectrum_circle(c_loc(item%compressed(frame, k)%ptr),&
                     &width, height, item%frame_min(frame, k), item%frame_max(frame, k), c_loc(thread_pixels(:, :, k, tid)),&
                     & c_loc(thread_mask(:, :, tid)), dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1,&
                     & x1 - req%x1, y1 - req%y1, cx - 1, cy - 1, r2, average, cdelt3)
                  end if

                  if (k .eq. plane) spectrum(frame) = spec
               end do
            else
               ! handle higher moments here
               if (req%intensity .ne. maximum) then
                  ! calculate the velocity for this frame
                  call get_frame2freq_vel(item, frame, req%ref_freq, req%deltaV, req%rest, freq, vel)
                  ! print *, "thread:", tid, "channel:", frame, "f [GHz]: ", freq, "v [km/s]:", vel
               end if

               ! handle both square and circle viewports by the same function
               ! the circle is a special case of the square, the client side will trim the pixels outside the circle

               ! the 1st moment
               if (req%intensity .eq. velocity) then
                  call viewport_moment_map_1_rect(c_loc(item%compressed(frame, 1)%ptr), width, height,&
                  &item%frame_min(frame, 1), item%frame_max(frame, 1), c_loc(thread_I(:, :, tid)),&
                  &c_loc(thread_Iv(:, :, tid)), c_loc(thread_mask(:, :, tid)), dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1,&
                  & x1 - req%x1, y1 - req%y1, vel)
               end if

               ! the 2nd moment
               if (req%intensity .eq. dispersion) then
                  call viewport_moment_map_2_rect(c_loc(item%compressed(frame, 1)%ptr), width, height,&
                  &item%frame_min(frame, 1), item%frame_max(frame, 1), c_loc(thread_I(:, :, tid)), c_loc(thread_Iv(:, :, tid)),&
                  & c_loc(thread_Iv2(:, :, tid)),c_loc(thread_mask(:, :, tid)), dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1,&
                  & x1 - req%x1, y1 - req%y1, vel)
               end if

               ! the 8th moment (maximum)
               if (req%intensity .eq. maximum) then
                  call viewport_moment_map_8_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, &
                  &item%frame_min(frame, 1), item%frame_max(frame, 1), &
                  &c_loc(thread_I(:, :, tid)), c_loc(thread_mask(:, :, tid)),&
                  & dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1, x1 - req%x1, y1 - req%y1)
               end if
            end if
         end if

      end do
      !$omp END DO
      !$omp END PARALLEL

      ! join a thread
      rc = my_pthread_join(pid)

      ! reduce the pixels/mask locally
      if (req%image) then
         if (req%intensity .eq. mean .or. req%intensity .eq. integrated) then
            do tid = 1, max_threads
               pixels(:, :, :) = pixels(:, :, :) + thread_pixels(:, :, :, tid)
               mask(:, :) = mask(:, :) .or. thread_mask(:, :, tid)
            end do
         end if

         ! join a thread
         rc = my_pthread_join(moment_pid)

         if (req%intensity .eq. velocity) then
            do tid = 1, max_threads
               pixels_I(:, :) = pixels_I(:, :) + thread_I(:, :, tid)
               pixels_Iv(:, :) = pixels_Iv(:, :) + thread_Iv(:, :, tid)
               mask(:, :) = mask(:, :) .or. thread_mask(:, :, tid)
            end do

            ! M1
            pixels(:, :, 1) = real(pixels_Iv(:, :)/pixels_I(:, :), kind=c_float)

            ! adjust the mask (account for division by zero and NaNs in the velocity map)
            mask(:, :) = mask(:, :) .and. (pixels_I(:, :) .ne. 0.0) .and. ieee_is_finite(pixels(:, :, 1))

            ! set pixels to zero where the mask is false
            pixels(:, :, 1) = merge(pixels(:, :, 1), 0.0, mask(:, :))
         end if

         if (req%intensity .eq. dispersion) then
            do tid = 1, max_threads
               pixels_I(:, :) = pixels_I(:, :) + thread_I(:, :, tid)
               pixels_Iv(:, :) = pixels_Iv(:, :) + thread_Iv(:, :, tid)
               pixels_Iv2(:, :) = pixels_Iv2(:, :) + thread_Iv2(:, :, tid)
               mask(:, :) = mask(:, :) .or. thread_mask(:, :, tid)
            end do

            ! M2
            pixels(:, :, 1) = real(pixels_Iv2(:, :)/pixels_I(:, :) - (pixels_Iv(:, :)/pixels_I(:, :))**2, kind=c_float)

            ! adjust the mask (account for division by zero and NaNs in the velocity map)
            mask(:, :) = mask(:, :) .and. (pixels_I(:, :) .ne. 0.0) .and. ieee_is_finite(pixels(:, :, 1))&
            & .and. (pixels(:, :, 1) .ge. 0.0)

            ! set pixels to zero where the mask is false
            pixels(:, :, 1) = merge(sqrt(pixels(:, :, 1)), 0.0, mask(:, :))
         end if

         if (req%intensity .eq. maximum) then
            do tid = 1, max_threads
               ! use a maximum operator
               pixels_I(:, :) = max(pixels_I(:, :), thread_I(:, :, tid))
               mask(:, :) = mask(:, :) .or. thread_mask(:, :, tid)
            end do

            ! M8
            pixels(:, :, 1) = real(pixels_I(:, :), kind=c_float)

            ! replace the no-data sentinel before resizing; Lanczos filtering would spread it into valid pixels
            pixels(:, :, 1) = merge(pixels(:, :, 1), 0.0, mask(:, :))
         end if
      end if

      ! combine the spectra from other cluster nodes (if any)
      if (cluster_req%valid) spectrum = spectrum + cluster_spectrum

      ! the spectrum part
      if (req%image) then
         precision = ZFP_HIGH_PRECISION
      else
         precision = ZFP_MEDIUM_PRECISION
      end if

      threshold = spectrum_threshold(req%dx, size(spectrum, 1))

      if (size(spectrum) .gt. threshold) then
         ! allocate and downsize the spectrum
         allocate (reduced_spectrum(threshold))
         call LTTB(spectrum, threshold, reduced_spectrum)

         ! end the timer
         call system_clock(finish_t)
         elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

         call write_ws_spectrum(req%session, req%seq_id, req%timestamp, elapsed,&
         &c_loc(reduced_spectrum), size(reduced_spectrum), precision)
      else
         ! end the timer
         call system_clock(finish_t)
         elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

         call write_ws_spectrum(req%session, req%seq_id, req%timestamp, elapsed,&
         &c_loc(spectrum), size(spectrum), precision)
      end if

      ! the image (viewport) part
      if (req%image) then
         select case (req%quality)
          case (low)
            precision = ZFP_LOW_PRECISION
          case (high)
            precision = ZFP_HIGH_PRECISION
          case default
            precision = ZFP_MEDIUM_PRECISION
         end select

         native_size = dimx*dimy
         viewport_size = req%width*req%height
         scale = real(req%width)/real(dimx)

         ! print *, 'native:', native_size, 'viewport:', viewport_size, 'scale:', scale ! ifort

         if (native_size .gt. viewport_size) then
            ! downsize the pixels/mask from {dimx,dimy} to {req%width,req%height}

            allocate (view_pixels(req%width, req%height, max_planes))
            allocate (view_mask(req%width, req%height))

            do k = 1, max_planes
               pixels_task(k)%pSrc = c_loc(pixels(:, :, k))
               pixels_task(k)%srcWidth = dimx
               pixels_task(k)%srcHeight = dimy

               pixels_task(k)%pDest = c_loc(view_pixels(:, :, k))
               pixels_task(k)%dstWidth = req%width
               pixels_task(k)%dstHeight = req%height

               if (scale .gt. 0.2) then
                  pixels_task(k)%numLobes = 3
               else
                  pixels_task(k)%numLobes = 0
               end if

               ! launch a pthread to resize pixels
               task_pid(k) = my_pthread_create(start_routine=c_funloc(launch_resize_task),&
               & arg=c_loc(pixels_task(k)), rc=task_rc(k))
            end do

            call resizeNearest(c_loc(mask), dimx, dimy, c_loc(view_mask), req%width, req%height)
            ! call resizeMask(mask, dimx, dimy, view_mask, req%width, req%height)

            ! join a thread(s)
            do k = 1, max_planes
               rc = my_pthread_join(task_pid(k))

               if (req%intensity .eq. dispersion) then
                  ! count the number of negative view_pixels (should be zero for a physically meaningful dispersion map)
                  if (any(view_pixels(:, :, k) .lt. 0.0)) then
                     print *, "warning: detected negative view_pixels in the dispersion map, setting them to zero"
                     view_pixels(:, :, k) = merge(view_pixels(:, :, k), 0.0, view_pixels(:, :, k) .ge. 0.0)
                  end if
               end if
            end do

            json = DownsizeJSONPolarization(item%hdr, item%naxes(1), item%naxes(2), view_pixels, view_mask, req%width, &
            &req%height, req%beam)

            ! end the timer
            call system_clock(finish_t)
            elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

            call write_ws_viewport(req%session, req%seq_id, req%timestamp, elapsed,&
            &req%width, req%height, c_loc(view_pixels(:, :, plane)), c_loc(view_mask), precision)
         else
            ! no need for downsizing
            json = DownsizeJSONPolarization(item%hdr, item%naxes(1), item%naxes(2), pixels, mask, dimx, dimy, req%beam)

            ! end the timer
            call system_clock(finish_t)
            elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

            call write_ws_viewport(req%session, req%seq_id, req%timestamp, elapsed,&
            &dimx, dimy, c_loc(pixels(:, :, plane)), c_loc(mask), precision)
         end if

         call write_ws_json_polarisation(req%session, req%seq_id, req%timestamp, elapsed, json)

         ! deallocate the memory
         call delete_json(json)
      end if

      nullify (item)
      call release_session(req%session) ! decrement the session reference counter
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      ! print *, 'realtime_image_spectrum elapsed time:', elapsed, '[ms]' ! ifort

   end subroutine realtime_image_spectrum_request_simd

   function find_nearest(arr, value) result(nearest)
      implicit none

      integer(c_int), dimension(:), intent(in) :: arr
      real(c_float), intent(in) :: value
      real(c_float) :: nearest

      integer(c_int) :: i, n
      real(c_float) :: diff, min_diff

      n = size(arr)
      min_diff = abs(arr(1) - value)
      nearest = arr(1)

      ! check the size of the array, if it's 1 then return the first element
      if (n .eq. 1) return

      do i = 2, n
         diff = abs(arr(i) - value)
         if (diff .lt. min_diff) then
            min_diff = diff
            nearest = arr(i)
         end if
      end do

   end function find_nearest

   function find_peak(row, mask, x) result(centre)
      use peaks
      use risk
      implicit none

      real(c_float), intent(in) :: row(:)
      logical(kind=c_bool), intent(in) :: mask(:)
      real(c_float), intent(in) :: x

      integer(c_int), allocatable :: maxind(:), minind(:)
      real(c_float), allocatable :: packed(:), maxvals(:), minvals(:)

      real(c_float) :: mean, threshold
      real(c_float) :: centre

      ! NaN by default
      centre = ieee_value(0.0, ieee_quiet_nan)

      packed = pack(row, mask)

      ! check the size of the packed row, if it's empty then return
      if (size(packed) .eq. 0) return

      mean = average(row)
      threshold = mean + 1.5*stdm(row, mean) ! was 3.0 * std

      print *, 'peaks threshold:', threshold, 'max:', maxval(row), 'min:', minval(row)

      ! find the peaks
      call peak_detect(row, threshold, maxind, maxvals, minind, minvals)
      print *, 'peaks:', maxind, maxvals

      ! if no peaks found then return
      if (size(maxind) .eq. 0) return

      ! find the peak closest to the middle of the row
      centre = find_nearest(maxind, x)
   end function find_peak

   ! a point (i, j) rotated by a theta angle around the point (x0, y0)
   pure function rotated_gaussian(i, j, x0, y0, b, w, gamma, theta) result(y)
      implicit none

      real(c_float), intent(in) :: i, j, x0, y0, theta, b, w, gamma
      real(c_float) :: y, inner

      inner = (i - x0)*cos(theta) - (j - y0)*sin(theta)
      y = b + w*exp(-gamma*inner**2)
   end function rotated_gaussian

   ! a single Gaussian activation function
   ! \[CapitalPhi][x_, b_, w_, \[Gamma]_, \[Mu]_] = b + w Exp[-\[Gamma] (x - \[Mu])^2]
   pure function gaussian(x, b, w, gamma, mu) result(y)
      implicit none

      real, intent(in) :: x, b, w, gamma, mu
      real :: y

      y = b + w*exp(-gamma*(x - mu)**2)
   end function gaussian

   pure function gaussian_derive(x, b, w, gamma, mu) result(y)
      implicit none

      real, intent(in) :: x, b, w, gamma, mu
      real :: y

      y = -2.0*gamma*w*(x - mu)*exp(-gamma*(x - mu)**2)
   end function gaussian_derive

   ! a rotation transform of (px, py) by a theta angle around the point (alpha, beta)
   pure subroutine rotate(px, py, alpha, beta, theta, qx, qy)
      implicit none

      real, intent(in) :: px, py, alpha, beta, theta
      real, intent(out) :: qx, qy

      real :: dx, dy

      dx = px - alpha
      dy = py - beta

      qx = alpha + dx*cos(theta) - dy*sin(theta)
      qy = beta + dx*sin(theta) + dy*cos(theta)
   end subroutine rotate

   pure subroutine rotate_derive(px, py, alpha, beta, theta, dqx, dqy)
      implicit none

      real, intent(in) :: px, py, alpha, beta, theta
      real, intent(out) :: dqx, dqy

      real :: dx, dy

      dx = px - alpha
      dy = py - beta

      dqx = -dx*sin(theta) - dy*cos(theta)
      dqy = dx*cos(theta) - dy*sin(theta)
   end subroutine rotate_derive

   ! a correlation between the target viewport and the rotated line
   function correlation(theta, b, w, gamma, mu, view, mask) result(corr)
      use omp_lib
      implicit none

      real(c_float), intent(in) :: theta, b, w, gamma, mu
      real(c_float), dimension(:, :), intent(in) :: view
      logical(kind=c_bool), dimension(:, :), intent(in) :: mask

      integer :: i, j, dimx, dimy, max_threads
      real :: corr, x0, y0

      corr = 0.0

      dimx = size(view, 1)
      dimy = size(view, 2)

      x0 = mu
      y0 = real(dimy)/2

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! use OpenMP to parallelize the loop, reducing +:corr

      !$omp PARALLEL DEFAULT(SHARED) SHARED(view, mask, dimx, dimy, x0, y0, b, w, gamma, theta)&
      !$omp& PRIVATE(i, j)&
      !$omp& REDUCTION(+:corr)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do j = 1, dimy
         do i = 1, dimx
            if (mask(i, j)) then
               corr = corr + view(i, j)*rotated_gaussian(real(i), real(j), x0, y0, b, w, gamma, theta)
            end if
         end do
      end do
      !$omp END DO
      !$omp END PARALLEL
   end function correlation

   ! a point (i, j) rotated by a theta angle around the point (x0, y0)
   pure function corr_derive(i, j, x0, y0, b, w, gamma, theta) result(dtheta)
      implicit none

      real, intent(in) :: i, j, x0, y0, b, w, gamma, theta

      real :: inner, inner2, peak, dtheta

      ! intermediate variables
      inner = (i - x0)*cos(theta) - (j - y0)*sin(theta)
      inner2 = inner**2
      peak = exp(-gamma*inner2)

      ! derivative
      dtheta = 2.0*gamma*w*peak*inner*((j - y0)*cos(theta) + (i - x0)*sin(theta))

   end function corr_derive

   ! find the first derivative of the correlation function with respect to the angle theta
   function derivative_theta(theta, b, w, gamma, mu, view, mask) result(deriv)
      use omp_lib
      implicit none

      real(c_float), intent(in) :: theta, b, w, gamma, mu
      real(c_float), dimension(:, :), intent(in) :: view
      logical(kind=c_bool), dimension(:, :), intent(in) :: mask

      integer :: i, j, dimx, dimy, max_threads
      real :: deriv, qx, qy, dqx, dqy, x0, y0, rotated_derive

      deriv = 0.0

      dimx = size(view, 1)
      dimy = size(view, 2)

      x0 = mu
      y0 = real(dimy)/2

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! use OpenMP to parallelize the loop, reducing +:deriv
      !$omp PARALLEL DEFAULT(SHARED) SHARED(view, mask, dimx, dimy, x0, y0, theta, b, w, gamma, mu)&
      !$omp& PRIVATE(i, j, qx, qy, dqx, dqy, rotated_derive)&
      !$omp& REDUCTION(+:deriv)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do j = 1, dimy
         do i = 1, dimx
            if (mask(i, j)) then
               !call rotate(real(i), real(j), x0, y0, theta, qx, qy)
               !call rotate_derive(real(i), real(j), x0, y0, theta, dqx, dqy)
               !rotated_derive = gaussian_derive(qx, b, w, gamma, mu)
               !deriv = deriv + view(i, j) * rotated_derive * dqx
               deriv = deriv + view(i, j)*corr_derive(real(i), real(j), x0, y0, b, w, gamma, theta)
            end if
         end do
      end do
      !$omp END DO
      !$omp END PARALLEL

      return
   end function derivative_theta

   ! use Differential Evolution to adjust the peak parameters
   subroutine de_peak(b, w, gamma, mu, theta, view, mask, max_iter)
      use differential_evolution
      use omp_lib
      implicit none

      real(c_float), intent(inout) :: b, w, gamma, mu, theta
      real(c_float), dimension(:, :), CONTIGUOUS, target, intent(in) :: view
      logical(kind=c_bool), dimension(:, :), CONTIGUOUS, target, intent(in) :: mask
      integer(c_int), intent(in) :: max_iter

      ! search space dimensionality
      integer, parameter :: noparams = 2
      integer :: pop_size = 10*noparams ! a population size

      real(float) :: min_val(noparams), max_val(noparams)
      type(Population) :: pop

      integer :: max_threads, iter, i, dimx, dimy
      real(float) :: cost
      real(c_float) :: mu0, theta0

      dimx = size(view, 1)
      dimy = size(view, 2)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! the first parameter is mu
      min_val(1) = mu - 10.0
      max_val(1) = mu + 10.0

      ! the second one is theta, +/- 10 degrees around theta [rad]
      ! min_val(2) = theta - 10.0/180.0*3.14159265358979323846
      ! max_val(2) = theta + 10.0/180.0*3.14159265358979323846

      ! the angle search space is between -pi/2 and pi/2
      min_val(2) = -3.14159265358979323846/2
      max_val(2) = 3.14159265358979323846/2

      ! initialize the population
      call init_population(pop, pop_size, noparams, min_val, max_val)

      ! evaluate the correlation for the population <max_iter> times
      do iter = 1, max_iter
         ! evaluate the population
         !$omp parallel shared(pop, view, mask, b, w, gamma) private(i, cost, mu0, theta0)&
         !$omp& NUM_THREADS(max_threads)
         !$omp do schedule(dynamic)
         do i = 1, pop_size
            mu0 = pop%curr(i)%genotype(1)
            theta0 = pop%curr(i)%genotype(2)
            ! cost = - correlation(theta0, b, w, gamma, mu0, view, mask) ! maximize the correlation = minimize the cost
            cost = -CorrelationSIMD(theta0, b, w, gamma, mu0, c_loc(view), c_loc(mask), dimx, dimy)
            pop%curr(i)%cost = cost

            if (cost .le. pop%best(i)%cost) then
               pop%best(i)%cost = cost
               pop%best(i)%genotype = pop%curr(i)%genotype
            end if

            !$omp critical
            call update_pop_best(pop, cost, i)
            !$omp end critical
         end do
         !$omp end do
         !$omp end parallel

         ! print the best cost
         print *, "iter:", iter, "best cost:", pop%best_cost, "best idx:", pop%best_idx, "best genotype:",&
         & pop%best(pop%best_idx)%genotype

         ! evolve the population
         call update_population(pop, min_val, max_val)
      end do

      ! print the final best solution
      if (pop%best_idx .ne. 0) then
         print *, "best cost:", pop%best_cost, "best genotype:", pop%best(pop%best_idx)%genotype

         ! extract the optimal parameters
         mu = pop%best(pop%best_idx)%genotype(1)
         theta = pop%best(pop%best_idx)%genotype(2)
      end if

      call finalize_population(pop)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()
   end subroutine de_peak

   ! use Differential Evolution to adjust the peak parameters
   subroutine de_window(b, w, gamma, mu, theta, view, mask, max_iter)
      use differential_evolution
      use omp_lib
      implicit none

      real(c_float), intent(inout) :: b, w, gamma, mu, theta
      real(c_float), dimension(:, :), CONTIGUOUS, target, intent(in) :: view
      logical(kind=c_bool), dimension(:, :), CONTIGUOUS, target, intent(in) :: mask
      integer(c_int), intent(in) :: max_iter

      ! search space dimensionality
      integer, parameter :: noparams = 3
      integer, parameter :: pop_size = 10*noparams ! a population size

      real(float) :: min_val(noparams), max_val(noparams), genome(noparams)
      type(Population) :: pop

      integer :: max_threads, iter, i, dimx, dimy
      real(float) :: cost
      real(c_float) :: mu0, sigma0, theta0

      dimx = size(view, 1)
      dimy = size(view, 2)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! the first parameter is mu
      min_val(1) = mu - 10.0
      max_val(1) = mu + 10.0

      ! the second one is theta, +/- 10 degrees around theta [rad]
      ! min_val(2) = theta - 10.0/180.0*3.14159265358979323846
      ! max_val(2) = theta + 10.0/180.0*3.14159265358979323846

      ! the angle search space is between -pi/2 and pi/2
      min_val(2) = -3.14159265358979323846/2
      max_val(2) = 3.14159265358979323846/2

      ! the third parameter is the window width sigma
      min_val(3) = 0.5
      max_val(3) = dimx/5.0

      ! initialize the population
      call init_population(pop, pop_size, noparams, min_val, max_val)

      ! evaluate the correlation for the population <max_iter> times
      do iter = 1, max_iter
         ! evaluate the population
         !$omp parallel shared(pop, view, mask, w) private(i, cost, mu0, sigma0, theta0, genome)&
         !$omp& NUM_THREADS(max_threads)
         !$omp do schedule(auto)
         do i = 1, pop_size
            genome = pop%curr(i)%genotype
            mu0 = genome(1)
            theta0 = genome(2)
            sigma0 = genome(3)

            !mu0 = pop%curr(i)%genotype(1)
            !theta0 = pop%curr(i)%genotype(2)
            !sigma0 = pop%curr(i)%genotype(3)

            cost = WindowSIMDErr(theta0, w, mu0, sigma0, c_loc(view), c_loc(mask), dimx, dimy)
            pop%curr(i)%cost = cost

            if (cost .le. pop%best(i)%cost) then
               pop%best(i)%cost = cost
               pop%best(i)%genotype = pop%curr(i)%genotype
            end if

            !$omp critical
            call update_pop_best(pop, cost, i)
            !$omp end critical
         end do
         !$omp end do
         !$omp end parallel

         ! print the best cost
         ! print *, "iter:", iter, "best cost:", pop%best_cost, "best idx:", pop%best_idx, "best genotype:",&
         ! & pop%best(pop%best_idx)%genotype

         ! evolve the population
         call update_population(pop, min_val, max_val)
      end do

      ! print the final best solution
      if (pop%best_idx .ne. 0) then
         print *, "de_window best cost:", pop%best_cost, "best genotype:", pop%best(pop%best_idx)%genotype

         ! extract the optimal parameters
         mu = pop%best(pop%best_idx)%genotype(1)
         theta = pop%best(pop%best_idx)%genotype(2)
         gamma = pop%best(pop%best_idx)%genotype(3)
      end if

      call finalize_population(pop)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()
   end subroutine de_window

   function bisect_angle(a, b, b0, w, gamma, mu, view, mask) result(angle)
      implicit none

      real(c_float), intent(in) :: a, b, b0, w, gamma, mu
      real(c_float), dimension(:, :), intent(in) :: view
      logical(kind=c_bool), dimension(:, :), intent(in) :: mask

      real(c_float) :: angle, angle1, angle2
      real(c_float) :: deriv1, deriv2, deriv

      integer :: i

      angle1 = a
      angle2 = b

      deriv1 = derivative_theta(angle1, b0, w, gamma, mu, view, mask)
      deriv2 = derivative_theta(angle2, b0, w, gamma, mu, view, mask)

      ! verify that the signs differ, if not return the mid-point
      if (sign(1.0, deriv1) .eq. sign(1.0, deriv2)) then
         angle = 0.5*(angle1 + angle2)
         return
      end if

      do i = 1, 20
         angle = 0.5*(angle1 + angle2)
         deriv = derivative_theta(angle, b0, w, gamma, mu, view, mask)

         ! examine the sign of the derivative at the mid-point
         if (sign(1.0, deriv1) .eq. sign(1.0, deriv)) then
            angle1 = angle
         else
            angle2 = angle
         end if
      end do

      angle = 0.5*(angle1 + angle2)
   end function bisect_angle

   function find_angle(b, w, gamma, mu, view, mask, angle1, angle2) result(angle_max)
      implicit none

      real(c_float), intent(in) :: b, w, gamma, mu
      real(c_float), dimension(:, :), intent(in) :: view
      logical(kind=c_bool), dimension(:, :), intent(in) :: mask
      integer, intent(in) :: angle1, angle2

      real, parameter :: deg2rad = 0.017453292519943295769236907684886

      real(c_float) :: max_corr, corr
      real(c_float) :: angle, angle_max
      integer :: i, step

      max_corr = -huge(0.0)
      angle_max = 0.0
      step = max(nint((angle2 - angle1)/180.0*10), 1)

      do i = angle1, angle2 - step, step
         angle = real(i)*deg2rad
         corr = correlation(angle, b, w, gamma, mu, view, mask)

         ! print *, 'angle [deg]:', i, 'correlation:', corr

         if (corr .gt. max_corr) then
            max_corr = corr
            angle_max = angle
         end if
      end do

      ! further refine the angle with a bi-section method
      ! the angle is between [angle - step, angle + step], in radians
      angle_max = bisect_angle(angle_max - real(step)*deg2rad, angle_max + real(step)*deg2rad,&
      & b, w, gamma, mu, view, mask)

      ! print the final correlation value for the best angle
      corr = correlation(angle_max, b, w, gamma, mu, view, mask)
      print *, 'find_angle [rad]:', angle_max, 'correlation:', corr

   end function find_angle

   subroutine trace_hds_spectrum(x1, y1, x2, y2, x0, y0, len, theta, view_pixels, view_mask, spectrum, mask)
      implicit none

      real(c_float), intent(in) :: x1, y1, x2, y2, x0, y0
      integer, intent(in) :: len
      real(c_float), intent(in) :: theta
      real(c_float), dimension(:, :), intent(in) :: view_pixels
      logical(kind=c_bool), dimension(:, :), intent(in) :: view_mask

      real(c_float), dimension(:), allocatable, intent(out) :: spectrum
      logical(kind=c_bool), dimension(:), allocatable, intent(out) :: mask

      ! internal spectrum/mask arrays with length 'len'
      real(c_float) :: line_pixels(len)
      logical(kind=c_bool) :: line_mask(len)

      real :: dx, dy, qx, qy, t, tx, ty, inc
      integer :: x, y, prev_x, prev_y
      integer :: count, nx, ny

      ! the limits of the viewport
      nx = size(view_pixels, 1)
      ny = size(view_pixels, 2)

      ! trace the line from (x1, y1) to (x2, y2) using a parameter t
      prev_x = 0
      prev_y = 0

      dx = x2 - x1
      dy = y2 - y1

      inc = 1.0/real(len)
      t = 0.0
      count = 0

      ! t goes from 0 to 1
      do while (t .le. 1.0)
         ! move along the line parametrised by a vector (dx, dy)
         tx = x1 + t*dx
         ty = y1 + t*dy

         ! update the line parameter t
         t = t + inc

         call rotate(tx, ty, x0, y0, theta, qx, qy)

         x = int(nint(qx))
         y = int(nint(qy))

         ! check the bounds
         if ((x .lt. 1) .or. (x .gt. nx) .or. (y .lt. 1) .or. (y .gt. ny)) cycle

         ! compare with the previous point
         if ((x .eq. prev_x) .and. (y .eq. prev_y)) cycle

         ! update the previous point
         prev_x = x
         prev_y = y

         count = count + 1
         line_pixels(count) = view_pixels(x, y)
         line_mask(count) = view_mask(x, y)

         ! print *, 'x:', x, 'y:', y, 't:', t, 'count:', count, 'pixel:', line_pixels(count), 'mask:', line_mask(count)
      end do

      print *, 'dx:', dx, 'dy:', dy, 'inc:', inc, 'count:', count

      if (count .gt. 0) then
         ! return the spectrum and mask
         spectrum = line_pixels(1:count)
         mask = line_mask(1:count)
      end if

      ! print the first 10 values of outspec and outmask
      print *, 'outspec:', spectrum(1:10)
      print *, 'outmask:', mask(1:10)

   end subroutine trace_hds_spectrum

   subroutine rotate_hds_image_spectrum_y(pixels, mask, x0, y0, theta, gamma, yspec, ymask)
      implicit none

      real(c_float), dimension(:, :), intent(in), target :: pixels
      logical(kind=c_bool), dimension(:, :), intent(in), target :: mask
      real(c_float), intent(in) :: x0, y0, theta, gamma

      ! X and Y spectra
      real(c_float), allocatable, intent(out) :: yspec(:)
      logical(kind=c_bool), allocatable, intent(out) :: ymask(:)

      ! the viewport and the mask
      real(c_float), allocatable, target :: outspec(:)
      logical(kind=c_bool), allocatable, target :: outmask(:)

      integer :: dimx, dimy, i, j, tx, ty
      integer :: ymin, ymax ! non-NaN spectrum bounds
      logical(kind=c_bool), allocatable, target :: valid(:)
      integer :: x1, x2 ! the Y spectrum band

      real :: qx, qy, val
      integer :: count

      dimx = size(pixels, 1)
      dimy = size(pixels, 2)

      x1 = int(nint(x0 - gamma))
      x2 = int(nint(x0 + gamma))

      ! check the bounds
      x1 = max(1, x1)
      x2 = min(dimx, x2)

      print *, 'rotate_hds_image_spectrum x1,x2 band limits:', x1, x2

      ! a full wide-band Y spectrum
      allocate (outspec(dimy))
      allocate (outmask(dimy))
      allocate (valid(dimy))

      ! go through the i, j pixels and rotate them around the point (x0, y0) by the angle theta
      call hds_image_spectrum_y(x1 - 1, x2 - 1, x0 - 1.0, y0 - 1.0, theta, c_loc(pixels), c_loc(mask), dimx, dimy,&
      & c_loc(outspec), c_loc(outmask), c_loc(valid))

      ! find the non-NaN bounds
      ymin = 1
      ymax = dimy

      do i = 1, dimy
         if (valid(i)) then
            ymin = i
            exit
         end if
      end do

      do i = dimy, 1, -1
         if (valid(i)) then
            ymax = i
            exit
         end if
      end do

      yspec = outspec(ymin:ymax)
      ymask = outmask(ymin:ymax)

      ! print the final count
      print *, 'rotate_hds_image_spectrum_y count:', size(yspec)

      ! print the first 10 values of yspec and ymask
      ! print *, '  yspec:', yspec(1:10)
      ! print *, '  ymask:', ymask(1:10)

   end subroutine rotate_hds_image_spectrum_y

   subroutine rotate_hds_image_spectrum_x(pixels, mask, x0, y0, theta, gamma, xspec, xmask)
      implicit none

      real(c_float), dimension(:, :), intent(in), target :: pixels
      logical(kind=c_bool), dimension(:, :), intent(in), target :: mask
      real(c_float), intent(in) :: x0, y0, theta, gamma

      ! X and Y spectra
      real(c_float), allocatable, intent(out) :: xspec(:)
      logical(kind=c_bool), allocatable, intent(out) :: xmask(:)

      ! the intermediate spectrum and the mask
      real(c_float), allocatable, target :: outspec(:)
      logical(kind=c_bool), allocatable, target :: outmask(:)

      integer :: dimx, dimy, i
      integer :: xmin, xmax ! non-NaN spectrum bounds
      logical(kind=c_bool), allocatable, target :: valid(:)

      dimx = size(pixels, 1)
      dimy = size(pixels, 2)

      allocate (outspec(dimx))
      allocate (outmask(dimx))
      allocate (valid(dimx))

      ! go through the X axis pixels, rotate them around the point (x0, y0) by the angle theta
      ! C array indexing starts from 0
      call hds_image_spectrum_x(x0 - 1.0, y0 - 1.0, theta, c_loc(pixels), c_loc(mask), dimx, dimy,&
      & c_loc(outspec), c_loc(outmask), c_loc(valid))

      ! find the non-NaN X min/max bounds
      xmin = 1
      xmax = dimx

      do i = 1, dimx
         if (valid(i)) then
            xmin = i
            exit
         end if
      end do

      do i = dimx, 1, -1
         if (valid(i)) then
            xmax = i
            exit
         end if
      end do

      xspec = outspec(xmin:xmax)
      xmask = outmask(xmin:xmax)

   end subroutine rotate_hds_image_spectrum_x

   subroutine realtime_hds_spectrum_request(item, req)
      use risk
      implicit none

      type(dataset), pointer :: item
      type(image_spectrum_request_f), pointer :: req

      ! timing
      integer(8) :: start_t, finish_t, crate, cmax
      real(c_float) :: elapsed

      integer(c_int) :: x, y, x1, x2, y1, y2

      ! the viewport
      real(kind=c_float), allocatable :: view_pixels(:, :)
      logical(kind=c_bool), allocatable :: view_mask(:, :)
      real(kind=c_float), allocatable :: viewport(:)

      ! X and Y spectra
      real(kind=c_float), allocatable, target :: xspec(:), yspec(:)
      logical(kind=c_bool), allocatable, target :: xmask(:), ymask(:)

      ! peaks detection
      real(kind=c_float), allocatable :: row(:)
      logical(kind=c_bool), allocatable :: mask(:)
      real(kind=c_float) :: x0, b, w, gamma, mu, theta, angle
      integer :: angle1, angle2

      integer(c_int) :: precision

      ! start the timer
      call system_clock(count=start_t, count_rate=crate, count_max=cmax)

      if ((.not. allocated(item%pixels)) .or. (.not. allocated(item%mask))) return

      if ((req%x .eq. -1) .or. (req%y .eq. -1)) return

      ! sanity checks
      x1 = max(1, req%x1)
      y1 = max(1, req%y1)
      x2 = min(item%naxes(1), req%x2)
      y2 = min(item%naxes(2), req%y2)

      x = max(1, req%x)
      y = max(1, req%y)
      x = min(item%naxes(1), x)
      y = min(item%naxes(2), y)

      print *, 'realtime_hds_spectrum for ', item%datasetid, ', x:', x, ', y:', y

      ! the viewport
      view_pixels = item%pixels(x1:x2, y1:y2, 1)
      view_mask = item%mask(x1:x2, y1:y2)

      ! pack the viewport for further re-use
      viewport = pack(view_pixels, view_mask)

      ! spectra & masks along the X and Y axes
      xspec = item%pixels(:, y, 1)
      xmask = item%mask(:, y)

      yspec = item%pixels(x, :, 1)
      ymask = item%mask(x, :)

      print *, 'xspec:', size(xspec), 'yspec:', size(yspec)
      print *, 'xmask:', size(xmask), 'ymask:', size(ymask)

      ! viewport centre row
      row = item%pixels(x1:x2, y, 1)
      mask = item%mask(x1:x2, y)

      print *, 'row:', size(row), 'mask:', size(mask)

      x0 = real(size(row))/2
      mu = find_peak(row, mask, x0)
      print *, 'x0:', x0, 'mu:', mu

      ! check the size of the viewport
      if ((.not. req%tracking) .or. (size(viewport) .eq. 0) .or. ieee_is_nan(mu)) then
         theta = 0.0
      else
         ! initial parameters for the Gaussian
         b = average(viewport) ! bias = the average of the viewport
         w = maxval(viewport) - minval(viewport) - b ! Max[view] - Min[view] - bias
         gamma = real(size(row))/1000 ! a small gamma value
         ! gamma = 5.0 ! more-or-less one pixel width
         print *, 'b:', b, 'w:', w, 'gamma:', gamma

         ! theta = find_angle(b, w, gamma, mu, view_pixels, view_mask, -90, 90)
         ! print *, 'theta angle [rad]:', theta , ', degrees:', theta*180/3.1415926535897932384626433832795

         ! Differential Evolution
         ! call de_peak(b, w, gamma, mu, theta, view_pixels, view_mask, 100)
         call de_window(b, w, gamma, mu, theta, view_pixels, view_mask, 500)

         ! mu = x1 + mu - 1
         ! call de_peak(b, w, gamma, mu, theta, item%pixels, item%mask, 100) ! whole-image optim. is still too slow
         ! mu = mu - x1 + 1

         print *, 'Differential Evolution theta angle [rad]:', theta, ', degrees:',&
         & theta*180/3.1415926535897932384626433832795, 'mu:', mu, 'gamma:', gamma

         ! y remains the same, x needs to be adjusted
         x = x1 + int(nint(mu)) - 1

         x = max(1, x)
         x = min(item%naxes(1), x)

         block
            integer :: len

            len = max(item%naxes(1), item%naxes(2))

            !$omp parallel default(shared) private(x1,x2,y1,y2) num_threads(2)
            !$omp single nowait
            !$omp task
            ! the X-axis
            x1 = x - len
            y1 = y

            x2 = x + len
            y2 = y

            if (allocated(xspec)) deallocate (xspec)
            if (allocated(xmask)) deallocate (xmask)
            !call trace_hds_spectrum(real(x1), real(y1), real(x2), real(y2), real(x), real(y),&
            !& 4*len, -theta, item%pixels, item%mask, xspec, xmask)
            call rotate_hds_image_spectrum_x(item%pixels(:, :, 1), item%mask, real(x), real(y), -theta, gamma, xspec, xmask)
            !$omp end task
            !$omp end single

            !$omp single nowait
            !$omp task
            ! the Y-axis
            x1 = x
            y1 = y - len

            x2 = x
            y2 = y + len

            if (allocated(yspec)) deallocate (yspec)
            if (allocated(ymask)) deallocate (ymask)
            !call trace_hds_spectrum(real(x1), real(y1), real(x2), real(y2), real(x), real(y),&
            !& 4*len, -theta, item%pixels, item%mask, yspec, ymask)
            call rotate_hds_image_spectrum_y(item%pixels(:, :, 1), item%mask, real(x), real(y), -theta, gamma, yspec, ymask)
            !$omp end task
            !$omp end single
            !$omp end parallel
         end block
      end if

      if (req%image) then
         precision = ZFP_HIGH_PRECISION
      else
         precision = ZFP_MEDIUM_PRECISION
      end if

      ! end the timer
      call system_clock(finish_t)
      elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

      call write_ws_hds_spectra(req%session, req%seq_id, req%timestamp, elapsed,&
      &c_loc(xspec), c_loc(xmask), size(xspec),&
      &c_loc(yspec), c_loc(ymask), size(yspec), x, y, theta, precision)

      print *, 'realtime_hds_spectrum elapsed time:', elapsed, '[ms]'

   end subroutine realtime_hds_spectrum_request

   subroutine realtime_viewport_request(item, req)
      use omp_lib
      implicit none

      type(dataset), pointer :: item
      type(image_spectrum_request_f), pointer :: req

      ! timing
      real(8) :: t1, t2 ! OpenMP TIME
      real(c_float) :: elapsed

      integer :: x1, x2, y1, y2, plane, max_planes, i
      integer :: dimx, dimy, native_size, viewport_size
      real :: scale
      integer(c_int) :: precision

      type(resize_task_t), target :: pixels_task(4)
      type(c_ptr) :: task_pid(4)
      integer(kind=c_int) :: rc, task_rc(4)

      real(kind=c_float), allocatable, target :: pixels(:, :, :), view_pixels(:, :, :)
      logical(kind=c_bool), allocatable, target :: mask(:, :), view_mask(:, :)

      type(C_PTR) :: json

      ! start the timer
      t1 = omp_get_wtime()

      if ((.not. allocated(item%pixels)) .or. (.not. allocated(item%mask))) return

      plane = req%plane

      ! check if the plane is within the bounds
      if ((plane .lt. 1) .or. (plane .gt. size(item%pixels, 3))) return

      ! obtain max_planes from the third dimension of item%pixels
      max_planes = size(item%pixels, 3)
      print *, 'realtime_viewport_request: max_planes = ', max_planes

      ! obtain viewport dimensions (even going beyond the dims of pixels&mask)
      dimx = abs(req%x2 - req%x1) + 1
      dimy = abs(req%y2 - req%y1) + 1

      ! memory allocation
      allocate (pixels(req%x1:req%x2, req%y1:req%y2, 1:max_planes))
      allocate (mask(req%x1:req%x2, req%y1:req%y2))

      ! clear the viewport
      pixels = 0.0
      mask = .false.

      ! trim the source dimensions
      x1 = max(1, req%x1)
      y1 = max(1, req%y1)
      x2 = min(item%naxes(1), req%x2)
      y2 = min(item%naxes(2), req%y2)

      ! only copy valid parts from within item%pixels&item%mask
      pixels(x1:x2, y1:y2, 1:max_planes) = item%pixels(x1:x2, y1:y2, 1:max_planes)
      mask(x1:x2, y1:y2) = item%mask(x1:x2, y1:y2)

      select case (req%quality)
       case (low)
         precision = ZFP_LOW_PRECISION
       case (high)
         precision = ZFP_HIGH_PRECISION
       case default
         precision = ZFP_MEDIUM_PRECISION
      end select

      native_size = dimx*dimy
      viewport_size = req%width*req%height
      scale = real(req%width)/real(dimx)

      print *, 'native:', native_size, 'viewport:', viewport_size, 'scale:', scale

      if (native_size .gt. viewport_size) then
         ! downsize the pixels/mask from {dimx,dimy} to {req%width,req%height}

         allocate (view_pixels(req%width, req%height, max_planes))
         allocate (view_mask(req%width, req%height))

         do i = 1, max_planes
            pixels_task(i)%pSrc = c_loc(pixels(:, :, i))
            pixels_task(i)%srcWidth = dimx
            pixels_task(i)%srcHeight = dimy

            pixels_task(i)%pDest = c_loc(view_pixels(:, :, i))
            pixels_task(i)%dstWidth = req%width
            pixels_task(i)%dstHeight = req%height

            if (scale .gt. 0.2) then
               pixels_task(i)%numLobes = 3
            else
               pixels_task(i)%numLobes = 0
            end if

            ! launch a pthread to resize pixels
            task_pid(i) = my_pthread_create(start_routine=c_funloc(launch_resize_task),&
            & arg=c_loc(pixels_task(i)), rc=task_rc(i))
         end do

         call resizeNearest(c_loc(mask), dimx, dimy, c_loc(view_mask), req%width, req%height)
         ! call resizeMask(mask, dimx, dimy, view_mask, req%width, req%height)

         ! join thread(s)
         do i = 1, max_planes
            rc = my_pthread_join(task_pid(i))
         end do

         json = DownsizeJSONPolarization(item%hdr, item%naxes(1), item%naxes(2), view_pixels, view_mask, req%width, &
         &req%height, req%beam)

         ! end the timer
         t2 = omp_get_wtime()
         elapsed = 1000.0*real(t2 - t1) ! [ms]

         call write_ws_viewport(req%session, req%seq_id, req%timestamp, elapsed,&
         &req%width, req%height, c_loc(view_pixels(:, :, plane)), c_loc(view_mask), precision)
      else
         ! no need for downsizing
         json = DownsizeJSONPolarization(item%hdr, item%naxes(1), item%naxes(2), pixels, mask, dimx, dimy, req%beam)

         ! end the timer
         t2 = omp_get_wtime()
         elapsed = 1000.0*real(t2 - t1) ! [ms]

         call write_ws_viewport(req%session, req%seq_id, req%timestamp, elapsed,&
         &dimx, dimy, c_loc(pixels(:, :, plane)), c_loc(mask), precision)
      end if

      call write_ws_json_polarisation(req%session, req%seq_id, req%timestamp, elapsed, json)

      ! deallocate the memory
      call delete_json(json)

      print *, "handle_viewport_request elapsed time:", elapsed, '[ms]'
   end subroutine realtime_viewport_request

   type(C_PTR) function DownsizeJSONPolarization(hdr, fits_width, fits_height, pixels, mask, width, height, beam)
      implicit none

      character(kind=c_char), dimension(:), intent(in) :: hdr
      real(c_float), dimension(:, :, :), intent(in) :: pixels
      logical(kind=c_bool), dimension(:, :), intent(in) :: mask
      integer, intent(in) :: fits_width, fits_height, width, height
      integer(kind(circle)), intent(in) :: beam

      integer :: xmin, xmax, ymin, ymax, max_planes, i, j, ii, jj
      real :: xr, yr, radius, dx, dy

      integer, parameter :: target = 34;
      integer :: range, count, min_count, total_count

      real :: tmp, tmpA, tmpI, tmpQ, tmpU, tmpV
      real :: intensity, angle, x0, y0, fits_angle
      type(C_PTR) :: json

      ! WCS
      integer :: NKEYRC, RELAX, CTRL, NREJECT, STATUS, IERR, NWCS
      type(C_PTR) :: WCSP

      ! a default return value
      DownsizeJSONPolarization = c_null_ptr

      max_planes = size(pixels, 3)
      if (max_planes .lt. 3) return

      range = max(1, floor(0.5*(real(width) + real(height))/real(target)))
      min_count = nint(0.75*range**2)

      ! print the width X height of the input pixels and mask
      print *, 'DownsizeJSONPolarization: width:', width, 'height:', height, 'range:', range, 'min_count:', min_count

      xmin = lbound(pixels, 1)
      xmax = ubound(pixels, 1)
      ymin = lbound(pixels, 2)
      ymax = ubound(pixels, 2)

      xr = real(xmax + xmin)/2.0
      yr = real(ymax + ymin)/2.0
      radius = min(xr - real(xmin), yr - real(ymin)) - 1.0

      print *, 'DownsizeJSONPolarization: xmin:', xmin, 'xmax:', xmax, 'ymin:', ymin, 'ymax:', ymax,&
      & 'max_planes:', max_planes, 'range:', range, 'min_count:', min_count, 'radius:', radius

      ! WCSLIB
      NKEYRC = (size(hdr) - 1)/80

      RELAX = 2**20 - 1 ! WCSHDR_all
      CTRL = 2
      IERR = 0

      IERR = WCSPIH(hdr, NKEYRC, RELAX, CTRL, NREJECT, NWCS, WCSP)
      print *, 'WCSPIH: ', IERR, NREJECT, NWCS

      IF (IERR .NE. 0) WCSP = c_null_ptr

      fits_angle = get_northern_direction(WCSP, 0.5*real(fits_width), 0.5*real(fits_height))
      print *, 'fits_angle [rad]:', fits_angle

      total_count = 0

      json = begin_json()

      call add_json_integer(json, 'width'//c_null_char, width)
      call add_json_integer(json, 'height'//c_null_char, height)
      call add_json_integer(json, 'range'//c_null_char, range)

      call begin_json_array(json, 'polarisation'//c_null_char)

      ! loop over the pixels and mask
      do j = ymin, ymax, range
         do i = xmin, xmax, range
            ! print *, 'DownsizeJSONPolarization: i:', i, 'j:', j

            intensity = 0.0
            angle = 0.0
            count = 0

            do jj = j, min(j + range - 0, ymax)
               do ii = i, min(i + range - 0, xmax)
                  ! check if the beam shape is a circle
                  if (beam .eq. circle) then
                     dx = real(ii) - xr !+ 0.5*real(range)
                     dy = real(jj) - yr !+ 0.5*real(range)/2

                     if (dx**2 + dy**2 .gt. radius**2) cycle
                  end if

                  if (mask(ii, jj)) then
                     tmpI = pixels(ii, jj, 1)
                     tmpQ = pixels(ii, jj, 2)
                     tmpU = pixels(ii, jj, 3)

                     if (abs(tmpQ) .le. epsilon(tmpQ) .and. abs(tmpU) .le. epsilon(tmpU)) then
                        tmpA = ieee_value(0.0, ieee_quiet_nan)
                     else
                        tmpA = 0.5*atan2(tmpU, tmpQ) ! polarisation angle
                     end if

                     if (max_planes .gt. 3) then
                        tmpV = pixels(ii, jj, 4)

                        if (abs(tmpI) .le. epsilon(tmpI)) then
                           tmp = ieee_value(0.0, ieee_quiet_nan)
                        else
                           tmp = sqrt(tmpQ**2 + tmpU**2 + tmpV**2)/tmpI ! total intensity
                        end if
                     else
                        if (abs(tmpI) .le. epsilon(tmpI)) then
                           tmp = ieee_value(0.0, ieee_quiet_nan)
                        else
                           tmp = sqrt(tmpQ**2 + tmpU**2)/tmpI ! linear intensity
                        end if
                     end if

                     if ((.not. ieee_is_nan(tmpA)) .and. (.not. ieee_is_nan(tmp))) then
                        intensity = intensity + tmp
                        angle = angle + tmpA
                        count = count + 1
                     end if
                  end if
               end do
            end do

            if (count .ge. min_count) then
               intensity = intensity/real(count)
               angle = angle/real(count) + fits_angle

               x0 = real(i) + 0.5*real(range) - xmin ! 0-based indexing
               y0 = real(j) + 0.5*real(range) - ymin ! 0-based indexing

               if (x0 .ge. 0.0 .and. x0 .le. real(width - 1) .and. y0 .ge. 0.0 .and. y0 .le. real(height - 1)) then
                  total_count = total_count + 1
                  call add_json_polarisation_entry(json, x0, y0, intensity, angle)

                  ! print *, 'DownsizeJSONPolarization: x:', x0, 'y:', y0, 'intensity:', intensity, 'angle:', angle
               end if
            end if

         end do
      end do

      call end_json_array(json, total_count)
      call end_json(json)

      DownsizeJSONPolarization = json

      STATUS = WCSVFREE(NWCS, WCSP)

      print *, 'DownsizeJSONPolarization: total_count:', total_count

   end function DownsizeJSONPolarization

   subroutine DownsizePolarization(pixels, mask, width, height, pol_xmin, pol_ymin, pol_xmax, pol_ymax,&
   & pol_target, pol_intensity, pol_angle)
      implicit none

      real(c_float), dimension(:, :, :), intent(in), contiguous, target :: pixels
      logical(kind=c_bool), dimension(:, :), intent(in), contiguous, target :: mask
      integer, intent(in) :: width, height
      integer, intent(in) :: pol_xmin, pol_ymin, pol_xmax, pol_ymax, pol_target
      real(kind=c_float), dimension(:, :), allocatable, intent(out) :: pol_intensity, pol_angle

      integer :: xmin, xmax, ymin, ymax, dimx, dimy
      integer :: max_threads, max_planes, i, j, ii, jj

      integer :: range, count, min_count, total_count
      real :: range_x, range_y

      real :: tmp, tmpA, tmpI, tmpQ, tmpU, tmpV
      real :: intensity, angle
      integer :: x0, y0

      max_planes = size(pixels, 3)
      if (max_planes .lt. 3) return

      xmin = max(lbound(pixels, 1), pol_xmin)
      xmax = min(ubound(pixels, 1), pol_xmax)
      ymin = max(lbound(pixels, 2), pol_ymin)
      ymax = min(ubound(pixels, 2), pol_ymax)

      print *, 'DownsizePolarization: xmin:', xmin, 'xmax:', xmax, 'ymin:', ymin, 'ymax:', ymax, 'max_planes:', max_planes

      dimx = abs(xmax - xmin) + 1
      dimy = abs(ymax - ymin) + 1

      range_x = real(dimx)/real(pol_target)
      range_y = real(dimy)/real(pol_target)

      range = max(1, floor(max(range_x, range_y)))
      min_count = nint(0.75*range**2)

      ! print the width X height of the input pixels and mask
      print *, 'DownsizePolarization: width:', width, 'height:', height, 'dimx:', dimx, 'dimy:', dimy,&
      & 'range:', range, 'min_count:', min_count

      ! allocate the output arrays
      allocate (pol_intensity(1 + (xmax - xmin)/range, 1 + (ymax - ymin)/range))
      allocate (pol_angle(1 + (xmax - xmin)/range, 1 + (ymax - ymin)/range))

      ! clear the output arrays
      pol_intensity = 0.0
      pol_angle = 0.0

      ! re-set the counter
      total_count = 0

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! loop over the pixels and mask
      !$omp PARALLEL DEFAULT(SHARED) SHARED(pol_intensity, pol_angle, min_count, range)&
      !$omp& SHARED(pixels, mask) PRIVATE(i, j, tmp, tmpA, tmpI, tmpQ, tmpU, tmpV)&
      !$omp& PRIVATE(x0, y0, intensity, angle, count, ii, jj)&
      !$omp& REDUCTION(+:total_count)&
      !$omp& NUM_THREADS (max_threads)
      !$omp DO
      do j = ymin, ymax, range
         do i = xmin, xmax, range
            ! print *, 'DownsizePolarization: i:', i, 'j:', j, 'range:', range, 'xmax:', xmax, 'ymax:', ymax

            intensity = 0.0
            angle = 0.0
            count = 0

            do jj = j, min(j + range - 0, ymax)
               do ii = i, min(i + range - 0, xmax)
                  if (mask(ii, jj)) then
                     tmpI = pixels(ii, jj, 1)
                     tmpQ = pixels(ii, jj, 2)
                     tmpU = pixels(ii, jj, 3)

                     if (abs(tmpQ) .le. epsilon(tmpQ) .and. abs(tmpU) .le. epsilon(tmpU)) then
                        tmpA = ieee_value(0.0, ieee_quiet_nan)
                     else
                        tmpA = 0.5*atan2(tmpU, tmpQ) ! polarisation angle
                     end if

                     if (max_planes .gt. 3) then
                        tmpV = pixels(ii, jj, 4)

                        if (abs(tmpI) .le. epsilon(tmpI)) then
                           tmp = ieee_value(0.0, ieee_quiet_nan)
                        else
                           tmp = sqrt(tmpQ**2 + tmpU**2 + tmpV**2)/tmpI ! total intensity
                        end if
                     else
                        if (abs(tmpI) .le. epsilon(tmpI)) then
                           tmp = ieee_value(0.0, ieee_quiet_nan)
                        else
                           tmp = sqrt(tmpQ**2 + tmpU**2)/tmpI ! linear intensity
                        end if
                     end if

                     if ((.not. ieee_is_nan(tmpA)) .and. (.not. ieee_is_nan(tmp))) then
                        intensity = intensity + tmp
                        angle = angle + tmpA
                        count = count + 1
                     end if
                  end if
               end do
            end do

            if (count .ge. min_count) then
               intensity = intensity/real(count)
               angle = angle/real(count)

               ! at first 0-based indexing, remove the offset and the step, then make i and j 1-based array indices
               x0 = 1 + (i - xmin)/range
               y0 = 1 + (j - ymin)/range

               ! fill-in the output arrays
               if (x0 .ge. 1 .and. x0 .le. size(pol_intensity, 1) .and. y0 .ge. 1 .and. y0 .le. size(pol_intensity, 2)) then
                  pol_intensity(x0, y0) = intensity
                  pol_angle(x0, y0) = angle

                  total_count = total_count + 1
                  ! print *, 'DownsizePolarization: x:', x0, 'y:', y0, 'intensity:', intensity, 'angle:', angle
               end if
            end if

         end do
      end do
      !$omp END DO
      !$omp END PARALLEL

      print *, 'DownsizePolarization: total_count:', total_count, 'max_threads:', max_threads

   end subroutine DownsizePolarization

   subroutine PreallocatePolarization(width, height, pol_xmin, pol_ymin, pol_xmax, pol_ymax,&
   & pol_target, pol_intensity, pol_angle, xmin, xmax, ymin, ymax, range)
      implicit none

      integer, intent(in) :: width, height
      integer, intent(in) :: pol_xmin, pol_ymin, pol_xmax, pol_ymax, pol_target
      real(kind=c_float), dimension(:, :), allocatable, intent(out) :: pol_intensity, pol_angle
      integer, intent(out) :: xmin, xmax, ymin, ymax, range

      integer :: dimx, dimy
      real :: range_x, range_y

      xmin = max(1, pol_xmin)
      ymin = max(1, pol_ymin)
      xmax = min(width, pol_xmax)
      ymax = min(height, pol_ymax)

      print *, 'PreallocatePolarization: xmin:', xmin, 'xmax:', xmax, 'ymin:', ymin, 'ymax:', ymax

      dimx = abs(xmax - xmin) + 1
      dimy = abs(ymax - ymin) + 1

      range_x = real(dimx)/real(pol_target)
      range_y = real(dimy)/real(pol_target)

      range = max(1, floor(max(range_x, range_y)))

      print *, 'PreallocatePolarization: dimx:', dimx, 'dimy:', dimy, 'range:', range

      ! allocate the output arrays
      allocate (pol_intensity(1 + (xmax - xmin)/range, 1 + (ymax - ymin)/range))
      allocate (pol_angle(1 + (xmax - xmin)/range, 1 + (ymax - ymin)/range))

      ! clear the output arrays
      pol_intensity = 0.0
      pol_angle = 0.0

   end subroutine PreallocatePolarization

   subroutine DownsizePolarizationSIMD(hdr, fits_width, fits_height, pixels, mask, width, height, pol_xmin, &
   &pol_ymin, pol_xmax, pol_ymax, pol_target, pol_intensity, pol_angle)
      use omp_lib
      implicit none

      character(kind=c_char), dimension(:), intent(in) :: hdr
      real(c_float), dimension(:, :, :), intent(in), contiguous, target :: pixels
      logical(kind=c_bool), dimension(:, :), intent(in), contiguous, target :: mask
      integer, intent(in) :: fits_width, fits_height, width, height
      integer, intent(in) :: pol_xmin, pol_ymin, pol_xmax, pol_ymax, pol_target
      real(kind=c_float), dimension(:, :), allocatable, intent(out) :: pol_intensity, pol_angle

      integer :: xmin, xmax, ymin, ymax
      integer :: max_threads, max_planes, i, j, ii, jj, tid

      integer :: range, min_count, total_count

      real :: intensity, angle, fits_angle
      integer :: x0, y0

      ! WCS
      integer :: NKEYRC, RELAX, CTRL, NREJECT, STATUS, IERR, NWCS
      type(C_PTR) :: WCSP

      ! SPMD C interface
      real(kind=c_float), target :: res(2)
      integer(kind=c_int) :: c_count, c_offset, c_stride

      max_planes = size(pixels, 3)
      if (max_planes .lt. 3) return

      call PreallocatePolarization(width, height, pol_xmin, pol_ymin, pol_xmax, pol_ymax,&
      & pol_target, pol_intensity, pol_angle, xmin, xmax, ymin, ymax, range)

      min_count = nint(0.75*range**2)

      print *, 'DownsizePolarizationSIMD: xmin:', xmin, 'xmax:', xmax, 'ymin:', ymin, 'ymax:', ymax, 'max_planes:', max_planes,&
      & 'range:', range, 'min_count:', min_count

      c_stride = width
      c_offset = width*height
      print *, 'DownsizePolarizationSIMD: c_stride:', c_stride, 'c_offset:', c_offset

      ! re-set the counter
      total_count = 0

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! WCSLIB
      NKEYRC = (size(hdr) - 1)/80

      RELAX = 2**20 - 1 ! WCSHDR_all
      CTRL = 2
      IERR = 0

      IERR = WCSPIH(hdr, NKEYRC, RELAX, CTRL, NREJECT, NWCS, WCSP)
      print *, 'WCSPIH: ', IERR, NREJECT, NWCS

      IF (IERR .NE. 0) WCSP = c_null_ptr

      fits_angle = get_northern_direction(WCSP, 0.5*real(fits_width), 0.5*real(fits_height))
      print *, 'fits_angle [rad]:', fits_angle

      ! loop over the pixels and mask
      !$omp PARALLEL DEFAULT(SHARED) SHARED(pol_intensity, pol_angle, min_count, range)&
      !$omp& SHARED(pixels, mask, fits_angle) PRIVATE(i, j)&
      !$omp& PRIVATE(x0, y0, intensity, angle, c_count, res)&
      !$omp& REDUCTION(+:total_count)&
      !$omp& NUM_THREADS (max_threads)
      !$omp DO
      do j = ymin, ymax, range
         do i = xmin, xmax, range
            ! print *, 'DownsizePolarizationSIMD: i:', i, 'j:', j, 'range:', range, 'xmax:', xmax, 'ymax:', ymax

            ! SPMD C
            if (max_planes .gt. 3) then
               c_count = polarisation_simd_4(c_loc(pixels), c_loc(mask), c_offset, c_stride, range,&
               & i - 1, j - 1, xmax - 1, ymax - 1, c_loc(res))
            else
               c_count = polarisation_simd_3(c_loc(pixels), c_loc(mask), c_offset, c_stride, range,&
               & i - 1, j - 1, xmax - 1, ymax - 1, c_loc(res))
            end if

            if (c_count .ge. min_count) then
               intensity = res(1)
               angle = res(2)

               ! at first 0-based indexing, remove the offset and the step, then make i and j 1-based array indices
               x0 = 1 + (i - xmin)/range
               y0 = 1 + (j - ymin)/range

               ! fill-in the output arrays
               if (x0 .ge. 1 .and. x0 .le. size(pol_intensity, 1) .and. y0 .ge. 1 .and. y0 .le. size(pol_intensity, 2)) then
                  ! get a current OpenMP thread (starting from 0 as in C)
                  tid = 1 + OMP_GET_THREAD_NUM()

                  pol_intensity(x0, y0) = intensity
                  pol_angle(x0, y0) = angle + fits_angle

                  total_count = total_count + 1
                  ! print *, 'DownsizePolarizationSIMD: x:', x0, 'y:', y0, 'intensity:', intensity, 'angle:', angle
               end if
            end if

         end do
      end do
      !$omp END DO
      !$omp END PARALLEL

      STATUS = WCSVFREE(NWCS, WCSP)

      print *, 'DownsizePolarizationSIMD: total_count:', total_count, 'max_threads:', max_threads

   end subroutine DownsizePolarizationSIMD

   function get_northern_direction(wcsp, x, y) result(angle)
      implicit none

      type(c_ptr), intent(inout) :: wcsp
      real(kind=c_float), intent(in) :: x, y

      ! define a constant for pi
      real, parameter :: pi = 3.14159265358979323846

      real(kind=c_double), parameter :: deg2rad = 0.0174532925199432957692369076848861271344287188854172545609719144017d0
      real(kind=c_double), parameter :: rad2deg = 57.2957795130823208767981548141051703324054724665643215491602438614d0

      ! define a stopping accuracy
      real, parameter :: accuracy = 0.5*deg2rad ! degrees in radians

      real :: angle, angle1, angle2
      real(kind=c_double) :: ra0, dec0, ra1, dec1
      real :: delta, delta1, delta2

      ! check if wcsp is associated (not null), otherwise return the default angle
      if (.not. c_associated(wcsp)) then
         print *, 'get_northern_direction: wcsp is not associated, returning the default +90 degrees'
         angle = 90*deg2rad
         return
      end if

      call pix2sky(wcsp, x, y, ra0, dec0)

      ! print *, 'get_northern_direction: x=', x, ' y=', y, ' ra0:', ra0, ' dec0:', dec0

      angle1 = 0*deg2rad
      angle2 = 180*deg2rad

      ! get the initial delta1 and delta2
      call pix2sky(wcsp, x + cos(angle1), y + sin(angle1), ra1, dec1)
      delta1 = ra1 - ra0
      ! print *, 'get_northern_direction: angle1:', angle1, ' delta1:', delta1

      call pix2sky(wcsp, x + cos(angle2), y + sin(angle2), ra1, dec1)
      delta2 = ra1 - ra0
      ! print *, 'get_northern_direction: angle2:', angle2, ' delta2:', delta2

      ! verify that the signs differ, if not return the mid-point
      if (sign(1.0, delta1) .eq. sign(1.0, delta2)) then
         print *, 'get_northern_direction: angles do not differ in sign, returning the default +90 degrees'
         angle = 90*deg2rad
         return
      end if

      ! bisect the angle between angle1 and angle2, seeking the change in sign in delta
      do while (abs(angle2 - angle1) > accuracy)
         angle = 0.5*(angle1 + angle2)

         call pix2sky(wcsp, x + cos(angle), y + sin(angle), ra1, dec1)
         delta = ra1 - ra0
         ! print *, 'bisect: angle:', angle * rad2deg, ' delta:', delta

         if (sign(1.0, delta1) .eq. sign(1.0, delta)) then
            angle1 = angle
         else
            angle2 = angle
         end if
      end do

      angle = 0.5*(angle1 + angle2)
      ! print *, 'bisect: angle:', angle * rad2deg

   end function get_northern_direction

   recursive subroutine viewport_request(user) BIND(C, name='viewport_request')
      use omp_lib
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(image_spectrum_request_f), pointer :: req

      integer :: first, last, length

      integer :: max_threads, frame, tid, plane, no_planes, max_planes, k
      integer(kind=8) :: npixels
      integer(c_int) :: x1, x2, y1, y2, width, height, average
      real(c_float) :: cx, cy, r, r2
      integer :: start_x, start_y, end_x, end_y
      real(c_float) :: spec
      real(kind=8) :: cdelt3

      real(kind=c_float), allocatable, target :: thread_pixels(:, :, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :)
      logical :: valid

      ! OpenMP thread-local variables
      real(c_float) :: thread_sumP(4), thread_sumN(4)
      integer(c_int64_t) :: thread_countP(4), thread_countN(4)

      ! output variables
      real(kind=c_float), allocatable, target :: pixels(:, :)
      logical(kind=c_bool), allocatable, target :: mask(:)
      real(kind=c_float), dimension(:, :), allocatable, target :: spectrum

      integer :: dimx, dimy
      integer(kind=c_size_t) :: written

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) then
         call close_pipe(req%fd)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      else
         call c_f_pointer(req%ptr, item)
      end if

      print *, 'viewport_request for ', item%datasetid,&
      &', dx:', req%dx, ', image:', req%image, ', quality:', req%quality, ', x1:', req%x1, &
      &', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2, ', plane:', req%plane, ', width:', req%width, &
      &', height', req%height, ', beam:', req%beam, ', intensity:', req%intensity,&
      &', frame_start:', req%frame_start, ', frame_end:', req%frame_end, ', ref_freq:', &
         req%ref_freq, ', seq_id:', req%seq_id, ', timestamp:', req%timestamp, ', fd:', req%fd, &
      &', median:', req%median

      if (req%fd .eq. -1) then
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! only applicable to FITS data cubes
      if (.not. allocated(item%compressed)) then
         call close_pipe(req%fd)
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! get max_planes
      max_planes = size(item%compressed, 2)

      ! decide on the number of planes for the spectrum
      if (.not. req%image) then
         no_planes = 1
      else
         if (req%plane .eq. 0) then
            no_planes = max_planes
         else
            no_planes = 1
         end if
      end if

      plane = max(req%plane, 1)
      plane = min(plane, max_planes)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1

      ! obtain viewport dimensions (even going beyond the dims of pixels&mask)
      dimx = abs(req%x2 - req%x1) + 1
      dimy = abs(req%y2 - req%y1) + 1
      npixels = int(dimx, kind=8)*int(dimy, kind=8)

      ! sanity checks
      x1 = max(1, req%x1)
      y1 = max(1, req%y1)
      x2 = min(item%naxes(1), req%x2)
      y2 = min(item%naxes(2), req%y2)

      ! calculate the centre and squared radius
      cx = 0.5*abs(x1 + x2)
      cy = 0.5*abs(y1 + y2)
      ! r = 0.5*min(abs(x2 - x1), abs(y2 - y1))
      r = min(abs(cx - x1), abs(cy - y1)) + 1
      r2 = r*r

      if (req%intensity .eq. mean) then
         average = 1
      else
         average = 0
      end if

      width = item%naxes(1)
      height = item%naxes(2)

      ! real-time data decompression
      start_x = 1 + (x1 - 1)/DIM
      start_y = 1 + (y1 - 1)/DIM

      end_x = 1 + (x2 - 1)/DIM
      end_y = 1 + (y2 - 1)/DIM

      ! allocate and zero-out the spectrum
      allocate (spectrum(first:last, no_planes))
      spectrum = 0.0

      call get_cdelt3(item, cdelt3)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! do we need the viewport too?
      if (req%image) then
         allocate (pixels(npixels, max_planes))
         allocate (mask(npixels))

         pixels = 0.0
         mask = .false.

         allocate (thread_pixels(npixels, max_planes, max_threads))
         allocate (thread_mask(npixels, max_threads))

         thread_pixels = 0.0
         thread_mask = .false.
      end if

      valid = .false.

      thread_sumP = 0.0
      thread_countP = 0
      thread_sumN = 0.0
      thread_countN = 0

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, spectrum)&
      !$omp& SHARED(thread_pixels, thread_mask) PRIVATE(tid, frame, k, spec)&
      !$omp& REDUCTION(.or.:valid)&
      !$omp& REDUCTION(+:thread_sumP,thread_countP)&
      !$omp& REDUCTION(+:thread_sumN,thread_countN)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last

         ! skip frames for which there is no data on this node
         if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

         ! there is at least one frame with data
         valid = .true.

         ! get a current OpenMP thread (starting from 0 as in C)
         tid = 1 + OMP_GET_THREAD_NUM()

         if (.not. req%image) then
            if (req%beam .eq. square) then
               spectrum(frame, 1) = viewport_spectrum_rect(c_loc(item%compressed(frame, plane)%ptr),&
               &width, height, item%frame_min(frame, plane), item%frame_max(frame, plane),&
               &x1 - 1, x2 - 1, y1 - 1, y2 - 1, average, cdelt3)
            end if

            if (req%beam .eq. circle) then
               spectrum(frame, 1) = viewport_spectrum_circle(c_loc(item%compressed(frame, plane)%ptr),&
               &width, height, item%frame_min(frame, plane), item%frame_max(frame, plane), &
               &x1 - 1, x2 - 1, y1 - 1, y2 - 1, cx - 1, cy - 1, r2, average, cdelt3)
            end if
         else
            do k = 1, max_planes
               spec = 0.0

               if (req%beam .eq. square) then
                  spec = viewport_image_spectrum_rect(c_loc(item%compressed(frame, k)%ptr),&
                  &width, height, item%frame_min(frame, k), item%frame_max(frame, k),&
                  &c_loc(thread_pixels(:, k, tid)), c_loc(thread_mask(:, tid)), dimx, &
                  &x1 - 1, x2 - 1, y1 - 1, y2 - 1, x1 - req%x1, y1 - req%y1, average, cdelt3, req%median(k),&
                  &thread_sumP(k), thread_countP(k), thread_sumN(k), thread_countN(k))
               end if

               if (req%beam .eq. circle) then
                  spec = viewport_image_spectrum_circle(c_loc(item%compressed(frame, k)%ptr),&
                  &width, height, item%frame_min(frame, k), item%frame_max(frame, k), c_loc(thread_pixels(:, k, tid)),&
                  & c_loc(thread_mask(:, tid)), dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1, &
                  &x1 - req%x1, y1 - req%y1, cx - 1, cy - 1, r2, average, cdelt3)
               end if

               ! switch between a single and all-planes full-spectrum mode
               if (no_planes .eq. 1) then
                  if (k .eq. plane) spectrum(frame, 1) = spec
               else
                  spectrum(frame, k) = spec
               end if
            end do
         end if

      end do
      !$omp END DO
      !$omp END PARALLEL

      ! interleave transmitting data via a network with array reductions
      if (valid) then
         ! send spectrum
         written = chunked_write(req%fd, c_loc(spectrum), sizeof(spectrum))

         if (req%image) then
            ! reduce the pixels locally
            do tid = 1, max_threads
               pixels(:, :) = pixels(:, :) + thread_pixels(:, :, tid)
            end do

            ! send pixels
            written = chunked_write(req%fd, c_loc(pixels), sizeof(pixels))

            ! reduce the mask locally
            do tid = 1, max_threads
               mask(:) = mask(:) .or. thread_mask(:, tid)
            end do

            ! send mask
            written = chunked_write(req%fd, c_loc(mask), sizeof(mask))

            ! send partial statistics
            print *, 'writing partial statistics:', thread_sumP, thread_countP, thread_sumN, thread_countN
            call write_partial_statistics(req%fd, thread_sumP, thread_countP, thread_sumN, thread_countN)
         end if
      end if

      ! close the connection, release pointers
      call close_pipe(req%fd)
      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory
      return

   end subroutine viewport_request

   recursive subroutine moment_request(user) BIND(C, name='moment_request')
      use omp_lib
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(image_moment_request_f), pointer :: req

      integer :: first, last, length
      integer :: max_threads, frame, tid
      integer(kind=8) :: npixels
      integer(c_int) :: x1, x2, y1, y2, width, height
      real(kind=c_double) :: freq, vel

      real(kind=c_double), allocatable, target :: thread_I(:, :), thread_Iv(:, :), thread_Iv2(:, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :)

      integer :: dimx, dimy
      integer(kind=c_size_t) :: written

      ! output variables
      real(kind=c_double), allocatable, target :: pixels_I(:), pixels_Iv(:), pixels_Iv2(:)
      logical(kind=c_bool), allocatable, target :: mask(:)

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) then
         call close_pipe(req%fd)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      else
         call c_f_pointer(req%ptr, item)
      end if

      print *, 'moment_request for ', item%datasetid,&
      &', x1:', req%x1, ', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2, ', intensity:', req%intensity,&
      & ', frame_start:', req%frame_start, ', frame_end:', req%frame_end, ', ref_freq:', &
      &req%ref_freq, ', deltaV:', req%deltaV, ', rest:', req%rest, ', fd:', req%fd

      if (req%fd .eq. -1) then
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! only applicable to FITS data cubes
      if (.not. allocated(item%compressed)) then
         call close_pipe(req%fd)
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1
      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3)

      width = item%naxes(1)
      height = item%naxes(2)

      ! obtain viewport dimensions (even going beyond the dims of pixels&mask)
      dimx = abs(req%x2 - req%x1) + 1
      dimy = abs(req%y2 - req%y1) + 1
      npixels = int(dimx, kind=8)*int(dimy, kind=8)

      ! sanity checks
      x1 = max(1, req%x1)
      y1 = max(1, req%y1)
      x2 = min(width, req%x2)
      y2 = min(height, req%y2)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      allocate (mask(npixels))
      mask = .false.

      ! common to all higher moments
      allocate (pixels_I(npixels))

      ! allocate thread-local buffers common for all higher moments
      allocate (thread_I(npixels, max_threads))
      allocate (thread_mask(npixels, max_threads))

      if (req%intensity .ne. maximum) then
         pixels_I = 0.0
         thread_I = 0.0
      else
         pixels_I = -1.0E30
         thread_I = -1.0E30
      end if

      thread_mask = .false.

      ! velocity / dispersion
      if (req%intensity .eq. velocity .or. req%intensity .eq. dispersion) then
         allocate (pixels_Iv(npixels))
         allocate (thread_Iv(npixels, max_threads))

         pixels_Iv = 0.0
         thread_Iv = 0.0
      end if

      ! dispersion
      if (req%intensity .eq. dispersion) then
         allocate (pixels_Iv2(npixels))
         allocate (thread_Iv2(npixels, max_threads))

         pixels_Iv2 = 0.0
         thread_Iv2 = 0.0
      end if

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, req)&
      !$omp& SHARED(thread_I, thread_Iv, thread_Iv2, thread_mask)&
      !$omp& PRIVATE(tid, frame, freq, vel)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last
         ! skip frames for which there is no data on this node
         if (.not. associated(item%compressed(frame, 1)%ptr)) cycle

         ! get a current OpenMP thread (starting from 0 as in C)
         tid = 1 + OMP_GET_THREAD_NUM()

         if (req%intensity .ne. maximum) then
            ! calculate the velocity for this frame
            call get_frame2freq_vel(item, frame, req%ref_freq, req%deltaV, req%rest, freq, vel)
            ! print *, "thread:", tid, "channel:", frame, "f [GHz]: ", freq, "v [km/s]:", vel
         end if

         ! the 1st moment
         if (req%intensity .eq. velocity) then
            call viewport_moment_map_1_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, item%frame_min(frame, 1), &
            & item%frame_max(frame, 1), c_loc(thread_I(:, tid)), c_loc(thread_Iv(:, tid)), c_loc(thread_mask(:, tid)), dimx, &
            & x1 - 1, x2 - 1, y1 - 1, y2 - 1, x1 - req%x1, y1 - req%y1, vel)
         end if

         ! the 2nd moment
         if (req%intensity .eq. dispersion) then
            call viewport_moment_map_2_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, item%frame_min(frame, 1), &
            & item%frame_max(frame, 1), c_loc(thread_I(:, tid)), c_loc(thread_Iv(:, tid)), c_loc(thread_Iv2(:, tid)),&
            & c_loc(thread_mask(:, tid)), dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1, x1 - req%x1, y1 - req%y1, vel)
         end if

         ! the 8th moment (maximum)
         if (req%intensity .eq. maximum) then
            call viewport_moment_map_8_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, item%frame_min(frame, 1), &
            & item%frame_max(frame, 1), c_loc(thread_I(:, tid)), c_loc(thread_mask(:, tid)),&
            & dimx, x1 - 1, x2 - 1, y1 - 1, y2 - 1, x1 - req%x1, y1 - req%y1)
         end if
      end do
      !$omp END DO
      !$omp END PARALLEL

      ! reduce the thread-local buffers
      ! interleave transmitting data via a network with array reductions
      if (req%intensity .eq. velocity) then
         do tid = 1, max_threads
            pixels_I(:) = pixels_I(:) + thread_I(:, tid)
         end do

         ! send pixels_I
         written = chunked_write(req%fd, c_loc(pixels_I), sizeof(pixels_I))

         do tid = 1, max_threads
            pixels_Iv(:) = pixels_Iv(:) + thread_Iv(:, tid)
         end do

         ! send pixels_Iv
         written = chunked_write(req%fd, c_loc(pixels_Iv), sizeof(pixels_Iv))
      end if

      ! the 2nd moment (dispersion) --> the current implementation is not numerically stable, but it is fast and works for most cases
      if (req%intensity .eq. dispersion) then
         do tid = 1, max_threads
            pixels_I(:) = pixels_I(:) + thread_I(:, tid)
         end do

         ! send pixels_I
         written = chunked_write(req%fd, c_loc(pixels_I), sizeof(pixels_I))

         do tid = 1, max_threads
            pixels_Iv(:) = pixels_Iv(:) + thread_Iv(:, tid)
         end do

         ! send pixels_Iv
         written = chunked_write(req%fd, c_loc(pixels_Iv), sizeof(pixels_Iv))

         do tid = 1, max_threads
            pixels_Iv2(:) = pixels_Iv2(:) + thread_Iv2(:, tid)
         end do

         ! send pixels_Iv2
         written = chunked_write(req%fd, c_loc(pixels_Iv2), sizeof(pixels_Iv2))
      end if

      if (req%intensity .eq. maximum) then
         do tid = 1, max_threads
            ! use a maximum operator
            pixels_I(:) = max(pixels_I(:), thread_I(:, tid))
         end do

         ! send pixels_I
         written = chunked_write(req%fd, c_loc(pixels_I), sizeof(pixels_I))
      end if

      ! reduce the common mask
      do tid = 1, max_threads
         mask(:) = mask(:) .or. thread_mask(:, tid)
      end do

      ! send mask
      written = chunked_write(req%fd, c_loc(mask), sizeof(mask))

      ! close the connection, release pointers
      call close_pipe(req%fd)
      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory
      return

   end subroutine moment_request

   recursive subroutine cluster_pv_request(user) BIND(C, name='cluster_pv_request')
      use omp_lib
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(cluster_pv_request_f), pointer :: req

      integer(c_int) :: x1, x2, y1, y2
      integer :: frame, plane, first, last, length, npoints, max_threads, max_planes
      real :: dx, dy, t, dt

      integer :: prev_x, prev_y, cur_x, cur_y
      integer, dimension(2) :: pos, prev_pos
      real(kind=8) :: cdelt3

      ! a decompression cache
      real(kind=4), allocatable :: x(:, :, :)

      ! the maximum exponent
      integer :: max_exp

      real(kind=c_float), allocatable, target :: pv(:, :)
      integer(kind=c_size_t) :: array_size, written

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) then
         call close_pipe(req%fd)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      else
         call c_f_pointer(req%ptr, item)
      end if

      print *, 'cluster P-V diagram for ', item%datasetid,&
      &', x1:', req%x1, ', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2,&
      &', first:', req%first, ', last:', req%last, ', npoints:', req%npoints, ', fd:', req%fd

      if (.not. allocated(item%compressed)) then
         if (req%fd .ne. -1) call close_pipe(req%fd)
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! get max_planes
      max_planes = size(item%compressed, 2)

      plane = max(req%plane, 1)
      plane = min(plane, max_planes)

      first = req%first
      last = req%last
      length = last - first + 1

      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3), 'plane:', plane

      call get_cdelt3(item, cdelt3)

      ! allocate the decompression cache
      allocate (x(1:DIM, 1:DIM, first:last))

      ! there will be at least one point
      ! allocate the pv array using an appropriate astronomical orientation convention
      allocate (pv(req%npoints, first:last))
      pv = 0.0

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! sanity checks
      x1 = max(min(req%x1, item%naxes(1)), 1)
      y1 = max(min(req%y1, item%naxes(2)), 1)
      x2 = max(min(req%x2, item%naxes(1)), 1)
      y2 = max(min(req%y2, item%naxes(2)), 1)

      print *, 'x1:', x1, 'y1:', y1, 'x2:', x2, 'y2:', y2

      dx = abs(x2 - x1) + 1
      dy = abs(y2 - y1) + 1
      dt = 1.0/sqrt(dx**2 + dy**2)/100.0 ! sample the line with a fine granularity

      print *, 'dx:', dx, 'dy:', dy, 'dt:', dt

      ! walk through the points along the line
      npoints = 0
      t = 1.0 ! the cluster version starts at the end of the line
      prev_x = 0
      prev_y = 0
      prev_pos = 0

      do while (t .ge. 0.0)
         pos = line(t, x1, y1, x2, y2)

         if (.not. all(pos .eq. prev_pos)) then
            prev_pos = pos
            npoints = npoints + 1
            ! print *, 'npoints', npoints, 'pos:', pos

            if (npoints .gt. req%npoints) exit ! we have more than enough points

            cur_x = 1 + (pos(1) - 1)/DIM
            cur_y = 1 + (pos(2) - 1)/DIM

            if (cur_x .ne. prev_x .or. cur_y .ne. prev_y) then
               ! print *, '[cluster_] decompressing a fixed block @ cur_x:', cur_x, 'cur_y:', cur_y
               prev_x = cur_x
               prev_y = cur_y

               ! decompress fixed blocks in parallel
               !$omp PARALLEL DEFAULT(SHARED) SHARED(item)&
               !$omp& PRIVATE(frame, max_exp)&
               !$omp& NUM_THREADS(max_threads)
               !$omp DO
               do frame = first, last
                  ! skip frames for which there is no data on this node
                  if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

                  max_exp = int(item%compressed(frame, plane)%ptr(cur_x, cur_y)%common_exp)
                  x(1:DIM, 1:DIM, frame) = dequantize(item%compressed(frame, plane)%ptr(cur_x, cur_y)%mantissa,&
                  & max_exp, significant_bits)
               end do
               !$omp END DO
               !$omp END PARALLEL
            end if

            ! get the spectrum for each frame
            do frame = first, last
               ! skip frames for which there is no data on this node
               if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

               ! this faster implementation uses a decompression cache
               pv(npoints, frame) = real(x(pos(1) - (cur_x - 1)*DIM, pos(2) - (cur_y - 1)*DIM, frame)*cdelt3, kind=4)
            end do
         end if

         t = t - dt ! reversed line traversing order (from 1 to 0)
      end do

      if (npoints .ne. req%npoints) then
         print *, 'NPOINTS MISMATCH!!! npoints:', npoints, 'req%npoints:', req%npoints
      end if

      ! free the decompression cache
      deallocate (x)

      if (req%fd .ne. -1) then
         ! send the P-V diagram via a Unix pipe
         array_size = int(sizeof(pv), kind=c_size_t)
         written = chunked_write(req%fd, c_loc(pv), array_size)

         call close_pipe(req%fd)
         req%fd = -1
      end if

      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      return
   end subroutine cluster_pv_request

   recursive subroutine download_request(user) BIND(C, name='download_request')
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(download_request_f), pointer :: req

      integer :: first, last, length
      integer :: x1, x2, y1, y2, tmp

      character(len=256) :: filter
      logical :: full_download

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) then
         call close_pipe(req%fd)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      else
         call c_f_pointer(req%ptr, item)
      end if

      if (req%fd .eq. -1) then
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      full_download = .false.

      ! reset the filter
      filter = ''

      if ((req%x1 .eq. -1) .or. (req%x2 .eq. -1) .or. (req%y1 .eq. -1) .or. (req%y2 .eq. -1)) then
         full_download = .true.
      end if

      if (.not. full_download) then

         ! get the range of the cube planes
         call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

         length = last - first + 1

         print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3)

         ! impose ordering: x1, x2 = x2, x1
         if (req%x2 < req%x1) then
            tmp = req%x1
            req%x1 = req%x2
            req%x2 = tmp
         end if

         ! impose ordering: y1, y2 = y2, y1
         if (req%y2 < req%y1) then
            tmp = req%y1
            req%y1 = req%y2
            req%y2 = tmp
         end if

         ! sanity checks
         x1 = max(1, req%x1)
         y1 = max(1, req%y1)
         x2 = min(item%naxes(1), req%x2)
         y2 = min(item%naxes(2), req%y2)

         ! create a FITSIO region filter
         write (filter, 10) "[", x1, ":", x2, ",", y1, ":", y2, ",", first, ":", last, "]"
         print *, item%uri//trim(filter)

      end if

      ! stream the FITS file from C, using a special FITSIO filter to select a sub-region
      call download_response(req%fd, item%uri//trim(filter)//c_null_char)

      ! close the connection, release pointers
      ! the pipe (or a FILE stream associated with it) will be closed in C
      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory
      return

10    format(a, i0, a, i0, a, i0, a, i0, a, i0, a, i0, a)

   end subroutine download_request

   ! calculate global dmad, dmadN, dmadP based on the all-data median
   recursive subroutine global_statistics(arg) BIND(C)
      use, intrinsic :: ISO_C_BINDING
      implicit none

      type(c_ptr), intent(in), value :: arg   ! a pointer to the FORTRAN FITS dataset

      type(dataset), pointer :: item

      type(mad_req_t), target :: req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      real(c_float) :: sumP(4), sumN(4)
      integer(c_int64_t) :: countP(4), countN(4)

      integer :: i

      if (.not. c_associated(arg)) return
      call c_f_pointer(arg, item)

      print *, 'calculating "all-data" global statistics'

      req%datasetid = c_loc(item%datasetid)
      req%len = size(item%datasetid)
      req%dmedian = item%dmedian
      req%sumP = 0.0
      req%countP = 0
      req%sumN = 0.0
      req%countN = 0
      req%first = 1
      req%last = item%naxes(3)

      ! launch a pthread
      pid = my_pthread_create(start_routine=c_funloc(fetch_global_statistics), arg=c_loc(req), rc=rc)

      ! calculate global statistics locally
      call calculate_global_statistics(item, item%dmedian, sumP, countP, sumN, countN, req%first, req%last)

      ! join a thread
      rc = my_pthread_join(pid)

      print *, "cluster statistics... sumP", req%sumP, ", countP", req%countP, ", sumN", req%sumN, ", countN", req%countN

      ! merge the responses from the cluster
      sumP = sumP + req%sumP
      countP = countP + req%countP

      sumN = sumN + req%sumN
      countN = countN + req%countN

      print *, "final statistics... sumP", sumP, ", countP", countP, ", sumN", sumN, ", countN", countN

      do i = 1, 4
         if (countP(i) + countN(i) .gt. 0) item%dmad(i) = (sumP(i) + sumN(i))/real(countP(i) + countN(i))

         if (countP(i) .gt. 0) then
            item%dmadP(i) = sumP(i)/real(countP(i))
         else
            item%dmadP(i) = item%dmad(i)
         end if

         if (countN(i) .gt. 0) then
            item%dmadN(i) = sumN(i)/real(countN(i))
         else
            item%dmadN(i) = item%dmad(i)
         end if
      end do

      call set_video_status(item, .true.)

      call print_dataset(item)

   end subroutine global_statistics

   ! the frame, plane and dimensions come from the client (or from another cluster node)
   logical function is_video_request_valid(item, frame, plane, width, height, downsize) result(valid)
      implicit none

      type(dataset), pointer, intent(in) :: item
      integer(kind=c_int), intent(in) :: frame, plane, width, height
      logical(kind=c_bool), intent(in) :: downsize

      valid = .false.

      if (.not. allocated(item%compressed)) return

      if (frame .lt. 1 .or. frame .gt. size(item%compressed, 1)) return
      if (plane .lt. 1 .or. plane .gt. size(item%compressed, 2)) return
      if (width .lt. 1 .or. height .lt. 1) return

      ! without downsizing the whole image is written directly to the output buffer
      if (.not. downsize .and. (width .ne. item%naxes(1) .or. height .ne. item%naxes(2))) return

      valid = .true.
   end function is_video_request_valid

   recursive subroutine video_request(user) BIND(C, name='video_request')
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(video_req_f), pointer :: req

      type(video_tone_mapping) :: tone
      integer(kind=1), allocatable, target :: pixels(:, :), mask(:, :)
      integer :: i
      integer(kind=c_size_t) :: written
      character(kind=c_char), pointer :: flux(:)

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) return
      call c_f_pointer(req%ptr, item)

      if (.not. c_associated(req%flux)) return
      call c_f_pointer(req%flux, flux, [req%len])

      if (.not. is_video_request_valid(item, req%frame, req%plane, req%width, req%height, req%downsize)) goto 6000
      if (.not. associated(item%compressed(req%frame, req%plane)%ptr)) goto 6000
      ! OK, we've got the frame in question

      ! set the video tone mapping
      allocate (character(len=req%len)::tone%flux)

      do i = 1, req%len
         tone%flux(i:i) = flux(i)
      end do

      tone%dmin = req%dmin
      tone%dmax = req%dmax
      tone%dmedian = req%dmedian
      tone%black = req%black
      tone%white = req%white
      tone%sensitivity = req%sensitivity
      tone%slope = tone%slope

      ! always allocate the pixels
      allocate (pixels(req%width, req%height))

      if (req%mask) then
         ! allocate the optional mask
         allocate (mask(req%width, req%height))
         call get_video_frame(item, req%frame, req%plane, req%fill, tone, pixels, mask,&
         & req%width, req%height, req%downsize)
      else
         call get_composite_video_frame(item, req%frame, req%plane, req%fill, tone, pixels,&
         & req%width, req%height, req%downsize, 1)
      end if

      if (req%fd .ne. -1) then
         ! always send pixels
         written = chunked_write(req%fd, c_loc(pixels), sizeof(pixels))

         if (req%mask) then
            ! send the optional mask
            written = chunked_write(req%fd, c_loc(mask), sizeof(mask))
         end if
      end if

      ! clean up
6000  nullify (item)
      if (req%fd .ne. -1) call close_pipe(req%fd)
      call free(req%flux)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

   end subroutine video_request

   recursive subroutine video_request_simd(user) BIND(C, name='video_request_simd')
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(video_request_f), pointer :: req

      type(video_fetch_f), allocatable, target :: fetch_req
      type(video_response_f), pointer :: resp => null()
      type(polarisation_request_f), pointer :: pol_req => null()
      type(c_ptr) :: pid, pol_pid
      integer(kind=c_int) :: rc, pol_rc

      type(video_tone_mapping) :: tone
      integer(kind=1), pointer, contiguous :: pixels(:, :), mask(:, :)
      integer :: i
      integer(kind=c_size_t) :: written
      character(kind=c_char), pointer :: flux(:)

      real, parameter :: u = 7.5

      ! timing
      integer(8) :: start_t, finish_t, crate, cmax
      real(c_float) :: elapsed

      ! start the timer
      call system_clock(count=start_t, count_rate=crate, count_max=cmax)

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) then
         call release_session(req%session) ! video thread counter
         call release_session(req%session) ! polarisation thread counter
         return
      else
         call c_f_pointer(req%ptr, item)
      end if

      if (.not. c_associated(req%flux)) then
         call release_session(req%session) ! video thread counter
         call release_session(req%session) ! polarisation thread counter
         return
      else
         call c_f_pointer(req%flux, flux, [req%len])
      end if

      ! print *, 'video_request_simd for ', item%datasetid, '; keyframe:', req%keyframe, 'frame:', &
      ! &req%frame, 'fill:', req%fill, 'fd:', req%fd

      if (.not. is_video_request_valid(item, req%frame, req%plane, req%width, req%height, req%downsize)) then
         call release_session(req%session) ! video thread counter
         goto 5000
      end if

      if (item%is_stokes .and. size(item%compressed, 2) .gt. 1) then
         ! allocate & prepare the polarisation request structure for a POSIX thread
         allocate (pol_req)

         pol_req%item => item
         pol_req%keyframe = req%keyframe
         pol_req%frame = req%frame
         pol_req%pol_xmin = req%pol_xmin
         pol_req%pol_xmax = req%pol_xmax
         pol_req%pol_ymin = req%pol_ymin
         pol_req%pol_ymax = req%pol_ymax
         pol_req%pol_target = req%pol_target
         pol_req%session = req%session
         pol_req%seq_id = req%seq_id
         pol_req%timestamp = req%timestamp

         ! start the timer
         pol_req%t1 = omp_get_wtime()

         ! launch a polarisation pthread
         pol_pid = my_pthread_create(start_routine=c_funloc(polarisation_request_simd), arg=c_loc(pol_req), rc=pol_rc)
      end if

      ! set the video tone mapping
      allocate (character(len=req%len)::tone%flux)

      do i = 1, req%len
         tone%flux(i:i) = flux(i)
      end do

      tone%dmin = req%dmin
      tone%dmax = req%dmax
      tone%dmedian = req%dmedian
      tone%black = max(req%dmin, req%dmedian - u*req%dmadN)
      tone%white = min(req%dmax, req%dmedian + u*req%dmadP)
      tone%sensitivity = 1.0/(tone%white - tone%black)
      tone%slope = tone%sensitivity

      ! allocate the pixels/mask
      allocate (pixels(req%width, req%height))
      allocate (mask(req%width, req%height))

      ! if a frame has not been found it needs to be fetched from the cluster
      if (.not. associated(item%compressed(req%frame, req%plane)%ptr)) then
         allocate (fetch_req)

         fetch_req%datasetid = c_loc(item%datasetid)
         fetch_req%len = size(item%datasetid)

         fetch_req%keyframe = req%keyframe
         fetch_req%frame = req%frame
         fetch_req%plane = req%plane
         fetch_req%fill = req%fill

         fetch_req%flux = req%flux
         fetch_req%dmin = tone%dmin
         fetch_req%dmax = tone%dmax
         fetch_req%dmedian = tone%dmedian
         fetch_req%sensitivity = tone%sensitivity
         fetch_req%slope = tone%slope
         fetch_req%white = tone%white
         fetch_req%black = tone%black

         fetch_req%width = req%width
         fetch_req%height = req%height
         fetch_req%downsize = req%downsize

         fetch_req%pixels = c_loc(pixels)
         fetch_req%mask = c_loc(mask)
         fetch_req%valid = .false.

         ! launch a pthread
         pid = my_pthread_create(start_routine=c_funloc(fetch_video_frame), arg=c_loc(fetch_req), rc=rc)

         ! join a thread
         rc = my_pthread_join(pid)

         ! skip invalid frames (not found on other cluster nodes)
         if (.not. fetch_req%valid) then
            call release_session(req%session) ! video thread counter
            goto 5000
         end if
      else
         call get_video_frame(item, req%frame, req%plane, req%fill, tone, pixels, mask, req%width, req%height, req%downsize)
      end if

      ! end the timer
      call system_clock(finish_t)
      elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

      ! allocate & prepare the response structure for a POSIX thread
      allocate (resp)

      resp%session = req%session
      resp%seq_id = req%seq_id
      resp%timestamp = req%timestamp
      resp%elapsed = elapsed
      resp%pixels => pixels
      resp%mask => mask

      rc = my_pthread_create_detached(start_routine=c_funloc(send_ws_video), arg=c_loc(resp))

      ! examine the rc
      if (rc .ne. 0) then
         print *, 'my_pthread_create_detached failed with rc:', rc

         deallocate (resp)

         call write_ws_video(req%session, req%seq_id, req%timestamp, elapsed, c_loc(pixels), c_loc(mask))

         ! they are pointers now, either a new thread deallocates them or the main thread
         deallocate (pixels)
         deallocate (mask)

         call release_session(req%session) ! decrement the session reference counter
      end if

      ! join a polarisation thread
      if (item%is_stokes .and. size(item%compressed, 2) .gt. 1) then
         pol_rc = my_pthread_join(pol_pid)
         if (pol_rc .ne. 0) print *, 'my_pthread_join failed with pol_rc:', pol_rc

         ! deallocate the memory
         deallocate (pol_req)
      end if

5000  call release_session(req%session) ! decrement the polarisation session reference counter too
      nullify (item)
      nullify (flux)
      call free(req%flux)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      ! print *, 'video_request elapsed time:', elapsed, '[ms]' ! ifort

   end subroutine video_request_simd

   recursive subroutine send_ws_video(arg) BIND(C)
      use, intrinsic :: iso_c_binding
      implicit none

      type(c_ptr), intent(in), value :: arg
      type(video_response_f), pointer :: resp

      if (.not. c_associated(arg)) return
      call c_f_pointer(arg, resp)

      call write_ws_video(resp%session, resp%seq_id, resp%timestamp, resp%elapsed, c_loc(resp%pixels), c_loc(resp%mask))

      ! deallocate the pixels/mask
      deallocate (resp%pixels)
      deallocate (resp%mask)

      call release_session(resp%session) ! decrement the session reference counter

      deallocate (resp)

   end subroutine send_ws_video

   recursive subroutine polarisation_request(user) BIND(C, name='polarisation_request')
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(polarisation_req_f), pointer :: req

      real(kind=c_float), allocatable, target :: pixels(:, :, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :, :), mask(:, :)
      real(kind=c_float), dimension(:, :), allocatable, target :: intensity, angle

      integer(kind=c_int) :: x1, x2, y1, y2, dimx, dimy, width, height
      integer :: k, max_planes, max_threads
      integer :: xmin, xmax, ymin, ymax, range

      real(kind=c_float) :: spectrum ! the actual value will be ignored, it's not needed for polarisation
      real(kind=8) :: cdelt3
      real(kind=c_float) :: dmedian, sumP, sumN ! unneeded
      integer(c_int64_t) :: countP, countN ! unneeded

      integer(kind=c_size_t) :: written

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) return
      call c_f_pointer(req%ptr, item)

      if (.not. allocated(item%compressed)) goto 10000

      max_planes = size(item%compressed, 2)

      ! the frame comes from another cluster node
      if (req%frame .lt. 1 .or. req%frame .gt. size(item%compressed, 1)) goto 10000
      if (.not. associated(item%compressed(req%frame, max_planes)%ptr)) goto 10000
      ! OK, we've got the frame in question

      ! set the viewport to the whole image
      x1 = 1
      y1 = 1
      x2 = item%naxes(1)
      y2 = item%naxes(2)

      dimx = abs(x2 - x1) + 1
      dimy = abs(y2 - y1) + 1

      width = item%naxes(1)
      height = item%naxes(2)

      call get_cdelt3(item, cdelt3)
      ! set dmedian to IEEE NaN to signal no need to do statistics
      dmedian = ieee_value(0.0, ieee_quiet_nan)

      ! allocate the pixels and masks
      allocate (pixels(dimx, dimy, max_planes))
      allocate (thread_mask(dimx, dimy, max_planes))
      allocate (mask(dimx, dimy))

      pixels = 0.0
      thread_mask = .false.
      mask = .false.

      ! an OpenMP parallel region
      !$omp PARALLEL DEFAULT(SHARED) SHARED(req, pixels, thread_mask, dmedian)&
      !$omp& PRIVATE(k, spectrum, sumP, countP, sumN, countN)
      !$omp DO
      do k = 1, max_planes
         ! print *, 'tid:', 1 + OMP_GET_THREAD_NUM(), '; plane:', k
         ! skip frames for which there is no data on this node
         if (.not. associated(item%compressed(req%frame, k)%ptr)) cycle

         ! the image is square (rectangular)
         spectrum = viewport_image_spectrum_rect(c_loc(item%compressed(req%frame, k)%ptr),&
         &width, height, item%frame_min(req%frame, k), item%frame_max(req%frame, k),&
         &c_loc(pixels(:, :, k)), c_loc(thread_mask(:, :, k)), dimx, &
         &x1 - 1, x2 - 1, y1 - 1, y2 - 1, 0, 0, 0, cdelt3,&
         &dmedian, sumP, countP, sumN, countN)

         ! reduce the mask here in a critical section
         !$omp critical
         mask(:, :) = mask(:, :) .or. thread_mask(:, :, k)
         !$omp end critical
      end do
      !$omp END DO
      !$omp END PARALLEL

      call DownsizePolarizationSIMD(item%hdr, item%naxes(1), item%naxes(2), pixels, mask, dimx, dimy, req%pol_xmin,&
      &req%pol_ymin, req%pol_xmax, req%pol_ymax, req%pol_target, intensity, angle)

      if (req%fd .ne. -1) then
         if (allocated(intensity) .and. allocated(angle)) then
            ! send the intensity and angle arrays via a Unix pipe
            written = chunked_write(req%fd, c_loc(intensity), sizeof(intensity))
            written = chunked_write(req%fd, c_loc(angle), sizeof(angle))
         end if
      end if

      ! clean up
10000 nullify (item)
      if (req%fd .ne. -1) call close_pipe(req%fd)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

   end subroutine polarisation_request

   recursive subroutine polarisation_request_simd(arg) BIND(C)
      use omp_lib
      use, intrinsic :: iso_c_binding
      implicit none

      type(c_ptr), intent(in), value :: arg
      type(polarisation_request_f), pointer :: req

      real(kind=c_float), allocatable, target :: pixels(:, :, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :, :), mask(:, :)
      real(kind=c_float), dimension(:, :), allocatable, target :: intensity, angle

      integer(kind=c_int) :: x1, x2, y1, y2, dimx, dimy, width, height, precision
      integer :: k, max_planes, max_threads
      integer :: xmin, xmax, ymin, ymax, range

      type(polarisation_fetch_f), allocatable, target :: fetch_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      real(kind=c_float) :: spectrum ! the actual value will be ignored, it's not needed for polarisation
      real(kind=8) :: cdelt3
      real(kind=c_float) :: dmedian, sumP, sumN ! unneeded
      integer(c_int64_t) :: countP, countN ! unneeded

      real(kind=8) :: t2
      real(kind=c_float) :: elapsed

      if (.not. c_associated(arg)) return
      call c_f_pointer(arg, req)

      print *, 'polarisation_request_simd::', req%item%datasetid, ' frame:', req%frame, &
      & 'xmin:', req%pol_xmin, 'ymin:', req%pol_ymin, 'xmax:', req%pol_xmax, 'ymax:', req%pol_ymax, 'target:', req%pol_target

      max_planes = size(req%item%compressed, 2)

      ! set the viewport to the whole image
      x1 = 1
      y1 = 1
      x2 = req%item%naxes(1)
      y2 = req%item%naxes(2)

      dimx = abs(x2 - x1) + 1
      dimy = abs(y2 - y1) + 1

      width = req%item%naxes(1)
      height = req%item%naxes(2)

      ! if a frame has not been found it needs to be fetched from the cluster
      if (.not. associated(req%item%compressed(req%frame, max_planes)%ptr)) then
         allocate (fetch_req)

         call PreallocatePolarization(dimx, dimy, req%pol_xmin, req%pol_ymin, req%pol_xmax, req%pol_ymax,&
         & req%pol_target, intensity, angle, xmin, xmax, ymin, ymax, range)

         fetch_req%datasetid = c_loc(req%item%datasetid)
         fetch_req%len = size(req%item%datasetid)
         fetch_req%frame = req%frame
         fetch_req%pol_xmin = req%pol_xmin
         fetch_req%pol_xmax = req%pol_xmax
         fetch_req%pol_ymin = req%pol_ymin
         fetch_req%pol_ymax = req%pol_ymax
         fetch_req%pol_target = req%pol_target

         fetch_req%width = size(intensity, 1)
         fetch_req%height = size(intensity, 2)
         fetch_req%intensity = c_loc(intensity)
         fetch_req%angle = c_loc(angle)

         ! launch a pthread
         pid = my_pthread_create(start_routine=c_funloc(fetch_polarisation), arg=c_loc(fetch_req), rc=rc)

         ! join a thread
         rc = my_pthread_join(pid)
      else
         call get_cdelt3(req%item, cdelt3)
         ! set dmedian to IEEE NaN to signal no need to do statistics
         dmedian = ieee_value(0.0, ieee_quiet_nan)

         ! allocate the pixels and masks
         allocate (pixels(dimx, dimy, max_planes))
         allocate (thread_mask(dimx, dimy, max_planes))
         allocate (mask(dimx, dimy))

         pixels = 0.0
         thread_mask = .false.
         mask = .false.

         ! an OpenMP parallel region
         !$omp PARALLEL DEFAULT(SHARED) SHARED(req, pixels, thread_mask, dmedian)&
         !$omp& PRIVATE(k, spectrum, sumP, countP, sumN, countN)
         !$omp DO
         do k = 1, max_planes
            ! print *, 'tid:', 1 + OMP_GET_THREAD_NUM(), '; plane:', k
            ! skip frames for which there is no data on this node
            if (.not. associated(req%item%compressed(req%frame, k)%ptr)) cycle

            ! the image is square (rectangular)
            spectrum = viewport_image_spectrum_rect(c_loc(req%item%compressed(req%frame, k)%ptr),&
            &width, height, req%item%frame_min(req%frame, k), req%item%frame_max(req%frame, k),&
            &c_loc(pixels(:, :, k)), c_loc(thread_mask(:, :, k)), dimx, &
            &x1 - 1, x2 - 1, y1 - 1, y2 - 1, 0, 0, 0, cdelt3,&
            &dmedian, sumP, countP, sumN, countN)

            ! reduce the mask here in a critical section
            !$omp critical
            mask(:, :) = mask(:, :) .or. thread_mask(:, :, k)
            !$omp end critical
         end do
         !$omp END DO
         !$omp END PARALLEL

         call DownsizePolarizationSIMD(req%item%hdr, req%item%naxes(1), req%item%naxes(2), pixels, mask, dimx, dimy, &
         &req%pol_xmin, req%pol_ymin, req%pol_xmax, req%pol_ymax, req%pol_target, intensity, angle)
      end if

      ! end the timer
      t2 = omp_get_wtime()
      elapsed = 1000.0*real(t2 - req%t1) ! [ms]

      ! perhaps we should be creating a new WebSocket send thread here
      !call write_ws_json_polarisation(req%session, req%seq_id, req%timestamp, elapsed, json)
      print *, 'polarisation_request_simd elapsed time:', elapsed, '[ms]'

      ! set the ZFP compression precision
      if (req%keyframe) then
         precision = ZFP_MEDIUM_PRECISION
      else
         precision = ZFP_LOW_PRECISION
      end if

      if (allocated(intensity) .and. allocated(angle)) then
         call write_ws_polarisation(req%session, req%seq_id, req%timestamp, elapsed,&
         & size(intensity, 1), size(intensity, 2), req%pol_target, c_loc(intensity), c_loc(angle), precision)
      else
         print *, 'polarisation_request_simd: intensity and / or angle is not allocated!'
      end if

      ! end the timer
      t2 = omp_get_wtime()
      elapsed = 1000.0*real(t2 - req%t1) ! [ms]

      print *, 'polarisation_request_simd completion elapsed time:', elapsed, '[ms]'

   end subroutine polarisation_request_simd

   recursive subroutine composite_video_request_simd(user) BIND(C, name='composite_video_request_simd')
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      real, parameter :: u = 7.5

      type(composite_video_request_f), pointer :: req
      type(composite_video_response_f), pointer :: resp => null()
      integer(kind=c_int) :: resp_rc
      character(kind=c_char), pointer :: flux(:)

      ! RGB channels
      integer(kind=1), pointer, contiguous :: pixels(:, :, :) ! (width, height, va_count)
      integer :: tid ! loop counter
      integer(kind=c_size_t) :: written

      ! timing
      integer(8) :: start_t, finish_t, crate, cmax
      real(c_float) :: elapsed

      ! start the timer
      call system_clock(count=start_t, count_rate=crate, count_max=cmax)

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%flux)) then
         call release_session(req%session) ! decrement the session reference counter
         return
      else
         call c_f_pointer(req%flux, flux, [req%len])
      end if

      ! ifort
      ! print *, 'composite_video_request_simd; keyframe:', req%keyframe, 'fill:', req%fill, 'va_count:',&
      ! &req%va_count, 'fd:', req%fd

      if (req%va_count .le. 0) then
         call release_session(req%session) ! decrement the session reference counter
         goto 9000
      end if

      ! allocate the composite pixels
      allocate (pixels(req%width, req%height, req%va_count))

      ! loop over the va_count
      !$omp PARALLEL DEFAULT(SHARED) SHARED(req, pixels)&
      !$omp& PRIVATE(tid)
      !$omp DO
      do tid = 1, req%va_count
         block
            type(dataset), pointer :: item
            type(video_tone_mapping) :: tone
            integer :: i

            type(video_fetch_f), allocatable, target :: fetch_req
            type(c_ptr) :: pid
            integer(kind=c_int) :: rc

            if (.not. c_associated(req%ptr(tid))) cycle
            call c_f_pointer(req%ptr(tid), item)

            if (.not. is_video_request_valid(item, req%frame(tid), req%plane(tid), req%width, req%height,&
            & req%downsize)) then
               pixels(:, :, tid) = int(req%fill, kind=1)
               nullify (item)
               cycle
            end if

            ! set the video tone mapping
            allocate (character(len=req%len)::tone%flux)

            do i = 1, req%len
               tone%flux(i:i) = flux(i)
            end do

            tone%dmin = req%dmin(tid)
            tone%dmax = req%dmax(tid)
            tone%dmedian = req%dmedian(tid)
            tone%black = max(req%dmin(tid), req%dmedian(tid) - u*req%dmadN(tid))
            tone%white = min(req%dmax(tid), req%dmedian(tid) + u*req%dmadP(tid))
            tone%sensitivity = 1.0/(tone%white - tone%black)
            tone%slope = tone%sensitivity

            ! ifort
            ! print *, 'composite_video_request_simd [', item%datasetid, ']::frame:', req%frame(tid), &
            ! & ' plane:', req%plane(tid), ' dmin:', tone%dmin, ' dmax:', tone%dmax, ' dmedian:', tone%dmedian, &
            ! & ' black:', tone%black, ' white:', tone%white

            ! if a frame has not been found it needs to be fetched from the cluster
            if (.not. associated(item%compressed(req%frame(tid), req%plane(tid))%ptr)) then
               allocate (fetch_req)

               fetch_req%datasetid = c_loc(item%datasetid)
               fetch_req%len = size(item%datasetid)

               fetch_req%keyframe = req%keyframe
               fetch_req%frame = req%frame(tid)
               fetch_req%fill = req%fill

               fetch_req%flux = req%flux
               fetch_req%dmin = tone%dmin
               fetch_req%dmax = tone%dmax
               fetch_req%dmedian = tone%dmedian
               fetch_req%sensitivity = tone%sensitivity
               fetch_req%slope = tone%slope
               fetch_req%white = tone%white
               fetch_req%black = tone%black

               fetch_req%width = req%width
               fetch_req%height = req%height
               fetch_req%downsize = req%downsize

               fetch_req%pixels = c_loc(pixels(:, :, tid))
               fetch_req%mask = c_null_ptr
               fetch_req%valid = .false.

               ! launch a pthread
               pid = my_pthread_create(start_routine=c_funloc(fetch_video_frame), arg=c_loc(fetch_req), rc=rc)

               ! join a thread
               rc = my_pthread_join(pid)

               ! skip invalid frames (not found on other cluster nodes)
               if (.not. fetch_req%valid) then
                  pixels(:, :, tid) = int(req%fill, kind=1)
               end if
            else
               call get_composite_video_frame(item, req%frame(tid), req%plane(tid), req%fill, tone, pixels(:, :, tid),&
               &req%width, req%height, req%downsize, req%va_count)
            end if

            nullify (item)
         end block
      end do
      !$omp END DO
      !$omp END PARALLEL

      ! end the timer
      call system_clock(finish_t)
      elapsed = 1000.0*real(finish_t - start_t)/real(crate) ! [ms]

      ! allocate & prepare the response structure for a POSIX thread
      allocate (resp)

      resp%session = req%session
      resp%seq_id = req%seq_id
      resp%timestamp = req%timestamp
      resp%elapsed = elapsed
      resp%pixels => pixels

      resp_rc = my_pthread_create_detached(start_routine=c_funloc(send_ws_composite_video), arg=c_loc(resp))

      ! examine the response rc
      if (resp_rc .ne. 0) then
         print *, 'my_pthread_create_detached failed with rc:', resp_rc

         deallocate (resp)

         call write_ws_composite_video(req%session, req%seq_id, req%timestamp, elapsed, c_loc(pixels), sizeof(pixels))

         ! <pixels> is a pointer now, either a new thread deallocates it or the main thread
         deallocate (pixels)

         call release_session(req%session) ! decrement the session reference counter
      end if

9000  nullify (flux)
      call free(req%flux)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      ! print *, 'composite_video_request_simd elapsed time:', elapsed, '[ms]' ! ifort

   end subroutine composite_video_request_simd

   recursive subroutine send_ws_composite_video(arg) BIND(C)
      use, intrinsic :: iso_c_binding
      implicit none

      type(c_ptr), intent(in), value :: arg
      type(composite_video_response_f), pointer :: resp

      if (.not. c_associated(arg)) return
      call c_f_pointer(arg, resp)

      call write_ws_composite_video(resp%session, resp%seq_id, resp%timestamp, resp%elapsed,&
      & c_loc(resp%pixels), sizeof(resp%pixels))

      ! deallocate the pixels
      deallocate (resp%pixels)

      call release_session(resp%session) ! decrement the session reference counter

      deallocate (resp)

   end subroutine send_ws_composite_video

   subroutine fill_global_statistics(ptr, dmin, dmax, dmedian, dmadN, dmadP) BIND(C, name='fill_global_statistics')
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: ptr
      real(kind=c_float), intent(out) :: dmin(4), dmax(4), dmedian(4), dmadN(4), dmadP(4)

      type(dataset), pointer :: item

      if (get_video_status(ptr) .ne. 1) return

      call c_f_pointer(ptr, item)

      dmin = item%dmin
      dmax = item%dmax
      dmedian = item%dmedian
      dmadN = item%dmadN
      dmadP = item%dmadP

      return
   end subroutine fill_global_statistics

   subroutine get_video_frame(item, frame, plane, fill, tone, dst_pixels, dst_mask, dst_width, dst_height, downsize)
      use, intrinsic :: iso_c_binding
      implicit none

      type(dataset), intent(in), pointer :: item
      type(video_tone_mapping), intent(in) :: tone
      integer, intent(in) :: frame, plane, fill, dst_width, dst_height
      logical(kind=c_bool) :: downsize
      integer(kind=1), intent(out), target :: dst_pixels(dst_width, dst_height)
      integer(kind=1), intent(out), target :: dst_mask(dst_width, dst_height)
      ! integer(kind=1), intent(out), pointer :: dst_pixels(:, :)
      ! integer(kind=1), intent(out), pointer :: dst_mask(:, :)

      integer(kind=1), allocatable, target :: pixels(:, :), mask(:, :)
      integer(c_int) :: width, height, cm, start, work_size
      integer :: max_threads, num_threads, tid

      real(kind=c_float) :: lmin, lmax

      width = item%naxes(1)
      height = item%naxes(2)

      ! a blank canvas by default
      ! the initialisation will be done inside SPMD C
      ! dst_pixels = int(fill, kind=1)
      ! dst_mask = 0

      if (downsize) then
         allocate (pixels(width, height))
         allocate (mask(width, height))

         ! the initialisation will be done inside SPMD C
         ! pixels = int(fill, kind=1)
         ! mask = 0

         max_threads = get_max_threads()

         ! by default compressed is dimension(n/DIM, m/DIM)
         cm = height/DIM

         ! but the input dimensions might not be divisible by <DIM>
         if (mod(height, DIM) .ne. 0) cm = cm + 1

         num_threads = max_threads

         ! print *, "max_threads:", max_threads, "cm:", cm

         ! call SIMD on {pixels, mask}
         ! print *, "making a video frame with flux '", tone%flux, "' and downsizing" ! ifort

         if (tone%flux .eq. "linear") then
            ! print *, "calling make_video_frame_fixed_linear_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_linear_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_loc(mask), width, tone%black, tone%slope, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "logistic") then
            ! print *, "calling make_video_frame_fixed_logistic_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_logistic_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_loc(mask), width, tone%dmedian, tone%sensitivity, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "ratio") then
            ! print *, "calling make_video_frame_fixed_ratio_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_ratio_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_loc(mask), width, tone%black, tone%sensitivity, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "square") then
            ! print *, "calling make_video_frame_fixed_square_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_square_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_loc(mask), width, tone%black, tone%sensitivity, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "legacy") then
            lmin = log(0.5)
            lmax = log(1.5)

            ! print *, "calling make_video_frame_fixed_legacy_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_legacy_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_loc(mask), width, tone%dmin, tone%dmax, lmin, lmax, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         ! downsize {pixels, mask} into {dst_pixels, dst_mask}
         !$omp parallel default(shared) num_threads(2)
         !$omp single nowait
         !$omp task
         call resizeNearest(c_loc(pixels), width, height,&
         & c_loc(dst_pixels), dst_width, dst_height)
         !$omp end task
         !$omp end single

         !$omp single nowait
         !$omp task
         call resizeNearest(c_loc(mask), width, height,&
         & c_loc(dst_mask), dst_width, dst_height)
         !$omp end task
         !$omp end single
         !$omp end parallel
      else
         ! call SIMD on {dst_pixels, dst_mask}
         ! print *, "making a video frame with flux '", tone%flux, "'" ! ifort

         if (tone%flux .eq. "linear") then
            ! print *, "calling make_video_frame_fixed_linear"
            call make_video_frame_fixed_linear(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_loc(dst_mask), width, tone%black, tone%slope, fill)
         end if

         if (tone%flux .eq. "logistic") then
            ! print *, "calling make_video_frame_fixed_logistic"
            call make_video_frame_fixed_logistic(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_loc(dst_mask), width, tone%dmedian, tone%sensitivity, fill)
         end if

         if (tone%flux .eq. "ratio") then
            ! print *, "calling make_video_frame_fixed_ratio"
            call make_video_frame_fixed_ratio(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_loc(dst_mask), width, tone%black, tone%sensitivity, fill)
         end if

         if (tone%flux .eq. "square") then
            ! print *, "calling make_video_frame_fixed_square"
            call make_video_frame_fixed_square(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_loc(dst_mask), width, tone%black, tone%sensitivity, fill)
         end if

         if (tone%flux .eq. "legacy") then
            lmin = log(0.5)
            lmax = log(1.5)

            ! print *, "calling make_video_frame_fixed_legacy"
            call make_video_frame_fixed_legacy(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_loc(dst_mask), width, tone%dmin, tone%dmax, lmin, lmax, fill)
         end if
      end if

   end subroutine get_video_frame

   subroutine get_composite_video_frame(item, frame, plane, fill, tone, dst_pixels, dst_width, dst_height, downsize, va_count)
      use, intrinsic :: iso_c_binding
      implicit none

      type(dataset), intent(in), pointer :: item
      type(video_tone_mapping), intent(in) :: tone
      integer, intent(in) :: frame, plane, fill, dst_width, dst_height
      logical(kind=c_bool) :: downsize
      integer, intent(in) :: va_count
      integer(kind=1), intent(out), target :: dst_pixels(dst_width, dst_height)

      integer(kind=1), allocatable, target :: pixels(:, :)
      integer(c_int) :: width, height, cm, start, work_size
      integer :: max_threads, num_threads, tid

      real(kind=c_float) :: lmin, lmax

      width = item%naxes(1)
      height = item%naxes(2)

      ! a blank canvas by default
      ! the initialisation will be done inside SPMD C
      ! dst_pixels = int(fill, kind=1)

      if (downsize) then
         allocate (pixels(width, height))

         ! the initialisation will be done inside SPMD C
         ! pixels = int(fill, kind=1)

         ! reduce the number of threads to avoid oversubscription (all three RGB channels are done in parallel)
         max_threads = max(1, get_max_threads()/va_count)

         ! by default compressed is dimension(n/DIM, m/DIM)
         cm = height/DIM

         ! but the input dimensions might not be divisible by <DIM>
         if (mod(height, DIM) .ne. 0) cm = cm + 1

         num_threads = max_threads

         ! print *, "max_threads:", max_threads, "cm:", cm

         ! call SIMD on pixels
         ! print *, "making a video frame with flux '", tone%flux, "' and downsizing" ! ifort

         if (tone%flux .eq. "linear") then
            ! print *, "calling make_video_frame_fixed_linear_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_linear_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_null_ptr, width, tone%black, tone%slope, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "logistic") then
            ! print *, "calling make_video_frame_fixed_logistic_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_logistic_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_null_ptr, width, tone%dmedian, tone%sensitivity, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "ratio") then
            ! print *, "calling make_video_frame_fixed_ratio_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_ratio_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_null_ptr, width, tone%black, tone%sensitivity, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "square") then
            ! print *, "calling make_video_frame_fixed_square_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_square_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_null_ptr, width, tone%black, tone%sensitivity, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         if (tone%flux .eq. "legacy") then
            lmin = log(0.5)
            lmax = log(1.5)

            ! print *, "calling make_video_frame_fixed_legacy_threaded"
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item, num_threads, cm)&
            !$omp& PRIVATE(tid, work_size, start)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do tid = 1, num_threads
               work_size = cm/num_threads
               start = (tid - 1)*work_size ! C-style array 0-start

               ! handle the last thread
               if (tid .eq. num_threads) work_size = cm - start

               if (work_size .gt. 0) then
                  call make_video_frame_fixed_legacy_threaded(c_loc(item%compressed(frame, plane)%ptr), width, height,&
                  &c_loc(pixels), c_null_ptr, width, tone%dmin, tone%dmax, lmin, lmax, fill, start, work_size)
               end if
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         ! downsize pixels into dst_pixels
         call resizeNearest(c_loc(pixels), width, height,&
         & c_loc(dst_pixels), dst_width, dst_height)
      else
         ! call SIMD on dst_pixels
         ! print *, "making a video frame with flux '", tone%flux, "'" ! ifort

         if (tone%flux .eq. "linear") then
            ! print *, "calling make_video_frame_fixed_linear"
            call make_video_frame_fixed_linear(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_null_ptr, width, tone%black, tone%slope, fill)
         end if

         if (tone%flux .eq. "logistic") then
            ! print *, "calling make_video_frame_fixed_logistic"
            call make_video_frame_fixed_logistic(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_null_ptr, width, tone%dmedian, tone%sensitivity, fill)
         end if

         if (tone%flux .eq. "ratio") then
            ! print *, "calling make_video_frame_fixed_ratio"
            call make_video_frame_fixed_ratio(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_null_ptr, width, tone%black, tone%sensitivity, fill)
         end if

         if (tone%flux .eq. "square") then
            ! print *, "calling make_video_frame_fixed_square"
            call make_video_frame_fixed_square(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_null_ptr, width, tone%black, tone%sensitivity, fill)
         end if

         if (tone%flux .eq. "legacy") then
            lmin = log(0.5)
            lmax = log(1.5)

            ! print *, "calling make_video_frame_fixed_legacy"
            call make_video_frame_fixed_legacy(c_loc(item%compressed(frame, plane)%ptr), width, height,&
            &c_loc(dst_pixels), c_null_ptr, width, tone%dmin, tone%dmax, lmin, lmax, fill)
         end if
      end if

   end subroutine get_composite_video_frame

   ! a parametric line equation
   pure function line(t, x1, y1, x2, y2)
      real, intent(in) :: t
      integer, intent(in) :: x1, y1, x2, y2

      integer, dimension(2) :: line

      ! round the coordinates of points on the line
      line(1) = nint(x1 + t*(x2 - x1))
      line(2) = nint(y1 + t*(y2 - y1))
   end function line

   recursive subroutine ws_pv_request(user) BIND(C, name='ws_pv_request')
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(pv_request_f), pointer :: req
      type(pv_response_f), pointer :: resp => null()

      ! cluster
      type(pv_request_t), target :: cluster_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      integer :: frame, first, last, length, capacity, npoints, i, j, max_threads, plane, max_planes
      real :: dx, dy, dp, t, dt
      integer(c_int) :: x1, x2, y1, y2
      integer :: prev_x, prev_y, cur_x, cur_y
      integer, dimension(2) :: pos, prev_pos
      integer, allocatable :: points(:, :)
      real(kind=8) :: cdelt3

      ! a decompression cache
      real(kind=4), allocatable :: x(:, :, :)

      ! the maximum exponent
      integer :: max_exp

      real(kind=c_float), pointer, contiguous :: pv(:, :) => null()
      real(kind=c_float), allocatable, target :: cluster_pv(:, :)
      integer(kind=8) :: npixels
      real(kind=c_float) :: pmin, pmax, pmean, pstd
      real(kind=8) :: f, v1, v2

      ! image downscaling
      real :: scale
      integer :: img_width, img_height
      real(kind=c_float), pointer :: pixels(:, :) => null()

      ! timing
      real(kind=8) :: t1, t2

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr(1))) return
      call c_f_pointer(req%ptr(1), item)

      ! print *, 'P-V diagram for ', item%datasetid,&
      ! &', x1:', req%x1, ', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2,&
      ! &', width:', req%width, ', height:', req%height, ', frame_start:', req%frame_start,&
      ! & ', frame_end:', req%frame_end, ', ref_freq:', req%ref_freq, ', deltaV:', req%deltaV,&
      ! &', rest:', req%rest, ', timestamp:', req%timestamp, ', fd:', req%fd

      if (.not. allocated(item%compressed)) then
         nullify (item)
         call release_session(req%session) ! decrement the session reference counter
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! get max_planes
      max_planes = size(item%compressed, 2)

      plane = max(req%plane, 1)
      plane = min(plane, max_planes)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1

      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3), 'plane:', plane

      call get_frame2freq_vel(item, first, req%ref_freq, req%deltaV, req%rest, f, v1)
      call get_frame2freq_vel(item, last, req%ref_freq, req%deltaV, req%rest, f, v2)
      print *, 'velocity range: v1:', v1, 'v2:', v2, ' [km/s]'

      call get_cdelt3(item, cdelt3)

      ! allocate the decompression cache
      allocate (x(1:DIM, 1:DIM, first:last))

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! sanity checks
      x1 = max(min(req%x1, item%naxes(1)), 1)
      y1 = max(min(req%y1, item%naxes(2)), 1)
      x2 = max(min(req%x2, item%naxes(1)), 1)
      y2 = max(min(req%y2, item%naxes(2)), 1)

      print *, 'x1:', x1, 'y1:', y1, 'x2:', x2, 'y2:', y2

      dx = abs(x2 - x1) + 1
      dy = abs(y2 - y1) + 1
      dp = sqrt(dx**2 + dy**2)
      dt = 1.0/dp/100.0 ! sample the line with a fine granularity

      print *, 'dx:', dx, 'dy:', dy, 'dp:', dp, 'dt:', dt

      ! over-allocate the points array
      capacity = ceiling(2*dp)
      allocate (points(2, capacity))

      ! first enumerate points along the line
      npoints = 0
      t = 0.0
      prev_pos = 0

      do while (t .le. 1.0)
         pos = line(t, x1, y1, x2, y2)

         if (.not. all(pos .eq. prev_pos)) then
            prev_pos = pos
            npoints = npoints + 1
            points(:, npoints) = pos(:)
            ! print *, 'npoints', npoints, 'pos:', pos
         end if

         t = t + dt

         ! break the loop if capacity is exceeded
         if (npoints .ge. capacity) exit
      end do

      print *, 'npoints:', npoints, 'capacity:', capacity

      ! there will be at least one point
      ! allocate the pv array using an appropriate astronomical orientation convention
      allocate (pv(npoints, first:last))
      pv = 0.0

      ! allocate the cluster pv array
      allocate (cluster_pv(npoints, first:last))
      cluster_pv = 0.0

      ! launch a cluster thread (check if the number of cluster nodes is .gt. 0)
      cluster_req%datasetid = c_loc(item%datasetid)
      cluster_req%len = size(item%datasetid)

      ! inputs
      cluster_req%x1 = x1
      cluster_req%y1 = y1
      cluster_req%x2 = x2
      cluster_req%y2 = y2
      cluster_req%plane = plane
      cluster_req%first = first
      cluster_req%last = last

      ! outputs
      cluster_req%pv = c_loc(cluster_pv)
      cluster_req%npoints = npoints
      cluster_req%valid = .false.

      ! launch a thread
      pid = my_pthread_create(start_routine=c_funloc(fetch_pv_diagram), arg=c_loc(cluster_req), rc=rc)
      ! end of cluster

      ! start the timer
      t1 = omp_get_wtime()

      prev_x = 0
      prev_y = 0

      ! start with a head node
      i = 0

      ! traverse the array backwards for better cache locality
      do j = npoints, 1, -1
         i = i + 1
         pos(:) = points(:, j)
         ! print *, 'i', i, 'pos:', pos

         if (i .gt. npoints) exit

         cur_x = 1 + (pos(1) - 1)/DIM
         cur_y = 1 + (pos(2) - 1)/DIM

         if (cur_x .ne. prev_x .or. cur_y .ne. prev_y) then
            ! print *, '[ws_] decompressing a fixed block @ cur_x:', cur_x, 'cur_y:', cur_y
            prev_x = cur_x
            prev_y = cur_y

            ! decompress fixed blocks in parallel
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item)&
            !$omp& PRIVATE(frame, max_exp)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do frame = first, last
               ! skip frames for which there is no data on this node
               if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

               max_exp = int(item%compressed(frame, plane)%ptr(cur_x, cur_y)%common_exp)
               x(1:DIM, 1:DIM, frame) = dequantize(item%compressed(frame, plane)%ptr(cur_x, cur_y)%mantissa,&
               & max_exp, significant_bits)
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         ! get the spectrum for each frame
         do frame = first, last
            ! skip frames for which there is no data on this node
            if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

            ! a fast implementation uses a decompression cache
            pv(i, frame) = real(x(pos(1) - (cur_x - 1)*DIM, pos(2) - (cur_y - 1)*DIM, frame)*cdelt3, kind=4)
         end do
      end do

      ! end the timer
      t2 = omp_get_wtime()

      ! join a thread
      rc = my_pthread_join(pid)

      ! merge the cluster results
      if (cluster_req%valid) then
         print *, 'merging the cluster P-V diagram'
         pv(:, :) = pv(:, :) + cluster_pv(:, :)
      else
         print *, 'P-V diagram cluster_req%valid:', cluster_req%valid
      end if

      print *, 'processed #points:', i, 'P-V diagram elapsed time: ', 1000*(t2 - t1), '[ms]'

      ! get the downscaled image dimensions
      scale = get_pv_image_scale(req%width, req%height, npoints, length)

      print *, 'scale:', scale

      if (scale .lt. 1.0) then
         img_width = floor(scale*npoints)
         img_height = floor(scale*length)

         allocate (pixels(img_width, img_height))

         if (scale .gt. 0.2) then
            call resizeLanczos(c_loc(pv), npoints, length, c_loc(pixels), img_width, img_height, 3)
         else
            call resizeSuper(c_loc(pv), npoints, length, c_loc(pixels), img_width, img_height)
         end if

         ! pv is no longer needed
         deallocate (pv)
         nullify (pv)
      else
         img_width = npoints
         img_height = length
         pixels => pv
      end if

      ! start the timer
      t1 = omp_get_wtime()

      pmin = 1.0E30
      pmax = -1.0E30

      ! pixels statistics and image tone mapping transformation
      npixels = int(img_width, kind=8)*int(img_height, kind=8)
      call array_stat(c_loc(pixels), pmin, pmax, pmean, npixels)
      pstd = array_std(c_loc(pixels), pmean, npixels)
      call standardise_array(c_loc(pixels), pmean, pstd, npixels)

      ! end the timer
      t2 = omp_get_wtime()

      print *, 'P-V min:', pmin, 'max:', pmax, 'mean:', pmean, 'std:', pstd, 'elapsed time:', 1000*(t2 - t1), '[ms]'

      ! free the decompression cache
      deallocate (x)

      ! free the points
      deallocate (points)

      ! allocate & prepare the response structure for a POSIX thread
      allocate (resp)

      resp%session = req%session
      resp%seq_id = req%seq_id
      resp%timestamp = req%timestamp
      resp%width = img_width
      resp%height = img_height
      resp%pmin = pmin
      resp%pmax = pmax
      resp%pmean = pmean
      resp%pstd = pstd
      resp%xmin = 1
      resp%xmax = npoints
      resp%vmin = v1
      resp%vmax = v2
      resp%x1 = x1
      resp%y1 = y1
      resp%x2 = x2
      resp%y2 = y2
      resp%pixels => pixels

      rc = my_pthread_create_detached(start_routine=c_funloc(send_ws_pv_diagram), arg=c_loc(resp))

      ! examine the response rc
      if (rc .ne. 0) then
         print *, 'my_pthread_create_detached failed with rc:', rc

         deallocate (resp)

         ! send the P-V diagram via a WebSocket
         call write_ws_pv_diagram(req%session, req%seq_id, req%timestamp, img_width, img_height, ZFP_PV_PRECISION,&
         &c_loc(pixels), pmean, pstd, pmin, pmax, 1, npoints, v1, v2, x1, y1, x2, y2)

         ! free the memory region pointed to by pixels
         if (associated(pixels)) deallocate (pixels)
         nullify (pixels)

         call release_session(req%session) ! decrement the session reference counter
      end if

      ! free the cluster P-V diagram
      deallocate (cluster_pv)

      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      return

   end subroutine ws_pv_request

   recursive subroutine send_ws_pv_diagram(arg) BIND(C)
      use, intrinsic :: iso_c_binding
      implicit none

      type(c_ptr), intent(in), value :: arg
      type(pv_response_f), pointer :: resp

      if (.not. c_associated(arg)) return
      call c_f_pointer(arg, resp)

      if (associated(resp%pixels)) then
         call write_ws_pv_diagram(resp%session, resp%seq_id, resp%timestamp, resp%width, resp%height, ZFP_PV_PRECISION,&
         & c_loc(resp%pixels), resp%pmean, resp%pstd, resp%pmin, resp%pmax, resp%xmin, resp%xmax, resp%vmin, resp%vmax,&
         & resp%x1, resp%y1, resp%x2, resp%y2)

         deallocate (resp%pixels)
      end if

      call release_session(resp%session) ! decrement the session reference counter

      deallocate (resp)

   end subroutine send_ws_pv_diagram

   subroutine get_pv_diagram(item, req, pixels, width, height, pmin, pmax, pmean, pstd, npoints, v1, v2)
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(dataset), pointer, intent(inout) :: item
      type(pv_request_f), pointer, intent(in) :: req
      real(kind=c_float), allocatable, target, intent(out) :: pixels(:, :)
      integer, intent(out) :: width, height
      real(kind=c_float), intent(out) :: pmin, pmax, pmean, pstd
      integer, intent(out) :: npoints
      real(kind=8), intent(out) :: v1, v2

      ! cluster
      type(pv_request_t), target :: cluster_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      integer :: frame, first, last, length, i, j, max_threads, capacity, plane, max_planes
      real :: dx, dy, dp, t, dt
      integer(c_int) :: x1, x2, y1, y2
      integer :: prev_x, prev_y, cur_x, cur_y
      integer, dimension(2) :: pos, prev_pos
      integer, allocatable :: points(:, :)
      real(kind=8) :: cdelt3

      ! a decompression cache
      real(kind=4), allocatable :: x(:, :, :)

      ! the maximum exponent
      integer :: max_exp

      real(kind=c_float), allocatable, target :: pv(:, :), cluster_pv(:, :)
      integer(kind=8) :: npixels
      real(kind=8) :: f

      ! image downscaling
      real :: scale

      ! timing
      real(kind=8) :: t1, t2

      ! get max_planes
      max_planes = size(item%compressed, 2)

      plane = max(req%plane, 1)
      plane = min(plane, max_planes)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1

      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3), 'plane:', plane

      call get_frame2freq_vel(item, first, req%ref_freq, req%deltaV, req%rest, f, v1)
      call get_frame2freq_vel(item, last, req%ref_freq, req%deltaV, req%rest, f, v2)
      print *, 'velocity range: v1:', v1, 'v2:', v2, ' [km/s]'

      call get_cdelt3(item, cdelt3)

      ! allocate the decompression cache
      allocate (x(1:DIM, 1:DIM, first:last))

      ! reduce the number of threads to avoid oversubscription (all three RGB channels are done in parallel)
      max_threads = max(1, get_max_threads()/req%va_count)

      ! sanity checks
      x1 = max(min(req%x1, item%naxes(1)), 1)
      y1 = max(min(req%y1, item%naxes(2)), 1)
      x2 = max(min(req%x2, item%naxes(1)), 1)
      y2 = max(min(req%y2, item%naxes(2)), 1)

      print *, 'x1:', x1, 'y1:', y1, 'x2:', x2, 'y2:', y2

      dx = abs(x2 - x1) + 1
      dy = abs(y2 - y1) + 1
      dp = sqrt(dx**2 + dy**2)
      dt = 1.0/dp/100.0 ! sample the line with a fine granularity

      print *, 'dx:', dx, 'dy:', dy, 'dp:', dp, 'dt:', dt

      ! over-allocate the points array
      capacity = ceiling(2*dp)
      allocate (points(2, capacity))

      ! first enumerate points along the line
      npoints = 0
      t = 0.0
      prev_pos = 0

      do while (t .le. 1.0)
         pos = line(t, x1, y1, x2, y2)

         if (.not. all(pos .eq. prev_pos)) then
            prev_pos = pos
            npoints = npoints + 1
            points(:, npoints) = pos(:)
            ! print *, 'npoints', npoints, 'pos:', pos
         end if

         t = t + dt

         ! break the loop if capacity is exceeded
         if (npoints .ge. capacity) exit
      end do

      print *, 'npoints:', npoints, 'capacity:', capacity

      ! there will be at least one point
      ! allocate the pv array using an appropriate astronomical orientation convention
      allocate (pv(npoints, first:last))
      pv = 0.0

      ! allocate the cluster pv array
      allocate (cluster_pv(npoints, first:last))
      cluster_pv = 0.0

      ! launch a cluster thread (check if the number of cluster nodes is .gt. 0)
      cluster_req%datasetid = c_loc(item%datasetid)
      cluster_req%len = size(item%datasetid)

      ! inputs
      cluster_req%x1 = x1
      cluster_req%y1 = y1
      cluster_req%x2 = x2
      cluster_req%y2 = y2
      cluster_req%plane = plane
      cluster_req%first = first
      cluster_req%last = last

      ! outputs
      cluster_req%pv = c_loc(cluster_pv)
      cluster_req%npoints = npoints
      cluster_req%valid = .false.

      ! launch a thread
      pid = my_pthread_create(start_routine=c_funloc(fetch_pv_diagram), arg=c_loc(cluster_req), rc=rc)
      ! end of cluster

      ! start the timer
      t1 = omp_get_wtime()

      prev_x = 0
      prev_y = 0

      ! start with a head node
      i = 0

      ! traverse the array backwards for better cache locality
      do j = npoints, 1, -1
         i = i + 1
         pos(:) = points(:, j)
         ! print *, 'i', i, 'pos:', pos

         if (i .gt. npoints) exit

         cur_x = 1 + (pos(1) - 1)/DIM
         cur_y = 1 + (pos(2) - 1)/DIM

         if (cur_x .ne. prev_x .or. cur_y .ne. prev_y) then
            ! print *, '[ws_] decompressing a fixed block @ cur_x:', cur_x, 'cur_y:', cur_y
            prev_x = cur_x
            prev_y = cur_y

            ! decompress fixed blocks in parallel
            !$omp PARALLEL DEFAULT(SHARED) SHARED(item)&
            !$omp& PRIVATE(frame, max_exp)&
            !$omp& NUM_THREADS(max_threads)
            !$omp DO
            do frame = first, last
               ! skip frames for which there is no data on this node
               if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

               max_exp = int(item%compressed(frame, plane)%ptr(cur_x, cur_y)%common_exp)
               x(1:DIM, 1:DIM, frame) = dequantize(item%compressed(frame, plane)%ptr(cur_x, cur_y)%mantissa,&
               & max_exp, significant_bits)
            end do
            !$omp END DO
            !$omp END PARALLEL
         end if

         ! get the spectrum for each frame
         do frame = first, last
            ! skip frames for which there is no data on this node
            if (.not. associated(item%compressed(frame, plane)%ptr)) cycle

            ! this faster implementation uses a decompression cache
            pv(i, frame) = real(x(pos(1) - (cur_x - 1)*DIM, pos(2) - (cur_y - 1)*DIM, frame)*cdelt3, kind=4)
         end do
      end do

      ! end the timer
      t2 = omp_get_wtime()

      ! join a thread
      rc = my_pthread_join(pid)

      ! merge the cluster results
      if (cluster_req%valid) then
         print *, 'merging the cluster P-V diagram'
         pv(:, :) = pv(:, :) + cluster_pv(:, :)
      else
         print *, 'P-V diagram cluster_req%valid:', cluster_req%valid
      end if

      print *, 'processed #points:', i, 'P-V diagram elapsed time: ', 1000*(t2 - t1), '[ms]'

      ! get the downscaled image dimensions
      scale = get_pv_image_scale(req%width, req%height, npoints, length)

      print *, 'scale:', scale

      if (scale .lt. 1.0) then
         width = floor(scale*npoints)
         height = floor(scale*length)

         allocate (pixels(width, height))

         if (scale .gt. 0.2) then
            call resizeLanczos(c_loc(pv), npoints, length, c_loc(pixels), width, height, 3)
         else
            call resizeSuper(c_loc(pv), npoints, length, c_loc(pixels), width, height)
         end if
      else
         width = npoints
         height = length
         pixels = pv
      end if

      ! start the timer
      t1 = omp_get_wtime()

      pmin = 1.0E30
      pmax = -1.0E30

      ! pixels statistics and image tone mapping transformation
      npixels = int(width, kind=8)*int(height, kind=8)
      call array_stat(c_loc(pixels), pmin, pmax, pmean, npixels)
      pstd = array_std(c_loc(pixels), pmean, npixels)
      call standardise_array(c_loc(pixels), pmean, pstd, npixels)

      ! end the timer
      t2 = omp_get_wtime()

      print *, 'P-V min:', pmin, 'max:', pmax, 'mean:', pmean, 'std:', pstd, 'elapsed time:', 1000*(t2 - t1), '[ms]'

      ! free the decompression cache
      deallocate (x)

      ! free the points
      deallocate (points)

   end subroutine get_pv_diagram

   recursive subroutine ws_composite_pv_request(user) BIND(C, name='ws_composite_pv_request')
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user
      type(pv_request_f), pointer :: req

      ! RGB channels
      integer :: tid ! loop counter
      integer :: composite_width, composite_height, composite_npoints
      real(kind=8) :: composite_v1, composite_v2
      real(kind=c_float), allocatable, target :: composite_pixels(:, :, :)
      real(kind=c_float), allocatable, target :: pmin(:), pmax(:), pmean(:), pstd(:)

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (req%va_count .le. 0) then
         call release_session(req%session) ! decrement the session reference counter
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! print *, 'Composite P-V diagram va_count: ', req%va_count,&
      ! &', x1:', req%x1, ', y1:', req%y1, ', x2:', req%x2, ', y2:', req%y2,&
      ! &', width:', req%width, ', height:', req%height, ', frame_start:', req%frame_start,&
      ! & ', frame_end:', req%frame_end, ', ref_freq:', req%ref_freq, ', deltaV:', req%deltaV,&
      ! &', rest:', req%rest, ', timestamp:', req%timestamp, ', fd:', req%fd

      allocate (pmin(req%va_count))
      allocate (pmax(req%va_count))
      allocate (pmean(req%va_count))
      allocate (pstd(req%va_count))

      ! loop over the va_count
      !$omp PARALLEL DEFAULT(SHARED) SHARED(req, pmin, pmax, pmean, pstd, composite_pixels, composite_width, composite_height)&
      !$omp& SHARED(composite_npoints, composite_v1, composite_v2)&
      !$omp& PRIVATE(tid)
      !$omp DO
      do tid = 1, req%va_count
         block
            type(dataset), pointer :: item
            real(kind=c_float), allocatable, target :: pixels(:, :)
            integer :: img_width, img_height
            integer :: npoints
            real(kind=8) :: v1, v2

            if (.not. c_associated(req%ptr(tid))) cycle
            call c_f_pointer(req%ptr(tid), item)

            if (.not. allocated(item%compressed)) then
               nullify (item)
               cycle
            end if

            call get_pv_diagram(item, req, pixels, img_width, img_height, pmin(tid), pmax(tid), pmean(tid), pstd(tid),&
            & npoints, v1, v2)

            !$omp critical
            if (.not. allocated(composite_pixels)) then
               composite_width = img_width
               composite_height = img_height
               composite_npoints = npoints
               composite_v1 = v1
               composite_v2 = v2
               allocate (composite_pixels(composite_width, composite_height, req%va_count))
            end if
            !$omp end critical

            composite_pixels(:, :, tid) = pixels(:, :)
            nullify (item)
         end block
      end do
      !$omp END DO
      !$omp END PARALLEL

      ! send the composite P-V diagram via a WebSocket
      call write_ws_composite_pv_diagram(req%session, req%seq_id, req%timestamp, composite_width, composite_height,&
      & ZFP_PV_PRECISION, c_loc(composite_pixels), c_loc(pmean), c_loc(pstd), c_loc(pmin), c_loc(pmax),&
      & 1, composite_npoints, composite_v1, composite_v2, req%x1, req%y1, req%x2, req%y2, req%va_count)

      call release_session(req%session) ! decrement the session reference counter
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      return

   end subroutine ws_composite_pv_request

   recursive subroutine ws_image_spectrum_request(user) BIND(C, name='ws_image_spectrum_request')
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(image_spectrum_request_f), pointer :: req

      ! output variables
      real(kind=c_float), allocatable, target :: pixels(:, :), view_pixels(:, :, :)
      logical(kind=c_bool), allocatable, target :: mask(:), view_mask(:, :)
      real(kind=c_float), dimension(:, :), allocatable, target :: spectrum, reduced_spectrum, cluster_spectrum

      integer :: first, last, length, threshold
      integer :: max_threads, frame, max_planes, tid
      integer(kind=8) :: npixels
      integer(c_int) :: width, height, average
      real(kind=8) :: cdelt3

      real(kind=c_float), allocatable, target :: thread_pixels(:, :, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :)

      integer :: dimx, dimy, i, j, k
      integer :: inner_width, inner_height
      integer :: img_width, img_height
      integer(c_int) :: precision
      integer :: x1, x2, y1, y2 ! unused
      real :: scale

      type(resize_task_t), target :: pixels_task(4)
      type(c_ptr) :: pixels_pid(4)
      integer(kind=c_int) :: pixels_rc(4)

      real(kind=c_float), dimension(:, :), allocatable, target :: intensity, angle ! optional polarisation
      integer :: xmin, xmax, ymin, ymax

      ! image histogram
      integer(kind=c_int), target :: hist(NBINS, 4) ! up to 4 planes

      ! image tone mapping
      type(image_tone_mapping), target :: tone(4) ! up to 4 planes

      ! regenerate the video tone mapping global statistics
      real(c_float) :: dmin(4), dmax(4), dmedian(4)
      real(c_float) :: dmad(4), dmadP(4), dmadN(4)

      ! accumulators, counters
      real(c_float) :: sumP(4), sumN(4)
      integer(c_int64_t) :: countP(4), countN(4)

      ! OpenMP thread-local variables
      real(c_float) :: thread_sumP(4), thread_sumN(4)
      integer(c_int64_t) :: thread_countP(4), thread_countN(4)

      ! cluster
      type(image_spectrum_request_t), target :: cluster_req
      type(c_ptr) :: pid
      integer(kind=c_int) :: rc

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      ! intercept the request intensity parameter, handle higher moments in a separate subroutine
      if (req%intensity .ne. mean .and. req%intensity .ne. integrated) then
         print *, 'ws_image_spectrum_request: detected a higher-order moment:', req%intensity
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         ! pass the user pointer to a separate subroutine that handles higher moments, which should free the user pointer when done
         call moment_map_request(user)
         return
      end if

      if (.not. c_associated(req%ptr)) return
      call c_f_pointer(req%ptr, item)

      print *, 'ws_image_spectrum for ', item%datasetid,&
      &', dx:', req%dx, ', quality:', req%quality, ', width:', req%width, &
      &', height', req%height, ', beam:', req%beam, ', intensity:', req%intensity,&
      &', frame_start:', req%frame_start, ', frame_end:', req%frame_end, ', ref_freq:', &
         req%ref_freq, ', timestamp:', req%timestamp, ', fd:', req%fd

      if (.not. allocated(item%compressed)) then
         if (req%fd .ne. -1) call close_pipe(req%fd)
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! get max_planes
      max_planes = size(item%compressed, 2)

      ! set the viewport to the whole image
      req%x1 = 1
      req%y1 = 1
      req%x2 = item%naxes(1)
      req%y2 = item%naxes(2)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      ! fully initialise all polarisation planes (up to four values), even if some of them are not going to be used
      dmin = 0.0
      dmax = 0.0
      dmedian = 0.0

      do k = 1, max_planes
         dmin(k) = minval(item%frame_min(first:last, k))
         dmax(k) = maxval(item%frame_max(first:last, k))
         dmedian(k) = &
         &median(pack(item%frame_median(first:last, k),.not. ieee_is_nan(item%frame_median(first:last, k)))) ! extract non-NaN values
      end do

      length = last - first + 1
      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3), 'max_planes:', max_planes

      if (req%intensity .eq. mean) then
         average = 1
      else
         average = 0
      end if

      width = item%naxes(1)
      height = item%naxes(2)

      dimx = abs(req%x2 - req%x1) + 1
      dimy = abs(req%y2 - req%y1) + 1
      npixels = int(dimx, kind=8)*int(dimy, kind=8)

      ! allocate and zero-out the spectrum
      allocate (spectrum(first:last, max_planes))
      spectrum = 0.0

      call get_cdelt3(item, cdelt3)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! we need the viewport too
      allocate (pixels(npixels, max_planes))
      allocate (mask(npixels))

      pixels = 0.0
      mask = .false.

      allocate (thread_pixels(npixels, max_planes, max_threads))
      allocate (thread_mask(npixels, max_threads))

      thread_pixels = 0.0
      thread_mask = .false.

      ! launch a cluster thread (check if the number of cluster nodes is .gt. 0)
      allocate (cluster_spectrum(first:last, max_planes))
      cluster_spectrum = 0.0

      cluster_req%datasetid = c_loc(item%datasetid)
      cluster_req%len = size(item%datasetid)

      ! inputs
      cluster_req%image = req%image
      cluster_req%x1 = req%x1
      cluster_req%y1 = req%y1
      cluster_req%x2 = req%x2
      cluster_req%y2 = req%y2
      cluster_req%plane = 0 ! the cluster spectrum should be returned for all planes
      cluster_req%beam = req%beam
      cluster_req%intensity = req%intensity
      cluster_req%frame_start = req%frame_start
      cluster_req%frame_end = req%frame_end
      cluster_req%ref_freq = req%ref_freq
      cluster_req%median = dmedian

      ! outputs
      cluster_req%spectrum = c_loc(cluster_spectrum)

      if (req%image) then
         cluster_req%pixels = c_loc(pixels)
         cluster_req%mask = c_loc(mask)
      else
         cluster_req%pixels = c_null_ptr
         cluster_req%mask = c_null_ptr
      end if

      cluster_req%dimx = dimx
      cluster_req%dimy = dimy
      cluster_req%length = size(cluster_spectrum)
      cluster_req%no_planes = max_planes
      cluster_req%sumP = 0.0
      cluster_req%sumN = 0.0
      cluster_req%countP = 0
      cluster_req%countN = 0
      cluster_req%valid = .false.

      ! launch a thread
      pid = my_pthread_create(start_routine=c_funloc(fetch_realtime_image_spectrum), arg=c_loc(cluster_req), rc=rc)
      ! end of cluster

      thread_sumP = 0.0
      thread_countP = 0
      thread_sumN = 0.0
      thread_countN = 0

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, spectrum)&
      !$omp& SHARED(thread_pixels, thread_mask) PRIVATE(tid, frame, k)&
      !$omp& REDUCTION(+:thread_sumP,thread_countP)&
      !$omp& REDUCTION(+:thread_sumN,thread_countN)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last
         do k = 1, max_planes
            ! skip frames for which there is no data on this node
            if (.not. associated(item%compressed(frame, k)%ptr)) cycle

            ! get a current OpenMP thread (starting from 0 as in C)
            tid = 1 + OMP_GET_THREAD_NUM()

            ! the image is square (rectangular)
            spectrum(frame, k) = viewport_image_spectrum_rect(c_loc(item%compressed(frame, k)%ptr),&
            &width, height, item%frame_min(frame, k), item%frame_max(frame, k),&
            &c_loc(thread_pixels(:, k, tid)), c_loc(thread_mask(:, tid)), dimx, &
            &req%x1 - 1, req%x2 - 1, req%y1 - 1, req%y2 - 1, 0, 0, average, cdelt3,&
            &dmedian(k), thread_sumP(k), thread_countP(k), thread_sumN(k), thread_countN(k))
         end do
      end do
      !$omp END DO
      !$omp END PARALLEL

      ! join a thread
      rc = my_pthread_join(pid)

      ! reduce the pixels/mask locally
      do tid = 1, max_threads
         pixels(:, :) = pixels(:, :) + thread_pixels(:, :, tid)
         mask(:) = mask(:) .or. thread_mask(:, tid)
      end do

      ! merge the local and cluster responses
      sumP = thread_sumP + cluster_req%sumP
      countP = thread_countP + cluster_req%countP

      sumN = thread_sumN + cluster_req%sumN
      countN = thread_countN + cluster_req%countN

      print *, "final statistics... sumP", sumP, ", countP", countP, ", sumN", sumN, ", countN", countN

      dmad = ieee_value(0.0, ieee_quiet_nan)
      dmadP = ieee_value(0.0, ieee_quiet_nan)
      dmadN = ieee_value(0.0, ieee_quiet_nan)

      do k = 1, max_planes
         if (countP(k) + countN(k) .gt. 0) then
            dmad(k) = (sumP(k) + sumN(k))/real(countP(k) + countN(k))
         end if

         if (countP(k) .gt. 0) then
            dmadP(k) = sumP(k)/real(countP(k))
         else
            dmadP(k) = dmad(k)
         end if

         if (countN(k) .gt. 0) then
            dmadN(k) = sumN(k)/real(countN(k))
         else
            dmadN(k) = dmad(k)
         end if
      end do

      ! combine the spectra from other cluster nodes (if any)
      if (cluster_req%valid) spectrum = spectrum + cluster_spectrum

      ! get the inner image bounding box (excluding NaNs)
      call inherent_image_dimensions_from_mask(reshape(mask, (/dimx, dimy/)), inner_width, inner_height, x1, y1, x2, y2)

      ! get the downscaled image dimensions
      scale = get_image_scale(req%width, req%height, inner_width, inner_height)

      if (scale .lt. 1.0) then
         img_width = floor(scale*item%naxes(1))
         img_height = floor(scale*item%naxes(2))

         print *, "downscaled image dimensions:", img_width, img_height
         allocate (view_pixels(img_width, img_height, max_planes))
         allocate (view_mask(img_width, img_height))

         do i = 1, max_planes
            pixels_task(i)%pSrc = c_loc(pixels(:, i))
            pixels_task(i)%srcWidth = item%naxes(1)
            pixels_task(i)%srcHeight = item%naxes(2)

            pixels_task(i)%pDest = c_loc(view_pixels(:, :, i))
            pixels_task(i)%dstWidth = img_width
            pixels_task(i)%dstHeight = img_height

            if (scale .gt. 0.2) then
               pixels_task(i)%numLobes = 3
            else
               pixels_task(i)%numLobes = 0
            end if

            ! launch a pthread to resize pixels
            pixels_pid(i) = my_pthread_create(start_routine=c_funloc(launch_resize_task),&
            & arg=c_loc(pixels_task(i)), rc=pixels_rc(i))
         end do

         call resizeNearest(c_loc(mask), item%naxes(1), item%naxes(2), c_loc(view_mask), img_width, img_height)
         ! call resizeMask(mask, item%naxes(1), item%naxes(2), view_mask, img_width, img_height)

         ! join pixels thread(s)
         do i = 1, max_planes
            rc = my_pthread_join(pixels_pid(i))
         end do
      else
         img_width = item%naxes(1)
         img_height = item%naxes(2)

         view_pixels = reshape(pixels, (/item%naxes(1:2), max_planes/))
         view_mask = reshape(mask, item%naxes(1:2))
      end if

      do i = 1, max_planes
         tone(i)%flux = c_null_char ! a C-style null-terminated string

         if (allocated(item%flux)) then
            ! allocate (tone%flux, source=item%flux)
            do j = 1, min(len_trim(item%flux), size(tone(i)%flux) - 1)
               tone(i)%flux(j) = item%flux(j:j)
            end do
         end if
      end do

      if (allocated(item%flux)) then
         print *, "ws_image_spectrum_request::flux=", item%flux
      else
         print *, "ws_image_spectrum_request::flux is not allocated"
      end if

      ! make image histograms, decide on the tone mapping type (flux) etc.
      ! use OpenMP to parallelise the loop
      !$omp parallel do default(shared) private(k)
      do k = 1, max_planes
         call make_image_statistics(item, img_width, img_height, view_pixels(:, :, k), view_mask, hist(:, k), tone(k), k)
      end do
      !$omp end parallel do

      if (req%fd .ne. -1) then

         select case (req%quality)
          case (low)
            precision = ZFP_LOW_PRECISION
          case (high)
            precision = ZFP_HIGH_PRECISION
          case default
            precision = ZFP_MEDIUM_PRECISION
         end select

         call write_image_spectrum(req%fd, max_planes, c_loc(tone), img_width, img_height, precision,&
         & c_loc(view_pixels), c_loc(view_mask))

         ! optional polarisation
         if (item%is_stokes .and. max_planes .ge. 3) then
            ! get the min/max spatial range
            call inherent_image_dimensions_from_mask(view_mask, inner_width, inner_height, xmin, xmax, ymin, ymax)

            ! obtain the polarisation intensity and angle
            call DownsizePolarizationSIMD(item%hdr, item%naxes(1), item%naxes(2), view_pixels, view_mask, img_width,&
            &img_height, xmin, ymin, xmax, ymax, 50, intensity, angle)

            ! send the polarisation data
            call write_polarisation(req%fd, size(intensity, 1), size(intensity, 2), 50,&
            & c_loc(intensity), c_loc(angle), precision)
         else
            ! send dummy polarisation information
            call write_polarisation(req%fd, 0, 0, 0, c_null_ptr, c_null_ptr, 0)
         end if

         deallocate (view_pixels)
         deallocate (view_mask)

         call write_histogram(req%fd, c_loc(hist), NBINS*max_planes) ! there is no need to pass <max_planes> as the receiving side knows it

         threshold = spectrum_threshold(req%dx, size(spectrum, 1))

         if (size(spectrum, 1) .gt. threshold) then
            ! allocate the reduced spectrum
            allocate (reduced_spectrum(threshold, max_planes))

            ! use OpenMP to parallelise the loop
            !$omp parallel do default(shared) private(k)
            do k = 1, max_planes
               ! downsize the spectrum
               call LTTB(spectrum(:, k), threshold, reduced_spectrum(:, k))
            end do
            !$omp end parallel do

            call write_spectrum(req%fd, size(reduced_spectrum, 2, kind=c_int), c_loc(reduced_spectrum),&
            & size(reduced_spectrum, 1, kind=c_int), ZFP_HIGH_PRECISION)
         else
            call write_spectrum(req%fd, size(spectrum, 2, kind=c_int), c_loc(spectrum),&
            & size(spectrum, 1, kind=c_int), ZFP_HIGH_PRECISION)
         end if

         ! send the revised global statistics too
         call write_statistics(req%fd, dmin, dmax, dmedian, dmadN, dmadP)

         call close_pipe(req%fd)
      end if

      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory

      return

   end subroutine ws_image_spectrum_request

   ! higher moments are not used for Stokes parameters other than I
   ! max_planes defaults to 1 in this subroutine (always process Stokes I)
   subroutine moment_map_request(user)
      use omp_lib
      use :: unix_pthread
      use, intrinsic :: iso_c_binding
      implicit none

      type(C_PTR), intent(in), value :: user

      type(dataset), pointer :: item
      type(image_spectrum_request_f), pointer :: req

      ! output variables
      real(kind=c_float), allocatable, target :: pixels(:), view_pixels(:, :)
      real(kind=c_double), allocatable, target :: pixels_I(:), pixels_Iv(:), pixels_Iv2(:)
      logical(kind=c_bool), allocatable, target :: mask(:), view_mask(:, :)

      integer :: first, last, length, threshold
      integer :: max_threads, frame, tid
      integer(kind=8) :: npixels
      integer(c_int) :: width, height
      real(kind=c_double) :: freq, vel

      real(kind=c_double), allocatable, target :: thread_I(:, :), thread_Iv(:, :), thread_Iv2(:, :)
      logical(kind=c_bool), allocatable, target :: thread_mask(:, :)

      integer :: dimx, dimy, i, j, k
      integer :: inner_width, inner_height
      integer :: img_width, img_height
      integer(c_int) :: precision
      integer :: x1, x2, y1, y2 ! unused
      real :: scale

      type(resize_task_t), target :: pixels_task
      type(c_ptr) :: pixels_pid
      integer(kind=c_int) :: pixels_rc, rc

      ! image histogram
      integer(kind=c_int), target :: hist(NBINS)

      ! image tone mapping
      type(image_tone_mapping), target :: tone
      character(len=:), allocatable :: flux

      ! cluster
      type(image_moment_request_t), target :: cluster_req
      type(c_ptr) :: cluster_pid
      integer(kind=c_int) :: cluster_rc

      if (.not. c_associated(user)) return
      call c_f_pointer(user, req)

      if (.not. c_associated(req%ptr)) return
      call c_f_pointer(req%ptr, item)

      print *, 'moment map request for ', item%datasetid,&
      &', dx:', req%dx, ', quality:', req%quality, ', width:', req%width, &
      &', height', req%height, ', beam:', req%beam, ', intensity:', req%intensity,&
      &', frame_start:', req%frame_start, ', frame_end:', req%frame_end, ', ref_freq:', &
         req%ref_freq, ', deltaV:', req%deltaV, ', rest:', req%rest, ', timestamp:', req%timestamp, ', fd:', req%fd

      if (.not. allocated(item%compressed)) then
         if (req%fd .ne. -1) call close_pipe(req%fd)
         nullify (item)
         nullify (req) ! disassociate the FORTRAN pointer from the C memory region
         call free(user) ! release C memory
         return
      end if

      ! set the viewport to the whole image
      req%x1 = 1
      req%y1 = 1
      req%x2 = item%naxes(1)
      req%y2 = item%naxes(2)

      ! get the range of the cube planes
      call get_spectrum_range(item, req%frame_start, req%frame_end, req%ref_freq, first, last)

      length = last - first + 1
      print *, 'first:', first, 'last:', last, 'length:', length, 'depth:', item%naxes(3)

      width = item%naxes(1)
      height = item%naxes(2)

      dimx = abs(req%x2 - req%x1) + 1
      dimy = abs(req%y2 - req%y1) + 1
      npixels = int(dimx, kind=8)*int(dimy, kind=8)

      ! get #physical cores (ignore HT)
      max_threads = get_max_threads()

      ! we need the viewport too
      allocate (pixels(npixels))
      allocate (mask(npixels))

      pixels = 0.0
      mask = .false.

      ! common to all higher moments
      allocate (pixels_I(npixels))

      ! allocate thread-local buffers common for all higher moments
      allocate (thread_I(npixels, max_threads))
      allocate (thread_mask(npixels, max_threads))

      if (req%intensity .ne. maximum) then
         pixels_I = 0.0
         thread_I = 0.0
      else
         pixels_I = -1.0E30
         thread_I = -1.0E30
      end if

      thread_mask = .false.

      ! velocity / dispersion
      if (req%intensity .eq. velocity .or. req%intensity .eq. dispersion) then
         allocate (pixels_Iv(npixels))
         allocate (thread_Iv(npixels, max_threads))

         pixels_Iv = 0.0
         thread_Iv = 0.0
      end if

      ! dispersion
      if (req%intensity .eq. dispersion) then
         allocate (pixels_Iv2(npixels))
         allocate (thread_Iv2(npixels, max_threads))

         pixels_Iv2 = 0.0
         thread_Iv2 = 0.0
      end if

      cluster_req%datasetid = c_loc(item%datasetid)
      cluster_req%len = size(item%datasetid)

      ! inputs
      cluster_req%x1 = req%x1
      cluster_req%y1 = req%y1
      cluster_req%x2 = req%x2
      cluster_req%y2 = req%y2
      cluster_req%intensity = req%intensity
      cluster_req%frame_start = req%frame_start
      cluster_req%frame_end = req%frame_end
      cluster_req%ref_freq = req%ref_freq
      cluster_req%deltaV = req%deltaV
      cluster_req%rest = req%rest

      ! outputs
      cluster_req%pixels_I = c_loc(pixels_I)

      if (req%intensity .eq. velocity) then
         cluster_req%pixels_Iv = c_loc(pixels_Iv)
      else if (req%intensity .eq. dispersion) then
         cluster_req%pixels_Iv = c_loc(pixels_Iv)
         cluster_req%pixels_Iv2 = c_loc(pixels_Iv2)
      else
         cluster_req%pixels_Iv = c_null_ptr
         cluster_req%pixels_Iv2 = c_null_ptr
      end if

      cluster_req%mask = c_loc(mask)
      cluster_req%dimx = dimx
      cluster_req%dimy = dimy

      ! launch a thread
      cluster_pid = my_pthread_create(start_routine=c_funloc(fetch_realtime_image_moments), arg=c_loc(cluster_req), rc=cluster_rc)
      ! end of cluster

      !$omp PARALLEL DEFAULT(SHARED) SHARED(item, req)&
      !$omp& SHARED(thread_I, thread_Iv, thread_Iv2, thread_mask)&
      !$omp& PRIVATE(tid, frame, freq, vel)&
      !$omp& NUM_THREADS(max_threads)
      !$omp DO
      do frame = first, last
         ! skip frames for which there is no data on this node
         if (.not. associated(item%compressed(frame, 1)%ptr)) cycle

         ! get a current OpenMP thread (starting from 0 as in C)
         tid = 1 + OMP_GET_THREAD_NUM()

         if (req%intensity .ne. maximum) then
            ! calculate the velocity for this frame
            call get_frame2freq_vel(item, frame, req%ref_freq, req%deltaV, req%rest, freq, vel)
            ! print *, "thread:", tid, "channel:", frame, "f [GHz]: ", freq, "v [km/s]:", vel
         end if

         ! the 1st moment
         if (req%intensity .eq. velocity) then
            call viewport_moment_map_1_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, item%frame_min(frame, 1), &
            & item%frame_max(frame, 1), c_loc(thread_I(:, tid)), c_loc(thread_Iv(:, tid)), c_loc(thread_mask(:, tid)), dimx, &
            & req%x1 - 1, req%x2 - 1, req%y1 - 1, req%y2 - 1, 0, 0, vel)
         end if

         ! the 2nd moment
         if (req%intensity .eq. dispersion) then
            call viewport_moment_map_2_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, item%frame_min(frame, 1), &
            & item%frame_max(frame, 1), c_loc(thread_I(:, tid)), c_loc(thread_Iv(:, tid)), c_loc(thread_Iv2(:, tid)),&
            & c_loc(thread_mask(:, tid)), dimx, req%x1 - 1, req%x2 - 1, req%y1 - 1, req%y2 - 1, 0, 0, vel)
         end if

         ! the 8th moment (maximum)
         if (req%intensity .eq. maximum) then
            call viewport_moment_map_8_rect(c_loc(item%compressed(frame, 1)%ptr), width, height, item%frame_min(frame, 1), &
            & item%frame_max(frame, 1), c_loc(thread_I(:, tid)), c_loc(thread_mask(:, tid)),&
            & dimx, req%x1 - 1, req%x2 - 1, req%y1 - 1, req%y2 - 1, 0, 0)
         end if
      end do
      !$omp END DO
      !$omp END PARALLEL

      ! join a thread
      rc = my_pthread_join(cluster_pid)

      ! reduce the thread-local buffers
      if (req%intensity .eq. velocity) then
         do tid = 1, max_threads
            pixels_I(:) = pixels_I(:) + thread_I(:, tid)
            pixels_Iv(:) = pixels_Iv(:) + thread_Iv(:, tid)
            mask(:) = mask(:) .or. thread_mask(:, tid)
         end do

         ! M1
         pixels(:) = real(pixels_Iv(:)/pixels_I(:), kind=c_float)

         ! adjust the mask (account for division by zero and NaNs in the velocity map)
         mask(:) = mask(:) .and. (pixels_I(:) .ne. 0.0) .and. ieee_is_finite(pixels(:))

         ! set pixels to zero where the mask is false
         pixels(:) = merge(pixels(:), 0.0, mask(:))
      end if

      ! the 2nd moment (dispersion) --> the current implementation is not numerically stable, but it is fast and works for most cases
      if (req%intensity .eq. dispersion) then
         do tid = 1, max_threads
            pixels_I(:) = pixels_I(:) + thread_I(:, tid)
            pixels_Iv(:) = pixels_Iv(:) + thread_Iv(:, tid)
            pixels_Iv2(:) = pixels_Iv2(:) + thread_Iv2(:, tid)
            mask(:) = mask(:) .or. thread_mask(:, tid)
         end do

         ! M2
         pixels(:) = real(pixels_Iv2(:)/pixels_I(:) - (pixels_Iv(:)/pixels_I(:))**2, kind=c_float)

         ! adjust the mask (account for division by zero and NaNs in the velocity map)
         mask(:) = mask(:) .and. (pixels_I(:) .ne. 0.0) .and. ieee_is_finite(pixels(:)) .and. (pixels(:) .ge. 0.0)

         ! set pixels to zero where the mask is false
         pixels(:) = merge(sqrt(pixels(:)), 0.0, mask(:))
      end if

      if (req%intensity .eq. maximum) then
         do tid = 1, max_threads
            ! use a maximum operator
            pixels_I(:) = max(pixels_I(:), thread_I(:, tid))
            mask(:) = mask(:) .or. thread_mask(:, tid)
         end do

         ! M8
         pixels(:) = real(pixels_I(:), kind=c_float)

         ! replace the no-data sentinel before resizing; Lanczos filtering would spread it into valid pixels
         pixels(:) = merge(pixels(:), 0.0, mask(:))
      end if

      ! get the inner image bounding box (excluding NaNs)
      call inherent_image_dimensions_from_mask(reshape(mask, (/dimx, dimy/)), inner_width, inner_height, x1, y1, x2, y2)

      ! get the downscaled image dimensions
      scale = get_image_scale(req%width, req%height, inner_width, inner_height)

      if (scale .lt. 1.0) then
         img_width = floor(scale*item%naxes(1))
         img_height = floor(scale*item%naxes(2))

         print *, "downscaled image dimensions:", img_width, img_height
         allocate (view_pixels(img_width, img_height))
         allocate (view_mask(img_width, img_height))

         pixels_task%pSrc = c_loc(pixels(:))
         pixels_task%srcWidth = item%naxes(1)
         pixels_task%srcHeight = item%naxes(2)

         pixels_task%pDest = c_loc(view_pixels(:, :))
         pixels_task%dstWidth = img_width
         pixels_task%dstHeight = img_height

         if (scale .gt. 0.2) then
            pixels_task%numLobes = 3
         else
            pixels_task%numLobes = 0
         end if

         ! launch a pthread to resize pixels
         pixels_pid = my_pthread_create(start_routine=c_funloc(launch_resize_task),&
         & arg=c_loc(pixels_task), rc=pixels_rc)

         call resizeNearest(c_loc(mask), item%naxes(1), item%naxes(2), c_loc(view_mask), img_width, img_height)
         ! call resizeMask(mask, item%naxes(1), item%naxes(2), view_mask, img_width, img_height)

         ! join pixels thread
         rc = my_pthread_join(pixels_pid)
      else
         img_width = item%naxes(1)
         img_height = item%naxes(2)

         view_pixels = reshape(pixels, item%naxes(1:2))
         view_mask = reshape(mask, item%naxes(1:2))
      end if

      if (req%intensity .eq. dispersion) then
         ! count the number of negative view_pixels (should be zero for a physically meaningful dispersion map)
         if (any(view_pixels(:, :) .lt. 0.0)) then
            print *, "warning: detected negative view_pixels in the dispersion map, setting them to zero"
            view_pixels(:, :) = merge(view_pixels(:, :), 0.0, view_pixels(:, :) .ge. 0.0)
         end if
      end if

      tone%flux = c_null_char ! a C-style null-terminated string

      ! force a logistic --> z-score tone mapping for some moment maps, tone%flux needs to be written character by character as it is a fixed-size C string, terminated by a null character
      if (req%intensity .eq. velocity) then
         flux = 'logistic'

         do i = 1, min(len_trim(flux), size(tone%flux) - 1)
            tone%flux(i) = flux(i:i)
         end do
      end if

      if (req%intensity .eq. dispersion) then
         flux = 'ratio'

         do i = 1, min(len_trim(flux), size(tone%flux) - 1)
            tone%flux(i) = flux(i:i)
         end do
      end if

      if (req%intensity .eq. velocity) then
         call make_image_statistics(item, img_width, img_height, view_pixels(:, :), view_mask, hist(:), tone, 1, .true.)
      else
         call make_image_statistics(item, img_width, img_height, view_pixels(:, :), view_mask, hist(:), tone, 1)
      end if

      if (req%fd .ne. -1) then

         select case (req%quality)
          case (low)
            precision = ZFP_LOW_PRECISION
          case (high)
            precision = ZFP_HIGH_PRECISION
          case default
            precision = ZFP_MEDIUM_PRECISION
         end select

         call write_image_spectrum(req%fd, 1, c_loc(tone), img_width, img_height, precision,&
         & c_loc(view_pixels), c_loc(view_mask))

         ! send dummy polarisation information
         call write_polarisation(req%fd, 0, 0, 0, c_null_ptr, c_null_ptr, 0)

         deallocate (view_pixels)
         deallocate (view_mask)

         call write_histogram(req%fd, c_loc(hist), NBINS) ! there is no need to pass <max_planes> as the receiving side knows it

         call close_pipe(req%fd)
      end if

      nullify (item)
      nullify (req) ! disassociate the FORTRAN pointer from the C memory region
      call free(user) ! release C memory
      return
   end subroutine moment_map_request

   subroutine resizeMask(src, srcW, srcH, dst, dstW, dstH)
      use, intrinsic :: ISO_C_BINDING
      implicit none

      integer, intent(in) :: srcW, srcH
      integer, intent(in) :: dstW, dstH
      logical(kind=c_bool), intent(in) :: src(srcW, srcH)
      logical(kind=c_bool), intent(out) :: dst(dstW, dstH)

      integer :: i, j
      real :: xR, yR
      integer :: srcX, srcY

      if (dstW .le. 0) return
      if (dstH .le. 0) return

      xR = real(srcW)/real(dstW)
      yR = real(srcH)/real(dstH)

      do j = 1, dstH
         do i = 1, dstW
            ! do concurrent(j=1:dstH, i=1:dstW)
            srcX = max(1, floor(i*xR))
            srcY = max(1, floor(j*yR))
            dst(i, j) = src(srcX, srcY)
            ! end do
         end do
      end do
   end subroutine resizeMask

   function get_max_threads() result(max_threads)
      use omp_lib

      integer :: max_threads

      ! get #physical cores (ignore HT)
      max_threads = min(OMP_GET_MAX_THREADS(), get_physical_cores())

      ! libcpuid does not seem to recognise Apple Silicon yet and returns 0 !!!
      if (max_threads .eq. 0) then
         max_threads = OMP_GET_MAX_THREADS()
      end if

   end function get_max_threads
end module fits
