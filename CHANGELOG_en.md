Librmn change log

[[_TOC_]]

# 20.1.0

## Breaks in backward compatibility

- The following functions have been deleted because of licence incompatibility.
  Functions from [fftw library](https://www.fftw.org/) should be used instead.
  - FFT91A
  - ffft_m4
  - setfft4
  - setfft_M4
  - ffft4
  - fft_M4
  - fft771
  - set77
  - ffft_m8
  - setfft8
  - setfft_M8
  - ffft8
  - fft_M8


# 20.0.1

## What's new

- IgnoreTypeKindRank.hf  It allows Fortran compilers to ignore the rank
type and kind of functions arguments in formal interfaces.  This is
especially useful when calling C functions that expect `void *`

- The code has been made more portable; home-brewed tools are no longer
required to build the library.  Building the library is now done with
[CMake](https://cmake.org/documentation/)

- Added an explicit interface for fnom and fclos.  Add the following
`#include <rmn/fnom.hf>` to use it.

- Added an explicit interface for MGI functions.  It can be used with
`#include <rmn/mgi.hf>`

- Added a new vertical coordinate type for IP1 (KIND=7) for depth
in meters below sea level

- Verbosity control is now managed through the [App](https://gitlab.science.gc.ca/RPN-SI/App) package and can be
controlled for the different components with the following methods:

  - C & Fortran:
     - previous=Lib_LogLevel(APP_LIB`[lib]`,"`[niveau]`")
     - previous=Lib_LogLevelNo(APP_LIB`[lib]`,`[niveau]`)

  - Environment:
     - export APP_VERBOSE_LIB`[lib]`=`[niveau]`

  - Where:
     - `[lib]` = RMN,FST,WB,GMM,VGRID or INTERPV
     - `[niveau]` = ERROR,WARNING,INFO,TRIVIAL,DEBUG,EXTRA or QUIET

## Breaks in backward compatibility

Version 20 is a major one and there has been a considerable code
cleanup done.  Obsolete functions and constructs have been removed.

- The case of file names will no longer be modified; capitalization in
file names will be kept as is.

- The following data types are no longer available.  Please use the
corresponding data types accessible via `#include <stdint.h>`

| Old      | New      |
| ---------| -------- |
| INT_32   |  int32_t |
| INT_64   |  int64_t |
| word     | uint32_t |
| wordint  |  int32_t |
| ftnfloat |    float |

- The `Amd64` macro was removed.  Where necessary, code should use
explicitly sized types such as `int32_t` or `int64_t`.

- The `string_copy` was deleted.  The standard C function `strncpy`
should be used instead.

- The Fortran function `longueur(str)` was deleted.  Fortran 90
introduced the `len_trim(str)` built-in function that should be used
instead.  For C code handling Fortran strings, `ftnStrLen(str, maxLen)`
can be used.

- The `tell` was deleted.  Please use the corresponding POSIX function:
`ftell`.

- The `CLIB_SUFFIX` was deleted.

- arch_specific.hf was deleted since it is now empty.

- Support for WIN32 has been removed.  The code has not been tested on
that platform for many years and was likely broken.

- Changed content of `IOPDATM`.  The function has been broken since U2 and
Operations will provide an alternate method to get run dates. In the meantime,
we only accept date in the `YYDDDHH` format as input.

- The environment variable `AFSISIO` does not exist anymore and is
replaced by `CMCCONST`. This variable is used to access the CMC constant
directory and the BURF tables.

- The `second()`, `_second()` et `__second()` functions which were used to
query the CPU time used have been deleted.  External tools exist for
retrieving that information or for profiling.

- All header files except the main one (`rmn.h`) have been moved to the
`rmn` sub-directory.  Therefore, you will have to fix the paths in the
`#include` directives.  For example, `#include <rpnmacros.h>` becomes
`#include <rmn/rpnmacros.h>`.

- The program librmn_version is not available anymore.  Information about
version, architecture and more can be retrieved through the `rmn-config`
script. ex: `rmn-config --version --arch`

- GMM is now available as a module (`rmn_gmm`) and is no longer made
available as multiple *.hf files.

- All the functions in DMMS are obsolete and should no longer be used:
    - memoirc
    - dmmsdbg
    - dmmsnabt
    - hpalloc
    - hpdeallc
    - ca_alloc
    - ca_deallc
    - memoirh
    - memoir

- All the following functions have already been removed from the library
since we expect that they are already no longer used.
    - VMM
    - BMF
        - bmf_catalog
        - bmf_char2i
        - bmf_i2char
        - bmf_clear
        - bmf_connect
        - bmf_error
        - bmf_get
        - bmf_get2
        - bmf_geth
        - bmf_gobe
        - bmf_init
        - bmf_list
        - bmf_perturb
        - bmf_splitend
        - bmf_splithalo
        - bmf_splithole
        - bmf_splitinit
        - bmf_splitname
        - bmf_splitoptions
        - bmf_splitstart
        - bmf_splitwrall
        - bmf_splitwrite
        - bmf_splitwrite2
        - bmf_splitwriteh
        - bmf_splitwriteh2
        - bmf_splitwritex
        - bmf_splitwritex2
        - bmf_splitwritexy
        - bmf_splitwritexy2
        - bmf_splitwritey
        - bmf_splitwritey2
        - bmf_statfld
        - bmf_write
        - bmf_write2
    - lamineur
        - slabopt
        - slabini
        - slabig34
        - slabdsc
        - slabxtr
        - slabxtrf
        - slabxtr
        - slabend
    - Spectral
        - ALPAS8
        - ALPDL2
        - ALPDL8
        - ALPDR8
        - ALPNM8
        - EPSIL8
        - FASP8
        - GGASP0
        - GGASP8
        - GWAQD0
        - GWAQD8
        - PERM
        - SCOF2
        - SPAF8
        - SPAGG0
        - SPAGG8
    - twinbuffer
        - open_db_file
        - close_db_file
        - read_db_file
        - write_db_file
        - rewind_db_file
    - Base
        - AFIX
        - AFIX8
        - AMAX
        - AMEAN
        - AMIN
        - GDADCN
        - GDADGD
        - GDMPGD
        - GDSQRT
        - VPOLAGR
        - VPS
        - grid_to_grid
        - grid_to_grid_interp
        - grid_to_grid_coef
        - DEFVEC
        - FCONW
    - primitives
        - unstakw
        - stkmemw

### Finding deprecated functions in your code

The command below can help identify if your code uses deprecated
functions:

```
for fnctName in AFIX AFIX8 ALPAS8 ALPDL2 ALPDL8 ALPDR8 \
    ALPNM8 AMAX AMEAN AMIN DEFVEC EPSIL8 FASP8 FCONW GDADCN \
    GDADGD GDMPGD GDSQRT GGASP0 GGASP8 GWAQD0 GWAQD8 IOPDATM PERM \
    SCOF2 SLL SPAF8 SPAGG0 SPAGG8 SPS VLL \
    VPOLAGR VPS bmf_catalog bmf_char2i bmf_clear bmf_connect bmf_error \
    bmf_get bmf_get2 bmf_geth bmf_gobe bmf_i2char bmf_init bmf_list \
    bmf_perturb bmf_splitend bmf_splithalo bmf_splithole bmf_splitinit \
    bmf_splitname bmf_splitoptions bmf_splitstart bmf_splitwrall \
    bmf_splitwrite bmf_splitwrite2 bmf_splitwriteh bmf_splitwriteh2 \
    bmf_splitwritex bmf_splitwritex2 bmf_splitwritexy \
    bmf_splitwritexy2 bmf_splitwritey bmf_splitwritey2 bmf_statfld \
    bmf_write bmf_write2 ca_alloc ca_deallc close_db_file dmmsdbg \
    dmmsnabt grid_to_grid grid_to_grid_coef grid_to_grid_interp \
    hpalloc hpdeallc memoir memoirc memoirh open_db_file \
    read_db_file rewind_db_file slabdsc slabend slabig34 slabini \
    slabopt slabxtr slabxtr slabxtrf stkmemw unstakw write_db_file; do
    grepOut=$(grep --color=always -RinP "(?>\W)${fnctName}(?>\W)" | grep -v tests)
    if [[ -n "${grepOut}" ]]; then
        echo ${fnctName};
        echo "${grepOut}";
        echo "";
    fi
done
```


# 19.7.0
2020-12-23

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3,4, gpsc, gpscc2
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3,4, gpsc, gpscc2, EC network (Linux_x86-64)
- gnu-7.4.0 : ubuntu-18.04-amd64-64: ppp3,4, gpsc, gpscc2
- gnu-7.5.0 : ubuntu-18.04-amd64-64: EC network (Linux_x86-64)
- intel-19.0.3.199 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.5.281 : sles-15-skylake-64-xc50: daley, banting

## Notes

- fstd98/burp98.c
  Added fortran wrappers for fstdcheck and burpcheck.
  burpcheck can be used to check if a BURP file is valid.
  fstdcheck can be used to check FSTD file for corruption (ce0d2b81).
  Among the effects, if a std file has not been closed with fstfrm,
  the file header will not be updated; records information could be written,
  but the size given in the header will not reflect the reality if fstfrm
  has not been called. When handling a std file, fstdcheck (xdf/wa) can
  give the error message:
  `< *** ERROR #45 from module c_xdfcheck: File size does not match header information>.`
- interp/ez_lireEnrPositionnels.hc
  Remove deet, npas, nbits, and date from the grid information (9ddef959)


# 19.6.0
2020-08-12

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3,4, gpsc, gpscc2
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3,4, gpsc, gpscc2, EC network (Linux_x86-64)
- gnu-7.4.0 : ubuntu-18.04-amd64-64: ppp3,4, gpsc, gpscc2
- gnu-7.5.0 : ubuntu-18.04-amd64-64: EC network (Linux_x86-64)
- intel-19.0.5.281 : sles-15-skylake-64-xc50: daley, banting


# 19.6.0-b2
2020-07-20

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3,4
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3,4, EC network (Linux_x86-64)
- gnu-7.4.0 : ubuntu-18.04-amd64-64: ppp3,4,
- gnu-7.5.0 : ubuntu-18.04-amd64-64: EC network (Linux_x86-64)
- intel-19.0.5.281 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.5.281 : sles-15-amd64-64-xc50: transfer nodes (daley, banting)

## Notes

- The default compiler on XC50 changes from intel 19.0.3 to intel 19.0.5 to allow
  the use of "huge pages". Tests performed with GEM show a 10% improvement in
  execution times with 16M pages, a significant gain, and the results validate bit by bit.
- libmassv_p4 is renamed libmassv_p4.0.0 (semantic version format) with a default link libmassv.


# 19.6-beta
2020-04-20

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3,4
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3,4, EC network (Linux_x86-64)
- intel-19.0.3.199 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.3.199 : sles-15-amd64-64-xc50: transfer nodes (daley, banting)

## Notes

- `wkoffit.c`: Addition of codes (36, 37) to identify cmcarc files
- `WhiteBoard.c`: Suppression of version checking in the function wb_read


# 19.5
2019-10-25

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3, 4
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3, 4, ppp2-bionic, EC network (Linux_x86-64)
- intel-19.0.3.199 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.3.199 : sles-15-amd64-64-xc50: transfer nodes (daley, banting)
- intel-2016.1.156 : ubuntu-14.04: GPSC, ppp1, ppp2, EC network (Linux_x86-64)
- intel-2016.0.1.150 : sles-11-haswell-64-xc40 / sles-11-broadwell-64-xc40: Hare, Brooks
- intel-2016.0.1.150 : sles-11-amd64-64-xc40: transfer nodes (Hare, Brooks)

## Notes

- Recovery of c_baseio.c source code from 19.2 that works correctly for the case handling of file names by fnom


# 19.4
2019-10-18
Defective!

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3, 4
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3, 4
- intel-19.0.3.199 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.3.199 : sles-15-amd64-64-xc50: transfer nodes (daley, banting)

## Notes

- A file name case handling error introduced in librmn 019.3 in c_baseio.c used by ccard and fnom has been fixe


# 19.3
2019-10-15

## Supported platforms and compilers
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3, 4
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp3, 4
- intel-19.0.3.199 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.3.199 : sles-15-amd64-64-xc50: transfer nodes (daley, banting)

## Notes

- The RPN libraries (librmn, libgraph, rpncomm, ...) were compiled with code-tools v01.3,
  whose Compiler_rules no longer contain the -reentrancy = threaded -threads options that
  affected programs using OpenMP.
- Bug fix in subroutine jjulien.f which was giving a negative date value
- There is actually a problem in ccard due to a change in the processing logic of the file
  name when it contains a dot character `.`. To work around this problem, you can add a `.`
  dot at the end of the key provided to the ccard that precedes the file name, e.g:
  `DATA LISTE /'CLE1.','CLE2','CLE2', 'CLE3_','-','-'/`


# 19.2
2019-09-24

## Supported platforms and compilers
- intel-2016.1.156 : ubuntu-14.04: GPSC, ppp1, ppp2, EC network (Linux_x86-64)
- intel-2016.0.1.150 : sles-11-haswell-64-xc40 / sles-11-broadwell-64-xc40: Hare, Brooks
- intel-2016.0.1.150 : sles-11-amd64-64-xc40: transfer nodes (Hare, Brooks)
- intel-19.0.3.199 : ubuntu-18.04-amd64-64: ppp2-bionic, ppp3, 4
- intel-19.0.3.199 : ubuntu-18.04: EC network (Linux_x86-64)
- intel-19.0.3.199 : ubuntu-18.04-skylake-64: ppp3, 4
- intel-19.0.3.199 : sles-15-skylake-64-xc50: daley, banting
- intel-19.0.3.199 : sles-15-amd64-64-xc50: transfer nodes (daley, banting)

## Notes

- ezscint corrections:
  - Bug fix in fuction ez_gdrls (EliminerGrille) - Using "grid_index" added to _Grille structure
  - Bug fix for Y temporary axis value usied in ez_corrvecaunord
  - ez_corrvec_au_nord: Add temporary axis variables to make code readable
  - Bug fix for incorrect grid indices in ez_corrvec_au_nord
  - ez_corrvec_au_sud: Add temporary variables to make code readable in ez_calcnpolarwind.hc and ez_calcspolarwind.hc
  - Eliminating call to gdrls (potential source of bug). Little impact if not called
  - ez_check_xpndable.hc: New routine to evaluate whether a grid of type 'L' ou "'Z' sur 'L'" can be considered as a global one.
- Optimization level during libraries compilation: O2


# 19.0-beta
2019-05

## Supported platforms and compilers
- intel-2016.1.156 : ubuntu-14: gpsc, ppp1, ppp2 (Linux_x86-64), réseau EC (Stations de travail)
- intel-2016.0.1.150 : sles-11-haswell-64-xc40 / sles-11-broadwell-64-xc40: Hare, Brooks
- intel-2019.0.3.199 : réseau EC (Stations de travail Ubuntu-18), ppp2-bionic (Linux_x86-64), hpcr1-in, hpcr-2-in (Skylake)

## Notes

- Updated function system_time (base/system.F90)
- Use RSA key instead of DSA key in (primitives/md5.c)
- Bug correction in dmagtp2 (to remove incorrect initialization of variable tpr)
- Added new MSG_* functions (primitives/msg.F90)
- Added thread-safe code in interp (EZ) to produce librmn using pthread: librmnsharedPTHRD.so
- Added a new grid '+' (type LAT,LON (GEF))
- Bug correction for delta ip
- Add file truncation before file closing
- Bug correction in EZ when eliminating grids in memory (ez_eliminer_grille)
- Restore the routine crc32 private in order to avoid conflicts with zlib
- Restore old code for the packing and unpacking for datyp=4 (because of a bug in the new compaction for datyp=4)


# 16.2
2017-02

## Supported platforms and compilers
- intel-2016.1.156 : ubuntu-14: GPSC, ppp1, ppp2 (Linux_x86-64)
- intel/16.0.1.150 : sles-11-haswell-64-xc40 / sles-11-broadwell-64-xc40: Hare, Brooks

## Notes

- Correction to EZ in routine gdxywdval (memory overlap in calls) and gdllfxy (memory leak)


# 16.1
2017-01-20

## Supported platforms and compilers
- intel-2016.1.156 : ubuntu-14: GPSC, ppp1, ppp2 (Linux_x86-64)
- intel/16.0.1.150 : sles-11-haswell-64-xc40 / sles-11-broadwell-64-xc40: Hare, Brooks

## Notes

- Correction to convip to more properly handle invalid kinds
- Modifications to make the date handling routines (newdate, incdatr, etc) "thread safe"
- The introduction of calls to OpenMP functions (from the previous modifications) brings us
  to have to generate two versions of the library, one compiled with -openmp
  option (librmn_MP.a) and the other one without the option (librmn.a) in order to avoid
  requirement of adding -openmp option at load time when using librmn.a
- The librmn_MP.a library is not to be considered "thread safe". Only parts of codes
  like the FFT and the date handling functions are "thread safe".


# 16
2016-12-13

## Supported platforms and compilers
- intel-2016.1.156 : ubuntu-14: GPSC, ppp1, ppp2 (Linux_x86-64)
- intel/16.0.1.150 : sles-11-haswell-64-xc40 / sles-11-broadwell-64-xc40: Hare, Brooks

## Notes

- Correction to moduledate for treatment of dates in climate model runs
- A more complete treatment of mode 4 in constnt
- Reorganization and conversion of Fortran code from .ftn to .F
- Minor correction in xdfstat
- Correction in baseio, filepos function must return a long long
- Use of OpenMP in the vertical interpolator code
- Treatment of repetitive keys in ccard printouts
- Correction to the decoding of type 15 in convip_plus
- New functions to determine endianness and cpu type + addition of the interface with floating point status control
- Gossip_sock
  - Minor correction in a print format
  - Improvement of mgi_read and mgi_write functions
  - Replacement of write_stream by write_ft_nonblocking_socket to improve I/O
- FSTD
  - Corrections to the missing values code
  - Correction to buffer overflows in print statements
  - Addition of optional processing of grtyp in fst_edit_dir
  - Addition of error message for the compression of datyp IEEE when nbits > 32
  - Correction in treatment of a particular case with ip_val in fstlir
- GMM
  - Corrections in gmm_keys and gmm_shuffle + treatment of NaN initialization in gmm_create
  - Addition of gmm_delete and gmm_nkeys functions
- INTERPOLATORS
  - Correct inversed gaussian grids calculations (gdllfxy)
  - Correction in ez_llll2gd to ensure longitude is positive
  - Add allocation of work vector in ezwdint (seg fault)
- VERTICAL INTERPOLATORS
  - The one-dimensional (i.e. vertical) interpolation and extrapolation routines (Interp1D_*, Extrap1D_*) have been OpenMP enabled


# 15.2
2015-03-09

## Supported platforms and compilers
- intel13sp1u2, pgi1401 : ubuntu-10: Joule (AMD Opteron processor 6134) ubuntu-14: Einstein (Intel Xeon CPU E5-2660 v2)
- intel13sp1u2 : ubuntu-12: Mez (Intel Xeon CPU E5-2650 v2)
- pgi1401 : ubuntu-12: Turing (AMD Opteron processor 6174)

## Notes

- Libraries and utilities were recompiled with the flags `-fp-model precise`
  for the C code, `-fp-model source` for Fortran code
- Use of the HPCS domains under hpcs/201402/02 instead of hpcs/201402/01
- Support was added for the Ubuntu 14.04 platform with the intel13sp1u2 compiler
- The binaries for Ubuntu 10.04 are used for the RHEL-6.4 platform


# 15
2014-10

## Supported platforms and compilers
- pgi1401
- intel13sp1u2

## Notes

- Buffer overflow correction in a FSTD printing routine.
- BaseEZ Interpolator correction: corrected the type of argument in C routines (from Int to F2Cl)
- Corrections for the Intel compiler where there were crossed calls between
  Fortran and C involving a passed argument of type character
- Withdrawal of memoir, memoirh and memoir8 from the library (they can not function in 64bit mode)
- Re-write of the function second
- Revised convert_ip123
- Addition of code for register_dl_routines
- Improvements to fnom to increase the code strength


# 14
2014-02-28

## Supported platforms and compilers
- pgi9xx
- pgi1401
- intel13sp1

## Notes

- Additional EZ functions added to the interpolation package to support Yin-Yang grids (U grid)
- New package (MissingVal) of functions added to manipulate and treat missing values in RPN
  standard files as well as other types of files


# 13
2012-04-17

## Supported platforms and compilers
- pgi9xx

## Notes


- Corrections to the interpolation package
  - correction for grid recognition for both # and Y grids
- Correction for IEEE 32 bit compression
- Correction to mgi_write (gossip package) for character strings
- Correction to FSTD package for date computations when deet*npas > 32 bits
- Correction to extended date time stamp (for climate runs)


# 12
2010-07-20

## Supported platforms and compilers
- Linux/pgi9xx (Debian-Etch)
- Linux_x86-64/pgi9xx (Ubuntu 10.04)
- AIX/xlf12
- AIX-powerpc7/xlf13

## Notes

- Corrects the problem of revision 011 with the sequential standard file. Given the known problem with revision 011


# 11
2010-07-05

## Supported platforms and compilers
- Linux/pgi9xx (Debian-Etch)
- Linux_x86-64/pgi9xx (Ubuntu 10.04)
- AIX/xlf12

## Notes

- Addition of a General Memory Management software (GMM) in usage in the GEM model starting
  from version 4.1.1 and above.
- The bmf package is now integrated in RMNLIB 11
- Bug fixes to the interpolators (at the pole regions)
- Bug fixes to the bmf software
- Bug fixes to the gossip_sock software
- Bug fixes to the whiteboard software
- Opportunity to open up to 1024 standard files.
- Potential uses of extended date time stamps (year 0 to 10,000) in newdate, incdatr, difdatr for climate runs

# 10
2009-04-02

# 9
2008-10-09

# 8
2006-07-25
