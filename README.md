rmnlib is a library of functions for numerical weather prediction used
primarily by Environment and Climate Change Canada.

Its main components are Standard RPN files and the EZ interpolator.


## Documentation
  * [Full documentation accessible from the Internet](https://hpfx.collab.science.gc.ca/~sixf000/doc/rmn/)
  * [Full documentation accessible at ECCC](https://goc-dx-u3.science.gc.ca/~sixf000/doc/rmn/)

### Components
  * [Standard files](src/fst/README.md)
  * [Extended metadata](src/Meta/README.md)
  * [Grids](https://gitlab.science.gc.ca/RPN-SI/georef/-/tree/dev/doc/grids?ref_type=heads)
  * [FST24 Python interface](python/rmn/README.md)

## Getting the code

The project is hosted at https://gitlab.science.gc.ca/RPN-SI/librmn
The code is available via Git at the following locations:
  * On ECCC network: git@gitlab.science.gc.ca:RPN-SI/librmn.git
  * For users outside ECCC: https://github.com/ECCC-ASTD-MRD/librmn.git

`cmake_rpn` is included as a git submodule, as well as the `json-c` and
`udunits2` dependencies.  Please clone with the `--recursive` option or run
`git submodule update --init --recursive` in the git repo after having
cloned.


## Installation instructions

### Dependencies

- [Expat](https://libexpat.github.io/) is a dependency of udunits2 and must be
available with its include files.

### Create a directory for compilation
```
mkdir $build_dir_path
cd $build_dir_path
```

### Build setup

Options to configure compilation must be added with the `-D` prefix when
calling the `cmake` command.

`CMAKE_BUILD_TYPE`
: `(Release|RelWithDebInfo|Debug)` Compilation mode. Default: `RelWithDebInfo`

`CMAKE_INSTALL_PREFIX`
: Directory path for installation (`make install`)

`COMPILER_SUITE`
: `(gnu|intel|nvhpc|...)` Compiler suite to be used. On ECCC systems,
the compiler loaded will be used.  If the ECCC-specific environment variables are not
not found, the default is `gnu`.

`WITH_OMPI`
: `(TRUE|FALSE)` Indicates whether OpenMP/MPI support is enabled.  Default: `TRUE`

`WITH_DOC`
: `(TRUE|FALSE)` Indicates whether the code documentation should be generated.  Default: `FALSE`

### Compilation example
```
cmake \
    -DCMAKE_INSTALL_PREFIX=$install_dir_path \
    -DWITH_OMPI=FALSE \
    $src_dir_path
make -j $a_resonable_number
make install
```

### Compilation in ECCC environment

CMake scripts from `cmake_rpn` will automatically detect the compiler loaded
via the `EC_ARCH` environment variable.  It is therefore not necessary to
explicitly specify the compiler suite to use (`-DCOMPILER_SUITE=...`).  
However, you must load the desired compiler before performing the build
configuration.

Load the right environment, depending on the architecture you need.  This
will load the specified compiler and its parameters, and set the
`EC_CMAKE_MODULE_PATH` variable for the `cmake_rpn` modules.

- Example for ppp7/sc7 and graniterapids specific architecture:

```
. r.load.dot mrd/rpn/code-tools/latest/env/rhel-9-graniterapids-64@inteloneapi-2025.1.0
```

- Example for generic architecture on ppp7/sc7:

```
. r.load.dot mrd/rpn/code-tools/latest/env/rhel-9-amd64-64@inteloneapi-2025.1.0
```

- Example for GNU on any architecture:

```
. r.load.dot mrd/rpn/code-tools/latest/env/gnu
```

### Example of compiling the alpha branch on a system outside ECCC:
```bash
git clone -b alpha https://github.com/ECCC-ASTD-MRD/librmn.git
cd librmn
git submodule update --init --recursive
cd ..
mkdir librmn_build
cd librmn_build
cmake ../librmn -DCMAKE_INSTALL_PREFIX=~/opt/
make -j4 install
```

### Documentation

A `doc` target is created by cmake to generate documentation. This, however, requires
Doxygen and graphviz, as well as adding the `WITH_DOC` option at compile time.
```
make doc
```

### Change of compiler

Since the library of functions contains a Fortran module, it must use the
same compiler that produced the library for the client applications.

So, you have to clean the compilation directory and re-execute the
compilation instructions specifying a different installation directory
(`-DCMAKE_INSTALL_PREFIX=$install_dir_path`).


## Usage in a client application with CMake

Librmn provides multiple targets:
- `rmn-static`
- `rmn-shared`

Additionally, if MPI and OpenMP were found and enabled, the following targets
will also be available:
- `rmn-ompi-static`
- `rmn-ompi-shared`

When loading the librmn package in your client application,
one of the following components may be specified:
`find_package(rmn REQUIRED COMPONENT <static|shared>)`

These components are mutually exclusive.

Based on the requested component, aliases will be created to the static or
shared targets:
- `rmn::rmn`
- `rmn::rmn-ompi` (if available)

Regardless of the requested component, targets both for static and shared will
be available. If no component was specified (`find_package(rmn REQUIRED)`),
the aliases will point to the static targets.


### Example of use in a client application

We have developed a very simple example of an application using librmn.  It
can be used as a reference to build a CMake project that uses librmn.

It can be consulted at the following addresses:
- [https://gitlab.science.gc.ca/RPN-SI/librmn-client-example](https://gitlab.science.gc.ca/RPN-SI/librmn-client-example) (On ECCC network)
- [https://github.com/ECCC-ASTD-MRD/librmn-client-example](https://github.com/ECCC-ASTD-MRD/librmn-client-example) (Public)

The static version of the library will be the one used by default when
searching for the rmn package, unless specified. Examples:

```
find_package(rmn [version] REQUIRED)
find_package(rmn [version] REQUIRED COMPONENTS shared)
```
