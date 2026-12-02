#!/bin/bash

build_dir=$1 # Needed to find librmn.so

export CMCCONST=/home/smco502/datafiles/constants
export ATM_MODEL_DFILES=/fs/ssm/eccc/mrd/rpn/MIG/GEM/d/gem-data/gem-data_4.2.0/gem-data_4.2.0_all/share/data/dfiles

. r.load.dot /home/sici000/ords/ci_bootstrap/rpnpy/3.0.0

# Make the files available as a package
export PYTHONPATH=$(cd -P $(dirname $0)/../python/ && pwd):$PYTHONPATH
export LD_LIBRARY_PATH=${build_dir}${LD_LIBRARY_PATH:+:${LD_LIBRARY_PATH}}
echo "PYTHONPATH=${PYTHONPATH}"

# NOTE: These three checks are mainly to help me find mistakes made modifying
# this file (for example mistakes in changing the path of rpnpy or setting the
# build dir)
if ! python3 -c "import rpnpy.version" ; then
    echo "Failed test importing rpnpy.version"
    exit 1
fi
if ! python3 -c "import rpnpy.librmn.all as rmn" ; then
    echo "Failed import rpnpy.librmn.all as rmn"
    exit 1
fi
if ! [[ -e ${build_dir}/librmn.so ]] ; then
    echo "${build_dir}/librmn.so does not exist"
    exit 1
fi


rpnpy_librmn_dir=$(cd -P $(dirname $0)/../python/rpnpy_librmn_impl && pwd)

had_failures=0
for f in __init__.py app.py app_const.py base.py burp.py burp_const.py const.py fstd98.py grids.py interp.py ; do
    file=${rpnpy_librmn_dir}/${f}
    printf "Running doctests from ${f}"
    if python3 ${file} ; then
        printf "\e[1;32m ... success\e[0m\n"
    else
        printf "\e[1;31m $f: ... failure\e[0m\n"
        had_failures=1
    fi
done

exit $had_failures

