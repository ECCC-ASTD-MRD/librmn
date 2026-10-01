
build_dir=$1 # Needed to find librmn.so

export CMCCONST=/home/smco502/datafiles/constants
export ATM_MODEL_DFILES=/fs/ssm/eccc/mrd/rpn/MIG/GEM/d/gem-data/gem-data_4.2.0/gem-data_4.2.0_all/share/data/dfiles
. ssmuse-sh -d /home/phc001/site7/ssm/rpnpy-common_1.0.0_all

# Make the files available as a package
export PYTHONPATH=$(cd -P $(dirname $0)/../python/ && pwd):$PYTHONPATH

export LD_LIBRARY_PATH=${build_dir}${LD_LIBRARY_PATH:+:${LD_LIBRARY_PATH}}

rpnpy_librmn_dir=$(cd -P $(dirname $0)/../python/rpnpy/librmn && pwd)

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

