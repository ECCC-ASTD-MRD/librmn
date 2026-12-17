// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2026-2026 ECCC

#include <stdlib.h>
#include <App.h>
__attribute__ ((constructor)) int32_t RMN_Init()
{

    /*
     * Assuming python packages are provided through PYTHONPATH we want to make
     * sure that if this library is used, then importing rpnpy.librmn will
     * find the files from this repo.
     *
     * Suppose we have (OK scenario)
     * - load rpnpy 2.3.0
     * - load this package
     * this gives a PYTHONPATH that looks like `<this package>:<rpnpy-2.3.0>`
     * and import rpnpy.librmn.all will take the one from this package because
     * it is earlier in PYTHONPATH: GOOD.  The value of ${rpnpy_version} will
     * still be 2.3.0 and this function will print a warning.
     *
     * Suppose we have (Bad scenario)
     * - load this package
     * - load rpnpy 2.3.0
     * then PYTHONPATH will be <rpnpy-2.3.0>:<this-package> and `import
     * rpnpy.librmn` will import the one from rpnpy 2.3.0.
     *
     * Ideal scenario: load this package and rpnpy 3.0.0 in any order: since
     * rpnpy 3.0.0 does not provide an rpnpy.librmn, the order doesn't matter.
     *
     * If multiple versions of rpnpy are loaded
     *
     * Detected:
     *     - load rpnpy 3.0.0 (sets ${rpnpy_version} to 3.0.0
     *     - load rpnpy 2.3.0 (sets ${rpnpy_version} to 2.3.0
     * and at runtime we will get a warning when librmn.so is loaded regardless
     * of when librmn is loaded.
     *
     * Not detected:
     *     - load rpnpy 2.3.0 (sets ${rpnpy_version} to 2.3.0
     *     - load rpnpy 3.0.0 (sets ${rpnpy_version} to 3.0.0
     * at runtime, the value of ${rpnpy_version} will be 3.0.0 so the warning
     * will not be displayed.  In this situation, what gets imported on
     * `import rpnpy.librmn` will depend on when librmn was loaded:
     * - load librmn
     * - load rpnpy 2.3.0
     * - load rpnpy 3.0.0
     * This is bad because the rpnpy package from librmn will be last in
     * PYTHONPATH and the rpnpy.librmn from rpnpy 2.3.0 will be loaded.  Even
     * though rpnpy 3.0.0 was loaded last, it does not provide an rpnpy.librmn
     * so the search will continue along the entries in PYTHONPATH and find the
     * one from rpnpy 2.3.0 before finding the one from librmn.
     *
     * We don't get a warning from the last problem because we loaded rpnpy
     * 3.0.0 after loading 2.3.0.  But if that is the condition for getting the
     * problem, it means that a check for this situation can be done in the
     * loading for rpnpy 2.3.0
     */
    char *rpnpy_version = getenv("rpnpy_version");
    if(rpnpy_version != NULL){
        switch(rpnpy_version[0]){
            case '2': Lib_Log(APP_LIBRMN, APP_WARNING, "\n\tYou have an older version of python-rpn (%s) in your environment.\n\tLibrmn now provides the rpnpy.librmn subpackage of rpnpy which may get shadowed by the the ones from rpnpy %s.  We recommend you use rpnpy 3+ see ...\n\n", rpnpy_version, rpnpy_version); break;
        }
    }
    return 0;
}
