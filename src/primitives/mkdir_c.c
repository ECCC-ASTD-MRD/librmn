// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2008-2026 ECCC

#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>

#include <App.h>
#include <rmn/rpnmacros.h>

int32_t f77name(mkdir_c)(
    const char * const filename,
    F2Cl lng1
) {
    char fname[4097];

    if (lng1 > 4096) {
        Lib_Log(APP_LIBRMN,APP_ERROR,"%s: file name > 4096 char\n",__func__);
        return((int32_t) -1);
    }
    int llng1 = lng1;
    while (filename[llng1 - 1] == ' ' && llng1 > 0) llng1--;
    strncpy(fname, filename, llng1);
    fname[llng1] = '\0';
    int rcode = mkdir(fname, 0777);
    if (rcode == -1) perror("mkdir_c error");
    return (int32_t)rcode;
}
