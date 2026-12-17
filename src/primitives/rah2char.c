// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2000-2026 ECCC

//! \file


#include <stdint.h>
#include <stdio.h>

#include <App.h>
#include <rmn/rpnmacros.h>


//! Decode string from integer
void f77name(rah2char)(
    //! [out] Output string
    char *chaine,
    //! [in] Input integer
    int32_t *f_entier,
    //! [in] Number of characters
    const int32_t * const f_nc,
    //! [in] String length (implicit Fortran parameter)
    F2Cl lng
) {
    int nc = *f_nc;
    int entier = *f_entier;

    if (nc > lng) {
        Lib_Log(APP_LIBRMN, APP_ERROR, "%s: nc(%d) > lng(%d) using lng\n", __func__, nc, lng);
        nc = lng;
    }
    for (int i = 0; i < nc; i++) {
        entier <<= ((8 * sizeof(entier)) - (nc * 8));
        *chaine = (entier >> (8 * sizeof(entier) - 8)) & 0xFF;
        entier <<= 8;
        chaine++;
    }
}


void f77name(char2rah)(char *chaine, int32_t *entier, const int32_t * const f_nc, F2Cl lng){
    int nc = *f_nc;

    if (nc > lng) {
        Lib_Log(APP_LIBRMN, APP_ERROR, "%s: nc(%d) > lng(%d) using lng\n", __func__, nc, lng);
        nc = lng;
    }

    for (int i = 0; i < nc; i++) {
        *entier <<= 8;
        *entier |= chaine[i];
    }
}
