// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 1994-2026 ECCC

#include <stdlib.h>

#include "rmn/ezscint.h"
#include <rmn/f_ezscint.h>
#include "ez_funcdef.h"
#include "base/base.h"


void f77name(ezgfllfxy)(
    float * const lonp,
    float * const latp,
    const float * const lon,
    const float * const lat,
    float * const r,
    float * const ri,
    const int32_t * const npts,
    const float * const xlat1,
    const float * const xlon1,
    const float * const xlat2,
    const float * const xlon2
) {
    c_ezgfllfxy(lonp, latp, lon, lat, r, ri, npts, xlat1, xlon1, xlat2, xlon2);
}


void c_ezgfllfxy(
    float * const lonp,
    float * const latp,
    const float * const lon,
    const float * const lat,
    float * const r,
    float * const ri,
    const int32_t * const npts,
    const float * const xlat1,
    const float * const xlon1,
    const float * const xlat2,
    const float * const xlon2
) {
    int32_t trois = 3;

    float * const cart = (float *) malloc(3 * *npts * sizeof(float));
    float * const carot = (float *) malloc(3 * *npts * sizeof(float));

    f77name(ez_crot)(r, ri, xlon1, xlat1, xlon2, xlat2);
    f77name(ez_lac)(cart, lon, lat, npts);
    f77name(mxm)(ri, &trois, cart, &trois, carot, npts);
    f77name(ez_cal)(lonp, latp, carot, npts);

    free(cart);
    free(carot);
}
