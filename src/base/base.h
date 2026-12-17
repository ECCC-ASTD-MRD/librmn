// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2023-2026 ECCC

#ifndef RMN_BASE_BASE_H__
#define RMN_BASE_BASE_H__

#include <rmn/rpnmacros.h>

#include "rmn/base.h"

void f77name(grll)(
    float * const lat,
    float * const lon,
    const int32_t * const ni,
    const int32_t * const nj,
    const float * const xlat00,
    const float * const xlon00,
    const float * const dlat,
    const float * const dlon
);
void f77name(grps)(
    float * const lat,
    float * const lon,
    const int32_t * const ni,
    const int32_t * const nj,
    const float * const  pi,
    const float * const pj,
    const float * const d60,
    const float * const dgrw,
    const int32_t * const hem
);
void f77name(mxm)(
    const float * const a,
    const int32_t * const nar,
    const float * const b,
    const int32_t * const nac,
    float * const c,
    const int32_t * const nbc
);

#endif // RMN_BASE_BASE_H__
