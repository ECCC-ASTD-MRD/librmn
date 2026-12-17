// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 1991-2026 ECCC

#include <stdint.h>
#include <stdlib.h>

#include <rmn/rpnmacros.h>

//! Fortran wrapper around the exit function
void f77name(qqexit) (int32_t *val)
{
    exit(*val);
}

