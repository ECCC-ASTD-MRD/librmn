// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 1983-2026 ECCC

#include <stdint.h>
#include <rmn/rpnmacros.h>

void f77name(peek)(int32_t **adr,int32_t *indx, int32_t *val)
{
  int32_t *base;

  base = *adr;
  *val = base[*indx-1];
}
