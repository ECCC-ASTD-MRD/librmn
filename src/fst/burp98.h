// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2022-2026 ECCC

#ifndef BURP98_H
#define BURP98_H

#include "qstdir.h"

void build_burp_prim_keys(burp_record *brpk, uint32_t *keys, burp_record *mask, uint32_t *mskkeys, int index, int mode);
void build_burp_info_keys(uint32_t * const buf, uint32_t * const keys, const int index, const int mode);
int c_burpcheck(const char *filePath);

#endif
