// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 1997-2026 ECCC

#define powerSpan 65
#define MAX_RANGE 1.0e+38
static double powerOf2s[powerSpan];
static int powerOf2sInitialized = 0;

#define FLOAT_TYPE double
#include "compact.tmplc"
#undef FLOAT_TYPE

#define FLOAT_TYPE float
#include "compact.tmplc"
#undef FLOAT_TYPE
