// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2024-2026 ECCC

#include "rmn/fst24_record.h"

fst_record get_default_fst_record(void) {
    // Used to get a default fst record and by the __new__() method
    // of the fst_record class
    return default_fst_record;
}
