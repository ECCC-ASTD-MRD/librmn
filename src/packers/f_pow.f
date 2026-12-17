! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1997-2026 ECCC

      real(kind = real64) FUNCTION f_pow(base,i)
          use rmn_common
      real(kind = real64) :: base
      integer i
      f_pow = base**i
      return
      end

