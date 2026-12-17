! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

      real function cvmgt(true,false,test)
      real true,false
      logical test
      if (test) then
         cvmgt = true
      else
         cvmgt = false
      endif
      return
      end
