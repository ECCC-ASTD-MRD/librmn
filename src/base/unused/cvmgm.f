! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

      real function cvmgm(true,false,test)
      real true,false,test
      if (test .lt. 0.) then
         cvmgm = true
      else
         cvmgm = false
      endif
      return
      end
