! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

      real function cvmgn(true,false,test)
      real true,false,test
      if (test .ne. 0.) then
         cvmgn = true
      else
         cvmgn = false
      endif
      return
      end
