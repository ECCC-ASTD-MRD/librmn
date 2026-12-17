! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

      real function cvmgp(true,false,test)
      real true,false,test
      if (test .ge. 0.) then
         cvmgp = true
      else
         cvmgp = false
      endif
      return
      end
