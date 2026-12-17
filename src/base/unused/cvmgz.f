! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

      real function cvmgz(true,false,test)
      real true,false,test
      if (test .eq. 0.) then
         cvmgz = true
      else
         cvmgz = false
      endif
      return
      end
