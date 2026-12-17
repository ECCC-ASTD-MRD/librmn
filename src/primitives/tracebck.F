! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1992-2026 ECCC

      subroutine tracebck
#if defined (_AIX)
      call xl__trbk()
#else
      print *,' <<<<< TRACEBACK >>>>>'
#endif
      return
      end
