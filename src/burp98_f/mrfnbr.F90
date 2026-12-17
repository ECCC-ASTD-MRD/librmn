! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get the number of records in the file
integer function mrfnbr( iun )
    use rmn_burp, only: nstatmax
    implicit none

    !> Unit number
    integer, intent(in) :: iun

    integer, external :: xdfsta

    integer :: stat(nstatmax), prii, auxx
    character(len = 4) :: appl, versn

    mrfnbr = -1

    mrfnbr = xdfsta(iun, stat, nstatmax, prii, 0, auxx, 0, versn, appl)
    if(mrfnbr >= 0) mrfnbr = stat(12)
end
