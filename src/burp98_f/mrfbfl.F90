! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get the size of the biggest record in a burp file
integer function mrfbfl( iun )
    implicit none

    !> File unit number
    integer, intent(in) :: iun

    integer, external :: mrfmxl

    mrfbfl = mrfmxl(iun) + 10
end
