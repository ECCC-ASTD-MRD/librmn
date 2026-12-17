! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get the size of the longest record in the file
integer function mrfmxl( iun )
    use rmn_burp, only: unites
    implicit none

    !> Unit number
    integer, intent(in) :: iun

    ! For BITMOT
#include <ftnmacros.hf>

    integer, external :: xdfsta
    integer :: stat(6), pridef, auxdef
    character(len = 4) :: versn, appl

    mrfmxl = xdfsta(iun, stat, 6, pridef, 0, auxdef, 0, versn, appl)

    if (mrfmxl < 0) return

    ! obtenir la longueur de stat(6) et la convertir en mots-hote
    mrfmxl = stat(6) * unites / BITMOT
end
