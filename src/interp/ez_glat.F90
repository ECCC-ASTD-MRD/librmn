! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1991-2026 ECCC

!> \file


!> Compute latitudes of a gaussian grid
subroutine ez_glat(latroots, groots, nj, hem)
    use rmn_base_const, only: rdtodg
    implicit none

    integer, intent(in) :: nj
    integer, intent(in) :: hem
    real, intent(out) :: latroots(*)
    real, intent(out) :: groots(*)

    !> \ingroup ezscint

    external dgauss

#include "ez_def_shared.h"

    integer :: j, npoly
    real :: temp

    if (hem .ne. GLOBAL) then
        npoly = nj * 2
    else
        npoly = nj
    endif
    call dgauss(npoly, groots, GLOBAL)

    do j = 1, npoly / 2
        temp = groots(j)
        groots(j) = groots(npoly + 1 - j)
        groots(npoly + 1 - j) = temp
    enddo

    if (hem .ne. NORD) then
        do j = 1, nj
            latroots(j) = 90.0 - rdtodg * acos(groots(j))
        enddo

    endif

    if (hem .eq. NORD) then
        do j = 1, nj
            latroots(j) = 90.0 - rdtodg * acos(groots(j + nj))
        end do
    endif
end
