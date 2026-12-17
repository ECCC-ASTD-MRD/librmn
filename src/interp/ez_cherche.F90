! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1991-2026 ECCC

!> \file


!> Find the index of the element equal or closest to "val"
integer function ez_cherche(val, tableau, nbelem)
    implicit none

    !> Value to search for
    real, intent(in) :: val
    !> Number of elements in array
    integer, intent(in) :: nbelem
    !> Sorted array in ascending order
    real, intent(in) :: tableau(nbelem)

    !> \ingroup ezscint

    integer :: debut, milieu, fin

    debut = 1
    fin = nbelem
    milieu = int((debut + fin) * 0.5)

    do while (milieu /= debut)
        if (val <= tableau(milieu)) then
              fin   = milieu
        else
              debut = milieu
        endif
        milieu = int((debut + fin) * 0.5)
    end do
    ez_cherche = milieu
end
