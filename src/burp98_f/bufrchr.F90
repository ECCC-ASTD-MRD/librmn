! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Find the index of an element in an array
integer function bufrchr(elem, tableau, nele)
    implicit none

    !> Id of the element to find
    integer, intent(in) :: elem
    !> Number of elements in the array
    integer, intent(in) :: nele
    !> Sorted array of elements
    integer, intent(in) :: tableau(3, nele)

    !> \return Index of the element in the array or -1 if not found

    integer :: fin, debut, milieu

    bufrchr = -1
    debut = 0
    fin = nele + 1
    milieu  = (debut + fin) / 2

    do while (debut /= milieu)
        if (elem == tableau(1, milieu)) then
            bufrchr = milieu
            return
        else
            ! Continue the binary search
            if (elem > tableau(1, milieu)) then
                debut = milieu
            else
                fin = milieu 
            endif
            milieu  = (debut + fin) / 2
        endif
    end do
end
