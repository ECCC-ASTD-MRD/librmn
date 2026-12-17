! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Mirror matrix along second dimension
subroutine permut(z, ni, nj)
    implicit none

    !> First dimension
    integer, intent(in) :: ni
    !> Second dimension
    integer, intent(in) :: nj
    !> Matrix
    real, intent(inout) :: z(ni, nj)

    integer :: i, j
    real :: t

    do j = 1, nj / 2
        do i = 1, ni
            t = z(i, nj + 1 - j)
            z(i, nj + 1 - j) = z(i, j)
            z(i, j) = t
        end do
    end do
end
