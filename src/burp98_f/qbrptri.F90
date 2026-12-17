! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Sort element table
subroutine qbrptri(tableau, ni, nj)
    implicit none

    !> First array dimension
    integer, intent(in) :: ni
    !> Second array dimension
    integer, intent(in) :: nj
    !> Array to sort
    integer, intent(inout) :: tableau(ni, nj)

    integer :: i, j, k, m, num

    m = nj
    !> \todo Implement this without goto
 10   if(m .gt. 1) then
         m = (m + 2) / 3
         do 40 i = m + 1, nj
            do j = i, m + 1, -m
               if (tableau(1, j - m) .lt. tableau(1, j)) go to 40
               do k = 1, ni
                  num = tableau(k, j)
                  tableau(k, j) = tableau(k, j - m)
                  tableau(k, j - m) = num
               end do
            end do
 40         continue
         go to 10
      endif
end
