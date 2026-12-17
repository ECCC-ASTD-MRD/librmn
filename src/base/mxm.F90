! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

! Routine on VAX to emulate CRAY SCILIB routine, MXM p. 4-22
! LIBRARY manual, implemented in VAX single precision.
subroutine mxm(a, nar, b, nac, c, nbc)
    integer, intent(in) :: nar, nac, nbc
    real, dimension(nar, nac), intent(in) :: a
    real, dimension(nac, nbc), intent(in) :: b
    real, dimension(nar, nbc), intent(out) :: c

    integer :: i, j, k

    do j = 1, nbc
        do i = 1, nar
            c(i,j) = 0.0
            do k = 1, nac
               c(i,j) = c(i,j) + a(i,k) * b(k,j)
            end do
        end do
    end do

end
