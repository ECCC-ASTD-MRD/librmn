! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1991-2026 ECCC

!> \file


!> Bicubic interpolation of points from a regular grid
subroutine ez_rgdint_3_nw(zo, px, py, npts, z, ni, j1, j2)
    use iso_fortran_env, only: real64
    use interp_mod, only: cubic
    implicit none

    !> Number of points to interpolate
    integer, intent(in) :: npts
    !> First dimension of source grid
    integer, intent(in) :: ni
    !> Start index of the second dimension of the source grid
    integer, intent(in) :: j1
    !> End index of the second dimension of the source grid
    integer, intent(in) :: j2
    !> Interpolated values
    real, intent(out) :: zo(npts)
    !> X positions where to interpolate
    real, intent(in) :: px(npts)
    !> Y positions where to interpolate
    real, intent(in) :: py(npts)
    !> Source grid values
    real, intent(in) :: z(ni, j1:j2)

    !> \ingroup ezscint

    !     *   *   *   *
    !
    !     *   *   *   *
    !           #        ==>   pt (x, y)
    !     *  (=)  *   *  ==> = pt (iind, jind)
    !
    !     *   *   *   *

    integer :: n, i, j
    real(kind = real64) :: y1, y2, y3, y4
    real(kind = real64) :: dx, dy

    do n = 1, npts
        i = min(ni-2, max(2, ifix(px(n))))
        j = min(j2-2, max(j1+1, ifix(py(n))))

        dx = px(n) - i
        dy = py(n) - j

        y1 = cubic(dble(z(i-1, j-1)), dble(z(i  , j-1)), dble(z(i+1, j-1)), dble(z(i+2, j-1)), dx)
        y2 = cubic(dble(z(i-1, j  )), dble(z(i  , j  )), dble(z(i+1, j  )), dble(z(i+2, j  )), dx)
        y3 = cubic(dble(z(i-1, j+1)), dble(z(i  , j+1)), dble(z(i+1, j+1)), dble(z(i+2, j+1)), dx)
        y4 = cubic(dble(z(i-1, j+2)), dble(z(i  , j+2)), dble(z(i+1, j+2)), dble(z(i+2, j+2)), dx)

        zo(n) = real(cubic(y1, y2, y3, y4, dy))
    enddo
end
