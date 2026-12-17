! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Compute the latitude and longitude of a polar stereographic grid
subroutine grps(xlat, xlon, ni, nj, pi, pj, d60, dgrw, hem)
    implicit none

    !> Number of points along the X axis
    integer, intent(in) :: ni
    !> Number of points along the Y axis
    integer, intent(in) :: nj
    !> Latitudes
    real, intent(out) :: xlat(ni, nj)
    ! Greater done Longitudes
    real, intent(out) :: xlon(ni, nj)
    !> X coordinates of the pole
    real, intent(in) :: pi
    !> Y coordinates of the pole
    real, intent(in) :: pj
    !> Distance in meters between the grid points at 60 degrees of latitude
    real, intent(in) :: d60
    !> Angle between the X axis and greenwhich meridian
    real, intent(in) :: dgrw
    !> Hemisphere: 1 for North, 2 for South
    integer, intent(in) :: hem

    external :: llfxy

    integer :: i, j
    real :: y, xla, xlo

    do j = 1, nj
        y = j - pj

        do i = 1, ni
            call llfxy(xla, xlo, i - pi, y, d60, dgrw, hem)
            xlat(i, j) = xla
            if (xlo < 0) xlo = xlo + 360.0
            xlon(i, j) = xlo
        end do
    end do
end
