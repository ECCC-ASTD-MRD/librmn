! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1990-2026 ECCC

!> \file


!> Compute spherical coordinates from cartesian coordinates
subroutine ez_cal(lon, lat, xyz, n)
    implicit none

    integer, intent(in) :: n
    real, intent(in) :: xyz(3, n)
    real, intent(out) :: lon(n), lat(n)

    !> \ingroup ezscint

    real, parameter :: rad = 180.0 / acos(-1.00)
    integer i

        do i = 1, n
            lat(i) = asin(max(-1.00, min(1.0, xyz(3, i)))) * rad
            lon(i) = atan2( xyz(2, i), xyz(1, i) ) * rad
            lon(i) = amod( lon(i), 360.0 )
            if (lon(i) < 0.0) lon(i) = lon(i) + 360.0
    end do
end 
