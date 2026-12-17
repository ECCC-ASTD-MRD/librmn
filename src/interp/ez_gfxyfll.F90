! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1994-2026 ECCC

!> \file


!> Compute a latitude and longitude on the true earth from a x and y coordinate on a rotated latitude/longitude frame of reference.
subroutine ez_gfxyfll(lonp, latp, lon, lat, n, xlat1, xlon1, xlat2, xlon2)
    implicit none

    !> Number of points
    integer, intent(in) :: n
    !> Longitude on the unrotated coordinate system corresponding to the point (lat, lon) of the rotated coordinate system
    real, intent(in) :: lonp(n)
    !> Latitude on the unrotated coordinate system corresponding to the point (lat, lon) of the rotated coordinate system
    real, intent(in) :: latp(n)
    !> Longitude on the rotated spherical coordinate system
    real, intent(out) :: lon(n)
    !> Latitude on the rotated spherical coordinate system
    real, intent(out) :: lat(n)
    !> Latitude on the unrotated coordinate system corresponding to the point (lat, lon)=(0, 180) of the rotated coordinate system
    real, intent(in) :: xlat1
    !> Longitude on the unrotated coordinate system corresponding to the point (lat, lon)=(0, 180) of the rotated coordinate system
    real, intent(in) :: xlon1
    !> Longitude on the unrotated coordinate system corresponding to a point (lat, lon) located on the equator of the rotated coordinate system
    real, intent(in) :: xlat2
    !> Latitude on the unrotated coordinate system corresponding to a point (lat, lon) located on the equator of the rotated coordinate system
    real, intent(in) :: xlon2

    !> \ingroup ezscint

    real :: r(3, 3), ri(3, 3)

    call ezgfxyfll(lonp, latp, lon, lat, r, ri, n, xlat1, xlon1, xlat2, xlon2)
end
