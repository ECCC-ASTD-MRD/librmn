! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1994-2026 ECCC


!> \file


!> Compute a latitude and longitude on the true earth from x and y coordinates on a rotated latitude/longitude frame of reference.
subroutine ez_gfllfxy(lonp, latp, lon, lat, n, xlat1, xlon1, xlat2, xlon2)
    implicit none

    !> Number of points
    integer, intent(in) :: n
    !> Longitude on the unrotated coordinate system corresponding to the point (lat,lon) of the rotated coordinate system
    real, dimension(n), intent(out) :: lonp
    !> Latitude on the unrotated coordinate system corresponding to the point (lat,lon) of the rotated coordinate system
    real, dimension(n), intent(out) :: latp
    !> Longitude on the rotated spherical coordinate system
    real, dimension(n), intent(in) :: lon
    !> Latitude on the rotated spherical coordinate system
    real, dimension(n), intent(in) :: lat
    !> Latitude on the unrotated coordinate system corresponding to the point (lat,lon)=(0,180) of the rotated coordinate system
    real, intent(in) :: xlat1
    !> Longitude on the unrotated coordinate system corresponding to the point (lat,lon)=(0,180) of the rotated coordinate system
    real, intent(in) :: xlon1
    !> Latitude on the unrotated coordinate system corresponding to a point (lat,lon) located on the equator of the rotated coordinate system
    real, intent(in) :: xlat2
    !> Latitude on the unrotated coordinate system corresponding to a point (lat,lon) located on the equator of the rotated coordinate system
    real, intent(in) :: xlon2

    !> \ingroup ezscint

    real, dimension(3,3) :: r, ri

    call ezgfllfxy(lonp, latp, lon, lat, r, ri, n, xlat1, xlon1, xlat2, xlon2)
end

