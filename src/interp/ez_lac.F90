! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1990-2026 ECCC

!> \file


!> Transformation from a set of points (lat,lon) in the spherical coordinate system to cartesian space
subroutine ez_lac(xyz, lon, lat, nbpts)
    implicit none

    !> Number of points
    integer, intent(in) :: nbpts
    !> Coordinates in cartesian space
    real, dimension(3, nbpts), intent(out) :: xyz
    !> Longitudes in spherical coordinates
    real, dimension(nbpts), intent(in) :: lon
    !> Latitudes in spherical coordinates
    real, dimension(nbpts), intent(in) :: lat

    !> \ingroup ezscint

    real, parameter :: dar = acos(-1.0) / 180.0
    integer :: i
    real :: cosdar

    do i = 1, nbpts
        cosdar = cos(dar * lat(i))
        xyz(1,i) = cosdar * cos(dar * lon(i))
        xyz(2,i) = cosdar * sin(dar * lon(i))
        xyz(3,i) = sin(dar * lat(i))
    end do
end subroutine
