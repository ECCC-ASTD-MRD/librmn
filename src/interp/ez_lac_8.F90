! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1990-2026 ECCC


!**s/r ez_lac transformation from a set of points (lat,lon) in the spherical
!             coordinate system to cartesian space
!
      subroutine ez_lac_8( xyz,lon,lat,n)
          use rmn_common
      implicit none
      integer, intent(in) :: n
      real(kind = real64), intent(out) :: xyz(3,n)
      real(kind = real32), intent(in)  :: lon(n),lat(n)
!
!author michel roch - april 90
!
!revision
!       001 - michel roch - feb 94 - repackaging for integration in rmnlib
!
!arguments
!    out    xyz     - coordinates in cartesian space
!    in     lon     - longitudes in spherical coordinates
!           lat     - latitudes  in spherical coordinates
!           n       - dimension of the fields
!
!*

      integer i
      real dar, cosdar
      dar = acos(-1.)/180.
!
      do 30 i=1,n
!!!!JP
         cosdar=cos(dar*lat(i))
         xyz(1,i)=cosdar*cos(dar*lon(i))
         xyz(2,i)=cosdar*sin(dar*lon(i))
         xyz(3,i)=sin(dar*lat(i))
 30   continue
!
      return
      end
