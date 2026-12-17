! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1990-2026 ECCC

!**s/r qqqvrotf2 - rotation of the rotated components of the wind to the
!                  non-rotated grid of the model
!
      subroutine ez_vrotf2(u, v, lonp, latp, lon, lat, ro, xyz, uvcart, ni, nj)
      implicit none
      integer ni, nj 
      real    u(ni,nj), lonp(ni,nj), lon(ni,nj), uvcart(3,ni*nj),          ro(3,3), v(ni,nj),  latp(ni,nj), lat(ni,nj), xyz(3,ni*nj)
!
!author michel roch - april 1990
!
!revision
!	001 - yvon bourrassa - mai/juin 1993 - remove dynamic allocation 
!	                       change calling sequence
!	002 - michel roch - documentation
!
!arguments
!   in/out  u         composante u du vent sur grille non tournee en entree
!                     composante u du vent sur grille tournee en sortie
!           v         composante v du vent sur grille non tournee en entree
!                     composante v du vent sur grille tournee en sortie
!    in     lonp      longitudes d'origine dans le systeme non tourne 
!           latp      latitudes d'origine dans le systeme non tourne
!           lon       longitudes de grille variable dans le systeme tourne
!           lat       latitudes de grille variable dans le systeme tourne
!           ro        matrice de transformation du systeme non tourne 
!                     au systeme de coordonnees tourne
!           ni        dimension e-o de la grille a sortir
!           nj        dimension n-s de la grille a sortir
!    out    uvcart    champ de travail
!           xyz       champ de travail
!
!
      external ez_uvacart, ez_mxm, ez_cartauv

!     calcul des vent en espace cartesiennes
      call  ez_uvacart(xyz, u, v, lon, lat, ni, nj)

!     calcul des vents dans l'espace cartesien avec rotation
      call ez_mxm(ro, 3, xyz, 3, uvcart, ni*nj)

!     calcul des composantes de vent dans le systeme de
!                coordonnees tourne par rapport a la geographie reelle
      call ez_cartauv(u, v, uvcart, lonp, latp, ni, nj)

      return
      end 
