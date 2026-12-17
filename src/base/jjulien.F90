! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get the number of day since the beginning of the current year
real function jjulien(deet, npas, idate)
    use iso_fortran_env, only : real64
    use rmn_date
    implicit none

    !> Timestep duration in seconds
    real, intent(in) :: deet
    !> Number of timesteps since the initial date
    integer, intent(in) :: npas
    !> CMC Datestamp of the initial date
    integer, intent(in) :: idate

    !> If deet or npas are null, the number of days to the initial date is returned

    integer             :: jour, mois, annee
    integer             :: jdebut, jfin, datim, is1(2), is2
    real(kind = real64) :: heures
    integer :: dummy

    external :: datmgp, jdatec

    ! Calculer le nombre d'heures depuis le debut de l'integration.
    If ( deet <= 0 .or. npas <= 0 ) Then
        heures = 0.0
    Else
        heures = dble(npas) / ( 3600.0 / dble( deet ) )
    End If

    ! Determiner le date-time-stamp correspondant.
    call incdatr( datim, idate,  heures )

    ! Extraire l'annee, le mois, le jour et l'heure correspondante.

    ! In mode -3, newdate only uses the first element of its second parameter, but
    ! to make Intel 2024.2 happy with "-warn all", it must be declared as an array
    dummy = newdate(datim, is1, is2, -3)

    heures = is2 / 1000000
    annee  = is1(1) / 10000
    jour   = mod(is1(1), 100)
    mois   = mod(is1(1) / 100, 100)

    ! Trouver le jour julien du debut de cette annee de meme que le jour julien final.
    call jdatec( jdebut, annee,  01,   01  )
    call jdatec( jfin,   annee, mois, jour )

    ! jjulien est la difference de ces deux jours.
    heures  = heures / 24.0
    jjulien = jfin - jdebut + 1 + heures
End
