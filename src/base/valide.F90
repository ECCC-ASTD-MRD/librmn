! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Check if a value is in the provided range (min >= ichk <= max)
logical function valide(nom, ichk, minv, maxv)
    implicit none

    !> Variable name (for output message when not in range)
    character (len = *), intent(in) :: nom
    !> Value to check
    integer, intent(in) :: ichk
    !> Lower bound (included)
    integer, intent(in) :: minv
    !> Upper bound (included)
    integer, intent(in) :: maxv

    valide = .true.
    if (ichk < minv .or. ichk > maxv) then
        valide = .false.
        write(6, '("MAUVAISE VALEUR POUR",A10,"VALEUR=",I10,"MINIMUM=",I10,"MAXIMUM=",I10)') nom, ichk, minv, maxv
    endif
END
