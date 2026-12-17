! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get the value of a character option
integer function mrfgoc(optnom, opvalc)
    implicit none

    !> Option name
    character(len = *), intent(in) :: optnom
    !> Value
    character(len = *), intent(out) :: opvalc

    !> \return Always 0
    !> \deprecated This function no longer does anything except print a warning

    integer, external :: xdfgop
    integer notused

    mrfgoc = xdfgop(optnom, opvalc, notused)
end
