! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Set a character option
integer function mrfopc(optnom, opvalc)
    use app
    implicit none

    !> Name of the option to set
    character(len = *), intent(in) :: optnom
    !> Value of the option
    character(len = *), intent(in) :: opvalc

    !> \return Always 0
    !> The only option currently supported is _MSGLVL_

    integer :: lvl

    if(index(optnom, 'MSGLVL') .ne. 0) then
        lvl = lib_loglevel(app_libfst, opvalc)
    endif

    mrfopc = 0
end
