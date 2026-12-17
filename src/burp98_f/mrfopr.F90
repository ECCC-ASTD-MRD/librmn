! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Set a real option
integer function mrfopr(optnom, opvalr)
    use app
    use rmn_burp, only: eroptn, manque
    implicit none

    !> Name of the option to set
    character(len = *), intent(in) :: optnom
    !> Value
    real, intent(in) :: opvalr

    !> \return 0 on success, -1 otherwise
    !> The only option unrecognized is _MISSING_

    mrfopr = -1
    if(index(optnom, 'MISSING') .ne. 0) then
        manque = opvalr
        mrfopr = 0
    else
        write(app_msg,*) 'MRFOPR: Nom d''option inconnu'
        call Lib_Log(APP_LIBFST, APP_ERROR, app_msg)
        mrfopr = eroptn
    endif
end
