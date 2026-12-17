! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get real option value
integer function mrfgor(optnom, opvalr)
    use app
    use rmn_burp, only: manque, eroptn
    implicit none

    !> Option name
    character(len = *), intent(in) :: optnom
    !> Value
    real, intent(out) :: opvalr

    !> \return 0 on success, error code otherwise

    mrfgor = -1
    if(index(optnom, 'MISSING') /= 0) then
        opvalr = manque
        mrfgor = 0
    else
        write(app_msg, *) 'MRFGOR: Nom d''option inconnu'
        call lib_log(app_libfst, app_error, app_msg)
        mrfgor = eroptn
    endif
end
