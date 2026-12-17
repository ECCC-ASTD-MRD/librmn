! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> \brief Fermer un fichier BURP
integer function mrfcls( iun )
    use app
    use rmn_burp, only: badtbl
    implicit none

    !> numéro d'unité associé au fichier
    integer, intent(in) :: iun

    integer, external :: qdfmsig
    integer, external :: xdfcls

    mrfcls = 0
    if (badtbl /= 0) then
        mrfcls = qdfmsig(iun, 'bRp0')
    end if
    if (mrfcls < 0) then
        return
    end if

    mrfcls = xdfcls( iun )
    if (mrfcls < 0) then 
        return
    end if

    write(app_msg, *) 'mrfcls: unite ', iun, ' fichier rapport est ferme'
    call lib_log(app_libfst, app_trivial, app_msg)
end
