! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Delete a record from if burp file
integer function mrfdel( handle )
    use app
    implicit none

    !> Handle of the record to delete
    integer, intent(in) :: handle

    integer, external :: xdfdel, mrfprm

    character(*), parameter :: fmt = &
        "('MRFDEL: Efface - STNID=',A9,' IDTYP=',I3, ' LAT=',I5,' LON=',I5,' DX=',i4,' DY=',i4,' DATE=',I8, ' TEMPS=',I4,' FLGS=',i8,' LNGR=',i6)"

    character(len = 9) :: istnid
    integer :: iidtyp, ilat, ilon, idate, itemps, isup(1), insup
    integer :: idx, idy, iflgs, ilngr, irien

    mrfdel = -1

    ! obtenir les parametres descripteurs de l'enregistrement
    if (lib_loglevel(app_libfst,' ') >= app_info) then
        irien = handle
        insup = 0
        irien = mrfprm(irien, istnid, iidtyp, ilat, ilon, idx, idy, idate, itemps, iflgs, isup, insup, ilngr)
    endif

    ! effacer l'enregistrement
    mrfdel = xdfdel( handle )

    if (mrfdel >= 0) then
        write(app_msg, fmt) istnid, iidtyp, ilat, ilon, idx,idy, idate, itemps, iflgs, ilngr
        call lib_log(app_libfst, app_debug, app_msg)
    endif
end
