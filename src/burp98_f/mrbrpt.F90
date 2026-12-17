! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Check if element is repeating
integer function mrbrpt(element)
    use app
    use rmn_burp, only: erelem, maxrep, rpetitif
    implicit none

    !> Element to check
    integer, intent(in) :: element

    !> Sets rpetitif in the rmn_burp module

    !> \return 1 if element is repeating, 0 if element is non-repeating, <0 if the element code is invalid

    ! For BITMOT, GETBIT, RMASK
#include <ftnmacros.hf>

    if (element < 1 .or. element > maxrep * BITMOT) then
        write(app_msg,*) 'mrbrpt: nom d''element non valide'
        call lib_log(app_libfst, app_warning, app_msg)
        mrbrpt = erelem
    else
        mrbrpt = GETBIT(rpetitif, element, 1)
    endif
end
