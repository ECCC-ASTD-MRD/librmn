! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Get the decimal value of a 16 bits encoded element
integer function mrbdcv( elem )
    use rmn_burp, only: bp2b, bp6b, msk2b, msk6b, msk8b
    implicit none

    !> 16 bit encoded element
    integer, intent(in) :: elem

    !     pour un element, on retourne sa valeur sous format decimal  abbccc,
    !                                                        (a,b,c de 0 a 9)
    !     ou a    provient des bits 14 et 15 de l'element
    !        bb       "    des bits 8 a 13 de l'element
    !        ccc      "    des bits 0 a 7  de l'element

    integer :: ielem, iibit, vibit, viiibit

    ielem   = elem
    viiibit = iand(ielem, msk8b)
    vibit   = iand(rshift(ielem, bp6b), msk6b)
    iibit   = iand(rshift(ielem, bp2b), msk2b)
    mrbdcv  = iibit * 100000 + vibit * 1000 + viiibit
end
