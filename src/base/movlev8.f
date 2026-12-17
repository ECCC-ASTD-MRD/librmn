! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

**s/p movlev8 - deplacer un bloc memoire par tranches de 8 octets
*
           subroutine movlev8(src,dest,n)
           use rmn_common
           integer, intent(in) :: n
           real(kind = real64) :: src(n), dest(n)

           dest(:) = src(:)

           end subroutine movlev8
