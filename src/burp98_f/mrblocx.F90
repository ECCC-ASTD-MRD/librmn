! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

!> \file


!> Create search key for mrbloc from bknat, bktyp and bkstp
integer function mrblocx(buf, bfam, bdesc, bknat, bktyp, bkstp, blkno)
    use rmn_burp, only: sgbkstp, bkstpmsk, bknatmsk, bktypmsk, bpbknat, bpbktyp, sgbktyp, sgbknat
    implicit none

    integer :: buf(*)
    !> Family of the searched block
    integer :: bfam
    !> Description of the searched block
    integer :: bdesc
    !> Natural part of the btyp of the searched block
    integer :: bknat
    !> Type part of the searched block
    integer :: bktyp
    !> Sub-type part of the search block
    integer :: bkstp
    !> Block from where the search starts
    integer :: blkno

    ! POUR CHAQUE CLEF D'ENTREE, ON TRANSPOSE LA VALEUR DU BIT
    ! 28, 29 OU 30 RESPECTIVEMENT DANS INBTYP (CES BITS NE SONT ALLUMES
    ! QUE SI LES CLEFS D'ENTREE SON MISE A -1)

    integer, external :: mrbloc

    integer :: inbtyp

    ! Build key
    inbtyp = 0
    inbtyp = iand(bkstp, ior(sgbkstp, bkstpmsk))
    inbtyp = ior(inbtyp, ior(iand(sgbktyp, bktyp), SHIFTL(iand(bktyp, bktypmsk), bpbktyp)))
    inbtyp = ior(inbtyp, ior(iand(sgbknat, bknat), SHIFTL(iand(bknat, bknatmsk), bpbknat)))

    mrblocx = mrbloc(buf, bfam, bdesc, inbtyp, blkno)
end
