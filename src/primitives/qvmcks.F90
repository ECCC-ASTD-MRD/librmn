! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1993-2026 ECCC

!> Checksum a the memory block
integer function qvmcks(adresse, nbelem, mode)
    !> Number of elements in array/memory block
    integer, intent(in) :: nbelem
    !> Array/memory block
    integer, dimension(nbelem), intent(in) :: adresse
    !> Checksum algorithm.  Must be 1
    integer, intent(in) :: mode

    integer :: cks
    integer :: i

    qvmcks = -1

    cks = 0
    if (mode .eq. 1) then
        do i = 1, nbelem
            cks = cks + adresse(i)
        enddo
    endif

    qvmcks = cks
    return
end
