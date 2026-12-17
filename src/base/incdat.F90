! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

subroutine incdat(id1, id2, nh)
    use iso_fortran_env
    use rmn_date
    implicit none

    integer, intent(out) :: id1
    integer, intent(in) :: id2
    integer, intent(in) :: nh

    real(kind = real64) :: rnh

    rnh = nh
    call incdatr(id1, id2, rnh)
end


subroutine difdat(id1, id2, nh)
    use iso_fortran_env
    use rmn_date
    implicit none

    integer, intent(in) :: id1
    integer, intent(in) :: id2
    integer, intent(out) :: nh

    real(kind = real64) :: rnh

    call difdatr(id1, id2, rnh)
    nh = nint(rnh)
end
