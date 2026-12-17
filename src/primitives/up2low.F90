! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1983-2026 ECCC

!> Convert string inStr from upper case to lower case, output in outStr
!>
!> This subroutine assumes the ASCII character set!
SUBROUTINE up2low(inStr, outStr)
    IMPLICIT NONE

    CHARACTER(len=*), intent(IN) :: inStr
    CHARACTER(len=*), intent(OUT) :: outStr

    INTEGER :: I, L, L2

    L = MIN(LEN(inStr), LEN(outStr))
    L2 = LEN(outStr)
    DO I = 1, L
        IF ((ICHAR(inStr(I:I)) >= 65) .AND. (ICHAR(inStr(I:I)) <= 90)) THEN
            outStr(I:I) = CHAR(ICHAR(inStr(I:I)) + 32)
        ELSE
            outStr(I:I) = inStr(I:I)
        ENDIF
    END DO

    DO I = L + 1, L2
        outStr(I:I) = ' '
    END DO
END

!> Convert string inStr from lower case to upper case, output in outStr
!>
!> This subroutine assumes the ASCII character set!
SUBROUTINE low2up(inStr, outStr)
    IMPLICIT NONE

    CHARACTER(len=*), intent(IN) :: inStr
    CHARACTER(len=*), intent(OUT) :: outStr

    INTEGER :: I, L, L2

    L = MIN(LEN(inStr), LEN(outStr))
    L2 = LEN(outStr)
    DO I = 1, L
        IF ((ICHAR(inStr(I:I)) >= 97) .AND. (ICHAR(inStr(I:I)) <= 122)) THEN
            outStr(I:I) = CHAR(ICHAR(inStr(I:I)) - 32)
        ELSE
            outStr(I:I) = inStr(I:I)
        ENDIF
    END DO

    DO I = L + 1, L2
          outStr(I:I) = ' '
    END DO
END
