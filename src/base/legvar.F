! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

#ifdef CRAY
      FUNCTION LEGVAR(IAR)
      IEXP = SHIFTR(IAR,48).AND.77777B
      IF(IEXP.LE.20000B .OR. IEXP.GE.60000B)THEN
        LEGVAR = -1
      ELSE
        LEGVAR = 0
      ENDIF
      RETURN
      END
#else
      INTEGER FUNCTION LEGVAR(X)
      LEGVAR=0
      RETURN
      END
#endif
