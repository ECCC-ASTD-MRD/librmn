! SPDX-License-Identifier: LGPL-2.1-only
! Copyright (C) 1975-2026 ECCC

***S/R MSCALE - COMPUTES THE MAP-SCALE FACTOR
*
      SUBROUTINE MSCALE (R,D60,PI,PJ,NI,NJ)
      REAL R(NI,NJ)

*
*AUTHOR   - HERCHELL MITCHELL  -  FEB 75
*
*REVISION 001   C. THIBEAULT  -  NOV 79  DOCUMENTATION
*REVISION 002   C. THIBEAULT  -  MAR 83  CONVERSION AU CODE CRAY
*
*LANGUAGE - fortran
*
*OBJECT(MSCALE)
*         - COMPUTES THE MAP-SCALE FACTOR AT ALL POINTS OF A GRID OF
*           UNIFORM MESH-LENGTH. THE GRID IS ASSUMED TO BE SUPERIMPOSED
*           ON A POLAR STEREOGRAPHIC PROJECTION OF THE EARTH TRUE AT
*           LATITUDE 60 DEGREES.
*
*LIBRARIES
*         - SOURCE  RMNSOURCELIB,ID=RMNP     DECK=MSCALE
*         - OBJECT RMNLIB,ID=RMNP
*
*USAGE    - CALL MSCALE(R,D60,PI,PJ,NI,NJ)
*
*ARGUMENTS
*         - R   - ARRAY WHERE THE RESULTS ARE STORED
*         - D60 - GRID-LENGTH AT LATITUDE 60 DEGREES (IN METRES)
*         - PI  - X-CO-ORDINATE OF POLE RELATIVE TO BOTTOM LEFT
*                 CORNER OF GRID
*         - PJ  - Y-CO-ORDINATE OF POLE RELATIVE TO BOTTOM LEFT
*                 CORNER OF GRID
*         - NI  - X-DIMENSION
*         - NJ  - Y-DIMENSION
*
*NOTES    - THE POLE NEED NOT BE LOCATED ON A GRID-POINT.
*
*-----------------------------------------------------------------------
*
*
*-----------------------------------------------------------------------
*
*     *    R = (1+SIN(60))/(1+SIN(LAT))
*     *    SIN(LAT) = (RE2-R2)/(RE2+R2)
*     *    RE=(EARTH RADIUS)*(1+SIN(60))/D60
*     *    MEAN EARTH RADIUS = 6371 KM.
*     *    CM = (1+SIN(60))/(2.*RE2)
*
      RE = 1.866025*6.371E6/D60
      RE2= RE*RE
      CM = 1.866025/(2.*RE2)
*
      DO 10 J=1,NJ
      Y = FLOAT(J) - PJ
      Y2= Y*Y
      DO 11 I=1,NI
      X = FLOAT(I) - PI
      R2= X*X + Y2
      R(I,J)=CM*(R2+RE2)
   11 CONTINUE
   10 CONTINUE
*
*-----------------------------------------------------------------------
*
      RETURN
      END
