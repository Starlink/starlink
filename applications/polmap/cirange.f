      SUBROUTINE CIRANGE(WMIN,WMAX,IMIN,IMAX,IAUTOLIM,PFLUX,OUT_LU)
C+
C
C Subroutine:
C
C     C I R A N G E
C
C
C Author: Tim Harries (tjh@st-and.ac.uk)
C
C Parameters:
C
C WMIN (<), WMAX (<), IMIN (><), IMAX (><), IAUTOLIM (><),
C PFLUX (<), OUT_LU (<)
C
C History:
C
C   May 1994 Created
C   Dec 2026 Change nothing if there is no cursor
C
C
C
C
C
C This routine sets the wavelength range for the plots using the cursor.
C
C
C
C
C-
      IMPLICIT NONE
      INTEGER OUT_LU
      REAL WMIN,WMAX,IMIN,IMAX
      LOGICAL IAUTOLIM,PFLUX

      IF (PFLUX) THEN
       CALL CURSOR_RANGE('intensity',0.1,0.3,WMIN,WMAX,IMIN,IMAX,
     &                   IAUTOLIM,OUT_LU)
       ELSE
       CALL CURSOR_RANGE('intensity',0.1,0.4,WMIN,WMAX,IMIN,IMAX,
     &                   IAUTOLIM,OUT_LU)
      ENDIF
      END
