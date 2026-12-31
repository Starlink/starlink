      SUBROUTINE CPRANGE(WMIN,WMAX,PMIN,PMAX,PAUTOLIM,PFLUX,
     &                   QU_TRIPLOT,OUT_LU)
C+
C
C Subroutine:
C
C    C P R A N G E
C
C
C Author: Tim Harries (tjh@st-and.ac.uk)
C
C Parameters:
C
C WMIN (<), WMAX (<), PMIN (>), PMAX (>), PAUTOLIM (><), PFLUX (><),
C QU_TRIPLOT (<), OUT_LU (<)
C
C History:
C
C   May 1994 Created
C   Dec 2026 Change nothing if there is no cursor
C
C
C
C
C Sets the range of the polarization panel interactively
C
C
C-

C
C
      IMPLICIT NONE
      INTEGER OUT_LU
      REAL WMIN,WMAX,PMIN,PMAX
      LOGICAL PAUTOLIM,PFLUX,QU_TRIPLOT
C
      IF (QU_TRIPLOT) THEN
       CALL WR_ERROR('QU panel is selected',OUT_LU)
       GOTO 666
      ENDIF
C
      IF (PFLUX) THEN
       CALL CURSOR_RANGE('polarization',0.3,0.5,WMIN,WMAX,PMIN,PMAX,
     &                   PAUTOLIM,OUT_LU)
       ELSE
       CALL CURSOR_RANGE('polarization',0.4,0.65,WMIN,WMAX,PMIN,PMAX,
     &                   PAUTOLIM,OUT_LU)
      ENDIF
 666  CONTINUE
      END
