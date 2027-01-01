      SUBROUTINE CTRANGE(WMIN,WMAX,TMIN,TMAX,TAUTOLIM,PFLUX,
     &                   QU_TRIPLOT,OUT_LU)
C+
C
C Subroutine:
C
C
C
C
C Author: Tim Harries (tjh@st-and.ac.uk)
C
C Parameters:
C
C WMIN (<), WMAX (<), TMIN (>), TMAX (>), TAUTOLIM (><), PFLUX (<),
C QU_TRIPLOT (<), OUT_LU (<)
C
C History:
C
C   May 1994 Created
C   Dec 2026 Change nothing if there is no cursor
C
C
C
C  Sets the position angle panel range interactively
C
C
C
C-
C
C
      IMPLICIT NONE
      INTEGER OUT_LU
      REAL WMIN,WMAX,TMIN,TMAX
      LOGICAL TAUTOLIM,PFLUX,QU_TRIPLOT
C
      IF (QU_TRIPLOT) THEN
       CALL WR_ERROR('QU panel is selected',OUT_LU)
       GOTO 666
      ENDIF
C
      IF (PFLUX) THEN
       CALL CURSOR_RANGE('PA',0.7,0.9,WMIN,WMAX,TMIN,TMAX,
     &                   TAUTOLIM,OUT_LU)
       ELSE
       CALL CURSOR_RANGE('PA',0.65,0.9,WMIN,WMAX,TMIN,TMAX,
     &                   TAUTOLIM,OUT_LU)
      ENDIF
 666  CONTINUE
      END
