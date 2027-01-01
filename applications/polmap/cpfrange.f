      SUBROUTINE CPFRANGE(WMIN,WMAX,PFMIN,PFMAX,PFAUTOLIM,PFLUX,
     &                   QU_TRIPLOT,OUT_LU)
C+
C
C Subroutine:
C
C        C P F R A N G E
C
C
C Author: Tim Harries (tjh@st-and.ac.uk)
C
C Parameters:
C
C WMIN (<), WMAX (<), PFMIN (>), PFMAX (>), PFAUTOLIM (><), PFLUX (><),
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
C Sets the range of the polarized flux panel interactively
C
C
C-
      IMPLICIT NONE
      INTEGER OUT_LU
      REAL WMIN,WMAX,PFMIN,PFMAX
      LOGICAL PFAUTOLIM,PFLUX,QU_TRIPLOT
C
      IF (.NOT.PFLUX) THEN
       CALL WR_ERROR('Polarized flux panel is not selected',OUT_LU)
       GOTO 666
      ENDIF
C
      CALL CURSOR_RANGE('Pflux',0.5,0.7,WMIN,WMAX,PFMIN,PFMAX,
     &                  PFAUTOLIM,OUT_LU)
 666  CONTINUE
      END
