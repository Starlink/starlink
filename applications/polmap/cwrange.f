      SUBROUTINE CWRANGE(WMIN,WMAX,WAUTOLIM,OUT_LU)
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
C WMIN (>),WMAX (>), WAUTOLIM (><), OUT_LU (<)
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
      REAL WMIN,WMAX,W1,W2,Y
      CHARACTER*1 CH
      LOGICAL WAUTOLIM,OK

      W1 = WMIN
      Y = 0.
      WRITE(OUT_LU,*) 'Press a key to set the minimum wavelength'
      CALL GET_CURSOR(W1,Y,CH,OK,OUT_LU)
      IF (.NOT.OK) GOTO 666
      W2 = W1
      WRITE(OUT_LU,*) 'Press a key to set the maximum wavelength'
      CALL GET_CURSOR(W2,Y,CH,OK,OUT_LU)
      IF (.NOT.OK) GOTO 666
      WAUTOLIM = .FALSE.
      WMIN = W1
      WMAX = W2
 666  CONTINUE
      END
