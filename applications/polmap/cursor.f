      SUBROUTINE CURSOR(OUT_LU)
C+
C
C Subroutine:
C
C   C U R S O R
C
C
C Author: Tim Harries (tjh@st-and.ac.uk)
C
C Parameters:
C
C OUT_LU (<)
C
C History:
C
C   May 1994 Created
C   Dec 2026 End if there is no cursor
C
C
C
C
C Interface for the PGCURSE command
C
C
C-
      IMPLICIT NONE
      INTEGER OUT_LU
      REAL X,Y
      CHARACTER*1 CH
      LOGICAL OK
      X = 0.
      Y = 0.
      CH='X'
      WRITE(OUT_LU,*) 'Hit Q to quit'
      WRITE(OUT_LU,*) ' '
      DO WHILE ((CH.NE.'q').AND.(CH.NE.'Q'))
       CALL GET_CURSOR(X,Y,CH,OK,OUT_LU)
       IF (.NOT.OK) CH='Q'
       IF ((CH.NE.'q').AND.(CH.NE.'Q')) THEN
        WRITE(OUT_LU,*) x,y
       ENDIF
      ENDDO
      END
