      SUBROUTINE GET_CURSOR(X,Y,CH,OK,OUT_LU)
C+
C
C Subroutine:
C
C   G E T _ C U R S O R
C
C
C Author: Tim Jenness
C
C Parameters:
C
C X (><), Y (><), CH (>), OK (>), OUT_LU (<)
C
C History:
C
C   Dec 2026 Created
C
C
C
C
C Gets a position and a key from the user with the cursor. If OK is
C false there is no cursor, since the device has none, no device is open,
C or the plot window has been closed. X and Y have no meaning then.
C
C
C-
      IMPLICIT NONE
      INTEGER OUT_LU
      INTEGER PGCURSE
      REAL X,Y
      CHARACTER*1 CH
      LOGICAL OK
C
      OK = PGCURSE(X,Y,CH).EQ.1
      IF (.NOT.OK) CALL WR_ERROR('There is no cursor',OUT_LU)
      END
