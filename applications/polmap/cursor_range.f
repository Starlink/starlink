      SUBROUTINE CURSOR_RANGE(WHAT,YV1,YV2,WMIN,WMAX,VMIN,VMAX,AUTOLIM,
     &                        OUT_LU)
C+
C
C Subroutine:
C
C   C U R S O R _ R A N G E
C
C
C Author: Tim Jenness
C
C Parameters:
C
C WHAT (<), YV1 (<), YV2 (<), WMIN (<), WMAX (<), VMIN (><), VMAX (><),
C AUTOLIM (><), OUT_LU (<)
C
C History:
C
C   Dec 2026 Created
C
C
C
C
C Sets the range of values for a panel of the triplot with the cursor.
C WHAT is the name of the values for the user. The panel is between YV1
C and YV2 in the vertical direction, and shows the wavelengths from WMIN
C to WMAX and the values from VMIN to VMAX. AUTOLIM is set to false. If
C there is no cursor nothing is changed, and later commands draw in the
C same viewport and window as before.
C
C
C-
      IMPLICIT NONE
      CHARACTER*(*) WHAT
      INTEGER OUT_LU
      REAL YV1,YV2,WMIN,WMAX,VMIN,VMAX
      LOGICAL AUTOLIM
C
      INTEGER LENGTH
      REAL X,V1,V2
      REAL OLDV(4),OLDW(4)
      CHARACTER*1 CH
      CHARACTER*10 VALUE
      LOGICAL OK
C
C There is no viewport without a device
C
      CALL PGQINF('STATE',VALUE,LENGTH)
      IF (VALUE.NE.'OPEN') THEN
       CALL WR_ERROR('There is no cursor',OUT_LU)
       GOTO 666
      ENDIF
C
      CALL PGQVP(0,OLDV(1),OLDV(2),OLDV(3),OLDV(4))
      CALL PGQWIN(OLDW(1),OLDW(2),OLDW(3),OLDW(4))
      CALL PGVPORT(0.1,0.9,YV1,YV2)
      CALL PGWINDOW(WMIN,WMAX,VMIN,VMAX)
C
      WRITE(OUT_LU,*) 'Press a key to set the minimum '//WHAT
      X = WMIN
      V1 = VMIN
      CALL GET_CURSOR(X,V1,CH,OK,OUT_LU)
      IF (OK) THEN
       WRITE(OUT_LU,*) 'Press a key to set the maximum '//WHAT
       V2 = V1
       CALL GET_CURSOR(X,V2,CH,OK,OUT_LU)
      ENDIF
C
      IF (OK) THEN
       AUTOLIM = .FALSE.
       VMIN = V1
       VMAX = V2
      ELSE
       CALL PGVPORT(OLDV(1),OLDV(2),OLDV(3),OLDV(4))
       CALL PGWINDOW(OLDW(1),OLDW(2),OLDW(3),OLDW(4))
      ENDIF
 666  CONTINUE
      END
