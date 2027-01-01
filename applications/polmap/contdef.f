      SUBROUTINE CONTDEF(NPARAMS,PARAMS,CONT_ST,CONT_EN,NZONES,OUT_LU)
C+
C
C Subroutine:
C
C     C O N T D E F
C
C
C Author: Tim Harries (tjh@st-and.ac.uk)
C
C Parameters:
C
C NPARAMS (<), PARAMS (<), CONT_ST (>), CONT_EN (>), NZONES (>)
C OUT_LU (<)
C
C History:
C
C   May 1994 Created
C   Dec 2026 Change nothing if there is no cursor, and define no more
C            bins than there is room for
C
C
C This subroutine lets the user define some continuum bins (either
C by including them on the command line or by defining them interactively
C using the cursor.)
C
C
C-
      IMPLICIT NONE
      INTEGER OUT_LU
C
C The command parameters
C
      INTEGER NPARAMS
      REAL PARAMS(*)
C
C The continuum bin ranges
C
      REAL CONT_ST(*)
      REAL CONT_EN(*)
      INTEGER NZONES
C
C The size of these arrays in the main program, and the bins that have been
C defined with the cursor so far
C
      INTEGER MAXZONES
      PARAMETER(MAXZONES = 10)
      REAL NEW_ST(MAXZONES)
      REAL NEW_EN(MAXZONES)
      INTEGER NEW
C
C Misc.
C
      INTEGER I
      REAL MARK_1,MARK_2,Y
      CHARACTER*1 CH
      LOGICAL OK
C
C There must be an even number of parameters for this command
C
      IF (NPARAMS.GT.2*MAXZONES) THEN
       CALL WR_ERROR('Too many continuum bins',OUT_LU)
       GOTO 666
      ENDIF
      IF (NPARAMS.GT.0) THEN
       IF ( REAL(NPARAMS/2).EQ.(REAL(NPARAMS)/2.) ) THEN
        NZONES = 1
        DO I = 1,NPARAMS,2
         CONT_ST(NZONES) = PARAMS(I)
         CONT_EN(NZONES) = PARAMS(I+1)
         NZONES = NZONES+1
        ENDDO
         NZONES = NZONES-1
         ELSE
         CALL WR_ERROR('Odd number of parameters',OUT_LU)
         GOTO 666
       ENDIF
      ELSE
C
C If no parameters are given on the command line then it is aussmed
C that the user wishes to use the cursor to define the bins.
C
10     FORMAT(1X,'Start: ',F7.1)
20     FORMAT(1X,'End: ',F7.1)
C
C
       MARK_1 = 0.
       MARK_2 = 1.E-33
       Y = 0.
       NEW = 0
C
C A bin that does not end after its start will finish the bin definition
C
       DO WHILE((MARK_2.GT.MARK_1).AND.(NEW.LT.MAXZONES))
        MARK_1 = MARK_2
        WRITE(OUT_LU,*) 'Zone number',NEW+1
        CALL GET_CURSOR(MARK_1,Y,CH,OK,OUT_LU)
        IF (.NOT.OK) GOTO 666
        WRITE(OUT_LU,10) MARK_1
        MARK_2 = MARK_1
        CALL GET_CURSOR(MARK_2,Y,CH,OK,OUT_LU)
        IF (.NOT.OK) GOTO 666
        WRITE(OUT_LU,20) MARK_2
        IF (MARK_2.GT.MARK_1) THEN
         NEW = NEW+1
         NEW_ST(NEW) = MARK_1
         NEW_EN(NEW) = MARK_2
        ENDIF
       ENDDO
       NZONES = NEW
       DO I = 1,NEW
        CONT_ST(I) = NEW_ST(I)
        CONT_EN(I) = NEW_EN(I)
       ENDDO
      ENDIF
666   CONTINUE
      END
