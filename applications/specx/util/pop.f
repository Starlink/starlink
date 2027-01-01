*  History:
*     17 Dec 1993 (hme):
*        In order to adapt to the new STACKCOMM, use offest 110 (not
*        108) for scan number. There is also no need for a locally
*        declared and equivalenced ISTACK, when SCAN_HEADER is declared
*        in STACKCOMM. Also do not use TSYS in EQUIVALENCE, since it is
*        no longer at the beginning of the common block.
*      1 Aug 2000 (ajc):
*        Change TYPE * to PRINT *
C-----------------------------------------------------------------------

      SUBROUTINE POP

      INCLUDE 'STACKCOMM'
      INCLUDE 'STAKPAR'
      INCLUDE 'KEPT'
      REAL*4      STACK(1)
      EQUIVALENCE (STACK(1),SCAN_HEADER(1))

*     Print *,'-- Pop --'
*     Print *,'   XCLEAR, JTOP: ',XCLEAR,JTOP

      NPUSHED = NPUSHED - 1

C  Copy the spectra from higher positions to lower...

      DO I=1,JSTK-1
        DO J=1,LSTK
          STACK((I-1)*LSTK+J)=STACK(I*LSTK+J)
        END DO
      END DO

C  Make sure that flags indicate current state of stack

      JTOP = MAX (JTOP-1,0)
      IF (JTOP.EQ.0 .OR. LSCAN.LT.0) THEN
        XCLEAR = .TRUE.
      ELSE
        XCLEAR = .FALSE.
      END IF

C  Set all scan numbers negative for unfilled positions

      DO I=JTOP+1,JSTK
        SCAN_HEADER((I-1)*LSTK+110) = -1
      END DO

*     print *,'   on exit... ',XCLEAR, JTOP

      RETURN
      END


