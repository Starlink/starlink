      SUBROUTINE GET_TRACK(YPOS, TOFF, STATUS)
*
*     Returns the X position of the spectrum that corresponds to the
*     Y value supplied. OPEN_TRACK must have read the track file.
*
* D>  YPOS    -- Y value at which to compute track offset
* D<  TOFF    -- the computed track offset.
* I>< STATUS  -- Error status
*
      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'PAM_TRK'
      DOUBLE PRECISION YPOS, TOFF, YT(1), TT(1)
      INTEGER STATUS

      IF(STATUS .NE. SAI__OK) RETURN

      YT(1) = YPOS
      CALL SPLCALCB(1,YT,TKKNOT,TKSPL,TKNSPL,TKNORD,TT,STATUS)
      TOFF = TT(1)
      IF(TKNPOL.GT.0)
     &     CALL CALPOLY(YPOS, TKKNOT, TKNSPL+2*TKNORD-1, TKPOL, TKNPOL,
     &     TOFF, STATUS)
      RETURN
      END

      SUBROUTINE CALPOLY(YPOS, XKNOT, NKNOT, CPOLY, NPOLY,
     &     TOFF, STATUS)
*
*     Adds polynomial part of the track offset
*
      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INTEGER NPOS, NSPLINE, NORD, NPOLY, STATUS, NKNOT
      DOUBLE PRECISION YPOS, TOFF, POLY
      DOUBLE PRECISION XKNOT(NKNOT), CPOLY(NPOLY)
      DOUBLE PRECISION XMID, XHRANGE, YSCALE

      IF(STATUS .NE. SAI__OK) RETURN

      XMID    = (XKNOT(1)+XKNOT(NKNOT))/2.
      XHRANGE = (XKNOT(NKNOT)-XKNOT(1))/2.
      TOFF = TOFF + POLY(CPOLY, NPOLY, (YPOS-XMID)/XHRANGE)
      RETURN
      END
