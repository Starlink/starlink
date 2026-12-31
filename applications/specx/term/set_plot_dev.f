*  History:
*     20 July 2000 (ajc):
*        Change TYPE * to PRINT *
*        Unused JDEF
C-----------------------------------------------------------------------------
C
      SUBROUTINE SET_PLOT_DEVICE (IERR)
C
C subroutine to set up SPECX for a new plot device
C
C Arguments:
C
C      IERR     (integer, returned)  error return -
C                                     0  = success
C                                     73 = unavailable device: the old one,
C                                          which then has not drawn the open
C                                          plot, or the new one
C
C sets the following variables passed through by FLAGCOMM, unless the new
C device is not available
C
C      IDEV     (integer, update)    given old plot device
C                                    returned new plot device
C      TERMINAL (logical, returned)  true if device is a terminal
C
C R. Prestage, JACH, 15th February 1989
C
C based entirely on code in SET-PLOT-DEVICE,
C but implemented to facilitate graphics independence.
C
C "native" MONGO version.

      LOGICAL*1 TT_ERROR
      LOGICAL   NEW_TERMINAL
      INTEGER*4 IOLD, INEW, IERR

      INCLUDE   'FLAGCOMM'

      INTEGER*4 JPLOT
      COMMON   /NOKEEP/ JPLOT

      IERR     = 0
      TT_ERROR = .FALSE.

C The old device can fail, which is a reason to select a new one. If there
C is none (IDEV is negative) an open plot is for the new one.

      IF (IDEV.GE.0) CALL CLOSE_PLOT (JPLOT, IPSEQ, IDEV, IERR)

      IOLD = IDEV
      CALL ASK_PLOT_DEVICE (IOLD, INEW, NEW_TERMINAL)
      IF (INEW.LT.0) THEN
        IERR = 73
        RETURN
      END IF
      IDEV     = INEW
      TERMINAL = NEW_TERMINAL

      PRINT *, 'new plot device has SPECX internal #', inew

      RETURN
      END
