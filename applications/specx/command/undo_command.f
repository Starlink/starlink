*-----------------------------------------------------------------------
*  Many commands change something until they are done: they push the header
*  of a map onto the stack, or they need other axes of the map. The user can
*  abandon a command with an interrupt at a question or at the cursor, or in
*  its middle at a place where it can stop. These routines know what has to
*  be put back then.
*-----------------------------------------------------------------------

      BLOCK DATA KEPT_BLOCK

*  Nothing has changed yet when SPECX starts

      IMPLICIT  NONE

      INCLUDE  'KEPT'

      DATA NPUSHED     /0/
      DATA LINK_KEPT   /.FALSE./
      DATA ZRANGE_KEPT /.FALSE./

      END

*-----------------------------------------------------------------------

      SUBROUTINE UNDO_COMMAND

*  Routine to put back what a command has changed for a time that the user
*  has abandoned

      IMPLICIT  NONE

      INCLUDE  'KEPT'

*  Ok, go...

*  (POP counts too)

      DO WHILE (NPUSHED.GT.0)
        CALL POP
      END DO

      CALL PUT_BACK_LINK
      CALL PUT_BACK_ZRANGE
      CALL DROP_SPECX_MAP

      RETURN
      END

*-----------------------------------------------------------------------

      SUBROUTINE KEEP_STACK

*  Routine to tell that all that has been pushed onto the stack has to stay
*  there. It is called when a command is done, or a part of it that stays
*  even if the user abandons the rest.

      IMPLICIT  NONE

      INCLUDE  'KEPT'

*  Ok, go...

      NPUSHED = 0

      RETURN
      END

*-----------------------------------------------------------------------

      SUBROUTINE KEEP_LINK

*  Routine to remember the axes of the map before they change for a time.
*  PUT_BACK_LINK ends that time.

      IMPLICIT  NONE

      INCLUDE  'FLAGCOMM'
      INCLUDE  'KEPT'

      INTEGER   J

*  Ok, go...

      DO J = 1, 3
        OLDLINK(J) = LINK(J)
      END DO
      LINK_KEPT = .TRUE.

      RETURN
      END

*-----------------------------------------------------------------------

      SUBROUTINE PUT_BACK_LINK

*  Routine to put back the axes of the map that KEEP_LINK remembers, if any

      IMPLICIT  NONE

      INCLUDE  'FLAGCOMM'
      INCLUDE  'KEPT'

      INTEGER   J

*  Ok, go...

      IF (LINK_KEPT) THEN
        DO J = 1, 3
          LINK(J) = OLDLINK(J)
        END DO
        LINK_KEPT = .FALSE.
      END IF

      RETURN
      END

*-----------------------------------------------------------------------

      SUBROUTINE KEEP_ZRANGE (IZ)

*  Routine to remember the range of axis IZ of the map before it changes for
*  a time. PUT_BACK_ZRANGE ends that time.

      IMPLICIT  NONE

*     Formal parameters:

      INTEGER   IZ

      INCLUDE  'FLAGCOMM'
      INCLUDE  'KEPT'

*  Ok, go...

      IZKEPT      = IZ
      OLDPBEG     = PBEG(IZ)
      OLDPEND     = PEND(IZ)
      ZRANGE_KEPT = .TRUE.

      RETURN
      END

*-----------------------------------------------------------------------

      SUBROUTINE PUT_BACK_ZRANGE

*  Routine to put back the range that KEEP_ZRANGE remembers, if any

      IMPLICIT  NONE

      INCLUDE  'FLAGCOMM'
      INCLUDE  'KEPT'

*  Ok, go...

      IF (ZRANGE_KEPT) THEN
        PBEG(IZKEPT) = OLDPBEG
        PEND(IZKEPT) = OLDPEND
        ZRANGE_KEPT  = .FALSE.
      END IF

      RETURN
      END

*-----------------------------------------------------------------------
