      SUBROUTINE OUTMEN( ACT1, ACT2, STATUS )
*+
*  Name:
*     OUTMEN

*  Purpose:
*     Tells the user what the buttons do.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL OUTMEN( ACT1, ACT2, STATUS )

*  Description:
*     This routine lists the buttons and keys that PHO1_GTCUR recognises.

*  Arguments:
*     ACT1 = CHARACTER * ( * ) (Given)
*        What the left button does, such as "measure a star".
*     ACT2 = CHARACTER * ( * ) (Given)
*        What the middle button does. It is not listed if this is blank.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Authors:
*     NE: Nick Eaton (Durham University)
*     PWD: Peter W. Draper (Starlink, Durham University)
*     TIMJ: Tim Jenness (Starlink)
*     {enter_new_authors_here}

*  History:
*     10-AUG-1990 (NE):
*        Original version.
*     5-FEB-1992 (NE):
*        Initialise local status value
*     8-NOV-1996 (PWD):
*        Added IMGDIS argument.
*     31-DEC-2026 (TIMJ):
*        List the actions here instead of in the window. Replaced the
*        IMGDIS argument with ACT1, ACT2 and STATUS.
*     {enter_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER * ( * ) ACT1
      CHARACTER * ( * ) ACT2

*  Status:
      INTEGER STATUS             ! Global status
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL MSG_OUT( ' ', 'Put the cursor on the image, and', STATUS )
      CALL MSG_SETC( 'ACT', ACT1 )
      CALL MSG_OUT( ' ', '   press the left mouse button or 1 to '//
     :              '^ACT', STATUS )
      IF ( ACT2 .NE. ' ' ) THEN
         CALL MSG_SETC( 'ACT', ACT2 )
         CALL MSG_OUT( ' ', '   press the centre mouse button or 2 '//
     :                 'to ^ACT', STATUS )
      END IF
      CALL MSG_OUT( ' ', '   press the right mouse button or 0 to '//
     :              'return to keyboard', STATUS )

      END
