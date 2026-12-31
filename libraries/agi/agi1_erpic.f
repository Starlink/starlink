************************************************************************

      SUBROUTINE AGI_1ERPIC ( WKNAME, WKSLOC, STATUS )

*+
*  Name:
*     AGI_1ERPIC

*  Purpose:
*     Erase all pictures of a workstation, with the base picture.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL AGI_1ERPIC( WKNAME, WKSLOC, STATUS )

*  Description:
*     Erase the picture structures, the labels, the IDI parameters and the
*     number of the current picture of a workstation in the database, and
*     remove its pictures from the cache. The header block is incremented,
*     which tells every other program that what it has in its cache is out
*     of date. The caller has to create a new base picture.

*  Arguments:
*     WKNAME = CHARACTER * ( * ) (Given)
*        Name of the workstation in the database.
*     WKSLOC = CHARACTER * ( DAT__SZLOC ) (Given)
*        Locator to the workstation structure.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Copyright:
*     Copyright (C) 1991, 1992, 1993 Science & Engineering Research
*     Council.
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful,but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*  Authors:
*     Nick Eaton  ( DUVAD::NE )
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     30-DEC-2026 (TIMJ):
*        Original version, from AGI_1FETCU.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'AGI_PAR'
      INCLUDE 'agi_nam'

*  Global Variables:
      INCLUDE 'agi_cache'
      INCLUDE 'agi_locs'

*  Arguments Given:
      CHARACTER * ( * ) WKNAME
      CHARACTER * ( DAT__SZLOC ) WKSLOC

*  Status:
      INTEGER STATUS

*  Local Variables:
      LOGICAL HFOUND, YESNO

      INTEGER I, IHEAD, J
*.

*   Check status on entry
      IF ( STATUS .NE. SAI__OK ) RETURN

*   Recursively erase the structures
      CALL DAT_THERE( WKSLOC, AGI__ACNAM, YESNO, STATUS )
      IF ( YESNO ) THEN
         CALL DAT_ERASE( WKSLOC, AGI__ACNAM, STATUS )
      ENDIF

      CALL DAT_THERE( WKSLOC, AGI__PCNAM, YESNO, STATUS )
      IF ( YESNO ) THEN
         CALL DAT_ERASE( WKSLOC, AGI__PCNAM, STATUS )
      ENDIF

      CALL DAT_THERE( WKSLOC, AGI__LANAM, YESNO, STATUS )
      IF ( YESNO ) THEN
         CALL DAT_ERASE( WKSLOC, AGI__LANAM, STATUS )
      ENDIF

      CALL DAT_THERE( WKSLOC, AGI__IDNAM, YESNO, STATUS )
      IF ( YESNO ) THEN
         CALL DAT_ERASE( WKSLOC, AGI__IDNAM, STATUS )
      ENDIF

*   Update the header block to indicate the database has been cleared
      HFOUND = .FALSE.
      CALL AGI_1RPARI( WKSLOC, AGI__HENAM, HFOUND, IHEAD, STATUS )
      IF ( HFOUND ) THEN
         IHEAD = IHEAD + 1
      ELSE
         IHEAD = 0
      ENDIF
      CALL AGI_1WPARI( WKSLOC, AGI__HENAM, IHEAD, STATUS )

*   Indicate that the database has been updated
      FLUSH = .TRUE.

*   Clear the cache of pictures on this workstation
*   Note this does not change the fifo pointer
      DO J = 0, NFIFO - 1
         DO I = 0, FIFLEN - 1
            IF ( CWKNAM( I, J ) .EQ. WKNAME ) THEN
               FIFO( I, J ) = -1
            ENDIF
         ENDDO
      ENDDO

*   Clear out the number of pictures on this workstation
      IF ( CNUMPW .EQ. WKNAME ) THEN
         CNUMPS = 0
      ENDIF

      END
