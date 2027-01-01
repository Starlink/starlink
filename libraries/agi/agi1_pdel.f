************************************************************************

      SUBROUTINE AGI_1PDEL ( RESIZE, STATUS )

*+
*  Name:
*     AGI_1PDEL

*  Purpose:
*     Delete all pictures on the current device but the base picture.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL AGI_1PDEL( RESIZE, STATUS )

*  Description:
*     This is what AGI_PDEL and AGI_NBASE have in common. The base
*     picture is replaced by a new one, which has either the size of the
*     one before or that which the device has now.
*
*     This routine will only execute if the current picture is the base
*     picture, otherwise no action is taken. All picture identifiers
*     associated with this device are released except for the current one,
*     which is that of the new base picture.

*  Arguments:
*     RESIZE = LOGICAL (Given)
*        True if the base picture gets the size that the device has now.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Algorithm:
*     Check status on entry.
*     Get details of the current picture.
*     Get a locator to the current picture.
*     Read the contents of the current picture.
*     Check this picture is the base picture.
*     Find the size of the device if it is needed.
*     Delete all the elements of the workstation structure, and clear the
*     cache of pictures on this workstation.
*     Create a new base picture.
*     Store its details for the identifier of the current picture.

*  Copyright:
*     Copyright (C) 1988, 1989, 1990, 1992, 1993 Science & Engineering
*     Research Council.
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
*     NE: Nick Eaton (Durham University)
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     30-DEC-2026 (TIMJ):
*        Original version, from AGI_PDEL.
*     {enter_further_changes_here}

*-
*  Type Definitions :
      IMPLICIT NONE

*  Global constants :
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'agi_nam'
      INCLUDE 'AGI_PAR'
      INCLUDE 'AGI_ERR'

*  Global variables :
      INCLUDE 'agi_locs'
      INCLUDE 'agi_pfree'

*  Arguments Given :
      LOGICAL RESIZE

*  Status :
      INTEGER STATUS

*  Local variables :
      LOGICAL DELETE, FOUND, YESNO

      INTEGER CURPIC, I, MEMID, PICNUM

      REAL DEVICE( 4 ), NDC( 4 ), WORLD( 4 )

      CHARACTER * ( DAT__SZLOC ) PICLOC, PSTLOC, WKSLOC
      CHARACTER * ( AGI__CMAX ) COMENT
      CHARACTER * ( AGI__SZNAM ) PNAME
      CHARACTER * ( DAT__SZNAM ) WKNAME
      CHARACTER * ( AGI__SZPAR ) LPARAM
*.

*   Check status on entry
      IF ( STATUS .EQ. SAI__OK ) THEN

*   Do some intialisations
         DELETE = .FALSE.
         LPARAM = ' '

*   There is no picture until a new one has been created. AGI_END would
*   store any other number in the database if that fails
         CURPIC = 0

*   Get the details of the current picture
         IF ( CURPID .GT. 0 ) THEN
            WKNAME = CAGIWK( CURPID )
            PICNUM = CPICNM( CURPID )
         ELSE
            STATUS = AGI__NOCUP
            CALL ERR_REP( 'AGI_1PDEL_NOCUP',
     :                    'No current picture', STATUS )
            GOTO 99
         ENDIF

*   Find the locator to the current picture
         CALL AGI_1FDB( FOUND, STATUS )
         IF ( FOUND ) THEN
            WKSLOC = ' '
            CALL AGI_1FWORK( WKNAME, WKSLOC, FOUND, STATUS )
            IF ( FOUND ) THEN
               PSTLOC = ' '
               CALL AGI_1FPST( WKSLOC, PSTLOC, FOUND, STATUS )
               IF ( FOUND ) THEN
                  PICLOC = ' '
                  CALL AGI_1FPIC( PSTLOC, PICNUM, PICLOC, FOUND, STATUS)

*   Read the contents of this picture
                  IF ( FOUND ) THEN
                     CALL AGI_1RPARS( PICLOC, PNAME, COMENT, DEVICE,
     :                                NDC, WORLD, MEMID, YESNO, STATUS )
                     CALL DAT_ANNUL( PICLOC, STATUS )
                     PICLOC = ' '
                  ENDIF
                  CALL DAT_ANNUL( PSTLOC, STATUS )
                  PSTLOC = ' '
               ENDIF

*   Check if it is OK to carry on deleteing
               IF ( FOUND . AND. ( PNAME .EQ. 'BASE' ) ) THEN
                  DELETE = .TRUE.
               ELSE
                  DELETE = .FALSE.
               ENDIF

*   Find the size that the device has now. If that is not possible the
*   pictures stay.
               IF ( DELETE .AND. RESIZE ) THEN
                  CALL AGI_1DEFBA( CGRAWK( CURPID ), WKNAME, DEVICE,
     :                             NDC, WORLD, STATUS )
                  MEMID = 0
                  DELETE = STATUS .EQ. SAI__OK
               ENDIF

*   Erase all pictures and labels
               IF ( DELETE ) THEN
                  CALL AGI_1ERPIC( WKNAME, WKSLOC, STATUS )

*   Release all the picture identifiers that use this workstation.
                  DO I = 1, FRELEN
                     IF ( ( CAGIWK( I ) .EQ. WKNAME ) .AND.
     :                    ( I .NE. CURPID ) ) THEN

*   Remember any parameter association
                        IF ( PTNAME( I ) .NE. ' ' ) THEN
                           LPARAM = PTNAME( I )
                        ENDIF
                        CALL AGI_ANNUL( I, STATUS )
                     ENDIF
                  ENDDO
               ENDIF

               CALL DAT_ANNUL( WKSLOC, STATUS )
               WKSLOC = ' '

            ENDIF
         ENDIF

*   If the entries have been deleted then create a new base picture
         IF ( DELETE ) THEN
            CALL AGI_1PNEW( WKNAME, 'BASE', 'Base picture', DEVICE, NDC,
     :                      WORLD, MEMID, CURPIC, STATUS )

*   Update the details of the current picture
            CPICNM( CURPID ) = CURPIC
            PTNAME( CURPID ) = LPARAM
         ENDIF

      ENDIF

*   Flush HDS if database file has been updated.
*   This routine should flush HDS, otherwise if an error occurs elswhere
*   the database can be left with no pictures at all.
      IF ( FLUSH ) THEN
         CALL HDS_FREE( DABLOC, STATUS )
         FLUSH = .FALSE.
      ENDIF

  99  CONTINUE

      END
