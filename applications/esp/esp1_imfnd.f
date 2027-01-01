      SUBROUTINE ESP1_IMFND( IPIC, THERE, REFNAM, STATUS )
*+
*  Name:
*     ESP1_IMFND

*  Purpose:
*     Finds the picture of the last image on the display.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_IMFND( IPIC, THERE, REFNAM, STATUS )

*  Description:
*     This routine finds the last DATA picture in the current picture that
*     has a reference to an NDF, and makes it the current picture. The
*     graphs of ESP are DATA pictures without such a reference, so a graph
*     that was drawn over a part of the image is not mistaken for it.
*
*     If there is no reference in any DATA picture the last one is
*     returned.

*  Arguments:
*     IPIC = INTEGER (Returned)
*        AGI identifier of the picture.
*     THERE = LOGICAL (Returned)
*        Does the picture have a reference to an NDF?
*     REFNAM = CHARACTER * ( * ) (Returned)
*        The reference, if there is one.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Prior Requirements:
*     -  The device must have been opened with KPG1_PGOPN.

*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either Version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful, but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
*     02110-1301, USA.

*  Authors:
*     TIMJ: Tim Jenness (Starlink)
*     {enter_new_authors_here}

*  History:
*     31-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'AGI_ERR'          ! AGI error constants

*  Arguments Returned:
      INTEGER IPIC
      LOGICAL THERE
      CHARACTER * ( * ) REFNAM

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( 15 ) NAME    ! Name of the current picture
      INTEGER IPICC              ! Identifier of the current picture
      INTEGER IPICL              ! Identifier of the last DATA picture
      INTEGER IPICP              ! Identifier of the preceding one
      LOGICAL MORE               ! Is there another picture to look at?
*.

      IPIC = -1
      THERE = .FALSE.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Find the last DATA picture.
      CALL AGI_ICURP( IPICC, STATUS )
      CALL AGI_INAME( NAME, STATUS )
      CALL KPG1_GDFND( 'DATA', IPICL, STATUS )
      IF ( STATUS .NE. SAI__OK ) THEN
         CALL ERR_REP( 'ESP1_IMFND_NONE', 'There is no image on the '//
     :                 'display. Use DISPLAY of KAPPA first.', STATUS )
         GO TO 99
      END IF

*  Go backwards until one has a reference.
      IPIC = IPICL
      CALL KPG1_AGREF( IPIC, 'READ', THERE, REFNAM, STATUS )
      MORE = .NOT. THERE
      DO WHILE ( MORE .AND. STATUS .EQ. SAI__OK )
         CALL AGI_SELP( IPICC, STATUS )
         CALL AGI_RCP( 'DATA', IPIC, IPICP, STATUS )
         IF ( STATUS .EQ. SAI__OK ) THEN
            IPIC = IPICP
            CALL KPG1_AGREF( IPIC, 'READ', THERE, REFNAM, STATUS )
            MORE = .NOT. THERE

*  The current picture can be a DATA picture itself.
         ELSE IF ( STATUS .EQ. AGI__NONAM ) THEN
            CALL ERR_ANNUL( STATUS )
            MORE = .FALSE.
            IPIC = IPICL
            IF ( NAME .EQ. 'DATA' ) THEN
               CALL KPG1_AGREF( IPICC, 'READ', THERE, REFNAM, STATUS )
               IF ( THERE ) IPIC = IPICC
            END IF
         END IF
      END DO

*  Make it the current picture.
      CALL AGI_SELP( IPIC, STATUS )

 99   CONTINUE

      END
