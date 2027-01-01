      SUBROUTINE ESP1_IMCLS( IWCS, IPLOT, STATUS )
*+
*  Name:
*     ESP1_IMCLS

*  Purpose:
*     Closes the display of an image.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_IMCLS( IWCS, IPLOT, STATUS )

*  Description:
*     This routine closes the device that was opened with ESP1_IMOPN, and
*     annuls the AST pointers. The current picture is the same as before.
*
*     It attempts to execute even if STATUS is set to an error on entry.

*  Arguments:
*     IWCS = INTEGER (Given and Returned)
*        An AST pointer to the WCS FrameSet of the NDF.
*     IPLOT = INTEGER (Given and Returned)
*        An AST pointer to the Plot.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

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
      INCLUDE 'AST_PAR'          ! AST constants and functions

*  Arguments Given and Returned:
      INTEGER IWCS
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status
*.

      IF ( IWCS .NE. AST__NULL ) CALL AST_ANNUL( IWCS, STATUS )
      IF ( IPLOT .NE. AST__NULL ) CALL AST_ANNUL( IPLOT, STATUS )
      IWCS = AST__NULL
      IPLOT = AST__NULL
      CALL KPG1_PGCLS( 'IMGDEV', .FALSE., STATUS )

      END
