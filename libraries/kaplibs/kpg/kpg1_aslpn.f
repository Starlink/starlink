      SUBROUTINE KPG1_ASLPN( HIPEN, IPLOT, STATUS )
*+
*  Name:
*     KPG1_ASLPN

*  Purpose:
*     Clears the colours of an AST Plot whose pens are above a limit.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL KPG1_ASLPN( HIPEN, IPLOT, STATUS )

*  Description:
*     This routine clears the Colour attribute of each graphical element
*     of the supplied AST Plot (see SUN/210) that has a PGPLOT colour
*     index above a limit.
*
*     KPG1_PLCIP sets the pens above those of images to colours that are
*     not in the palette. They only have these colours in the program
*     that set them, and so must not be in a Plot that is saved for
*     others.

*  Arguments:
*     HIPEN = INTEGER (Given)
*        The highest PGPLOT colour index to keep. PGQCOL returns that of
*        images.
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot. It is changed.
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
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     28-DEC-2026 (TIMJ):
*        Original version.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'AST_PAR'          ! AST constants and functions

*  Arguments Given:
      INTEGER HIPEN
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status

*  External References:
      INTEGER CHR_LEN            ! Used length of a string

*  Local Constants:
      INTEGER NELEM              ! Number of graphical elements
      PARAMETER ( NELEM = 15 )

*  Local Variables:
      CHARACTER ATTR*16          ! Name of the attribute for an element
      CHARACTER ELEM( NELEM )*8  ! Elements, each axis by itself
      INTEGER I                  ! Loop count

      DATA ELEM / 'Axis1', 'Axis2', 'Border', 'Curves', 'Grid1',
     :            'Grid2', 'Markers', 'NumLab1', 'NumLab2', 'Strings',
     :            'TextLab1', 'TextLab2', 'Ticks1', 'Ticks2', 'Title' /
*.

*  Check the inherited global status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      DO I = 1, NELEM
         ATTR = 'Colour('//ELEM( I )( : CHR_LEN( ELEM( I ) ) )//')'
         IF ( AST_TEST( IPLOT, ATTR, STATUS ) ) THEN
            IF ( AST_GETI( IPLOT, ATTR, STATUS ) .GT. HIPEN ) THEN
               CALL AST_CLEAR( IPLOT, ATTR, STATUS )
            END IF
         END IF
      END DO

      END
