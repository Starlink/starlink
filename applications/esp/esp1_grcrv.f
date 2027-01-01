      SUBROUTINE ESP1_GRCRV( APP, IPLOT, NAME, STYLE, IPLOTC, STATUS )
*+
*  Name:
*     ESP1_GRCRV

*  Purpose:
*     Gets a Plot to draw a curve that has a style of its own.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GRCRV( APP, IPLOT, NAME, STYLE, IPLOTC, STATUS )

*  Description:
*     This routine returns a copy of a Plot in which the curves have the
*     style that the STYLE parameter gives for a name, as in
*     "Colour(spiral)=red".

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot of the graph.
*     NAME = CHARACTER * ( * ) (Given)
*        The name in the form that KPG1_ASPSY needs, such as "(SPI*RAL)".
*     STYLE = INTEGER (Given)
*        The line style to use if the user has not given one.
*     IPLOTC = INTEGER (Returned)
*        An AST pointer to the Plot for the curve.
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

*  Arguments Given:
      CHARACTER * ( * ) APP
      INTEGER IPLOT
      CHARACTER * ( * ) NAME
      INTEGER STYLE

*  Arguments Returned:
      INTEGER IPLOTC

*  Status:
      INTEGER STATUS             ! Global status
*.

      IPLOTC = AST__NULL

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      IPLOTC = AST_COPY( IPLOT, STATUS )
      CALL AST_CLEAR( IPLOTC, 'STYLE(CURVES)', STATUS )
      CALL KPG1_ASPSY( NAME, '(CURVES)', STATUS )
      CALL KPG1_ASSET( APP, '+STYLE', IPLOTC, STATUS )
      CALL KPG1_ASPSY( ' ', ' ', STATUS )
      IF ( .NOT. AST_TEST( IPLOTC, 'STYLE(CURVES)', STATUS ) ) THEN
         CALL AST_SETI( IPLOTC, 'STYLE(CURVES)', STYLE, STATUS )
      END IF

      END
