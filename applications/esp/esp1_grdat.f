      SUBROUTINE ESP1_GRDAT( APP, IPLOT, N, X, Y, BARS, YBAR, MARKER,
     :                       STATUS )
*+
*  Name:
*     ESP1_GRDAT

*  Purpose:
*     Draws the data points of a graph.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GRDAT( APP, IPLOT, N, X, Y, BARS, YBAR, MARKER, STATUS )

*  Description:
*     This routine draws a marker at each point, and optionally an error
*     bar. The STYLE parameter gives the style, in the same way as for
*     LINPLOT of KAPPA, with the names "Symbols" and "ErrBars".

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot of the graph.
*     N = INTEGER (Given)
*        The number of points.
*     X( N ) = DOUBLE PRECISION (Given and Returned)
*        The X values. They are changed to positions in the window.
*     Y( N ) = DOUBLE PRECISION (Given and Returned)
*        The Y values. They are changed to positions in the window.
*     BARS = LOGICAL (Given)
*        Are there error bars?
*     YBAR( N, 2 ) = DOUBLE PRECISION (Given and Returned)
*        The Y values at the ends of the error bars. They are changed to
*        positions in the window. Not used if BARS is false.
*     MARKER = INTEGER (Given)
*        The PGPLOT number of the marker.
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
      INTEGER N
      LOGICAL BARS
      INTEGER MARKER

*  Arguments Given and Returned:
      DOUBLE PRECISION X( N )
      DOUBLE PRECISION Y( N )
      DOUBLE PRECISION YBAR( N, 2 )

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER MARKS              ! Mode of KPG1_PLTLN to draw markers
      PARAMETER ( MARKS = 3 )

*  Local Variables:
      INTEGER AXMAPS( 2 )        ! Mappings of the axes
      INTEGER I                  ! Loop count
      INTEGER IPLOT2             ! Copy of the Plot
*.

*  Check the inherited status, and if there is anything to draw.
      IF ( STATUS .NE. SAI__OK .OR. N .EQ. 0 ) RETURN

*  Convert the values to positions in the window.
      CALL AST_BEGIN( STATUS )
      CALL KPG1_ASSPL( IPLOT, 2, AXMAPS, STATUS )
      CALL AST_TRAN1( AXMAPS( 1 ), N, X, .FALSE., X, STATUS )
      CALL AST_TRAN1( AXMAPS( 2 ), N, Y, .FALSE., Y, STATUS )
      IF ( BARS ) THEN
         DO I = 1, 2
            CALL AST_TRAN1( AXMAPS( 2 ), N, YBAR( 1, I ), .FALSE.,
     :                      YBAR( 1, I ), STATUS )
         END DO
      END IF

*  Draw them. KPG1_PLTLN annuls the Plot that it is given, and replaces it
*  by one with the style.
      IPLOT2 = AST_COPY( IPLOT, STATUS )
      CALL KPG1_PLTLN( N, 1, N, X, Y, .FALSE., BARS, 0.0D0, YBAR, 0.0D0,
     :                 '+STYLE', IPLOT2, MARKS, MARKER, 1, 1, APP,
     :                 STATUS )
      CALL AST_END( STATUS )

      END
