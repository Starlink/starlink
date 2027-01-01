      SUBROUTINE ESP1_GRNEW( APP, XLO, XHI, YLO, YHI, TITLE, XLAB, YLAB,
     :                       IPLOT, STATUS )
*+
*  Name:
*     ESP1_GRNEW

*  Purpose:
*     Draws the axes of a new graph.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GRNEW( APP, XLO, XHI, YLO, YHI, TITLE, XLAB, YLAB, IPLOT,
*                      STATUS )

*  Description:
*     This routine creates a DATA picture in the current picture, with its
*     axes, and returns a Plot to draw in it. The Plot is stored in the
*     graphics database, so that KAPPA can use the graph. The STYLE
*     parameter gives the style of the axes.

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
*     XLO = REAL (Given)
*        The X value at the left of the graph.
*     XHI = REAL (Given)
*        The X value at the right.
*     YLO = REAL (Given)
*        The Y value at the bottom. This can be higher than the one at the
*        top.
*     YHI = REAL (Given)
*        The Y value at the top.
*     TITLE = CHARACTER * ( * ) (Given)
*        The title of the graph.
*     XLAB = CHARACTER * ( * ) (Given)
*        The label of the X axis.
*     YLAB = CHARACTER * ( * ) (Given)
*        The label of the Y axis.
*     IPLOT = INTEGER (Returned)
*        An AST pointer to the Plot.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Prior Requirements:
*     -  The device must have been opened with ESP1_GROPN.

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
      REAL XLO
      REAL XHI
      REAL YLO
      REAL YHI
      CHARACTER * ( * ) TITLE
      CHARACTER * ( * ) XLAB
      CHARACTER * ( * ) YLAB

*  Arguments Returned:
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      DOUBLE PRECISION BOX( 4 )  ! Bounds of the graph
      INTEGER FRAME              ! Frame for the co-ordinates of the data
      INTEGER I                  ! Loop count
      INTEGER IDUMMY( 1 )        ! Identifiers of extra pictures, not used
      INTEGER IPICD              ! Identifier of the DATA picture
      INTEGER IPICF              ! Identifier of the FRAME picture
      INTEGER IWCS               ! FrameSet with FRAME
      INTEGER NFRM               ! Number of Frames, not used
      REAL MARGIN( 4 )           ! Space for the annotation

*  Local Data:
      DATA MARGIN / 4 * 0.15 /
*.

      IPLOT = AST__NULL

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Begin an AST context.
      CALL AST_BEGIN( STATUS )

*  The range of an axis must not be empty.
      BOX( 1 ) = DBLE( XLO )
      BOX( 2 ) = DBLE( YLO )
      BOX( 3 ) = DBLE( XHI )
      BOX( 4 ) = DBLE( YHI )
      DO I = 1, 2
         IF ( BOX( I ) .EQ. BOX( I + 2 ) ) THEN
            BOX( I ) = BOX( I ) - 0.5D0
            BOX( I + 2 ) = BOX( I + 2 ) + 0.5D0
         END IF
      END DO

*  Create the DATA picture.
      CALL KPG1_PLOTP( -1, APP, MARGIN, 0, ' ', ' ', 0.0, 0.0, BOX,
     :                 IPICD, IPICF, IDUMMY, STATUS )

*  Create its Plot, in the same way as LINPLOT so that LINPLOT can add to
*  it.
      FRAME = AST_FRAME( 2, 'DOMAIN=DATAPLOT', STATUS )
      CALL AST_SETC( FRAME, 'LABEL(1)', XLAB, STATUS )
      CALL AST_SETC( FRAME, 'LABEL(2)', YLAB, STATUS )
      CALL AST_SETC( FRAME, 'TITLE', TITLE, STATUS )
      IWCS = AST_FRAMESET( FRAME, ' ', STATUS )
      CALL KPG1_PLOTN( IWCS, 'DATAPLOT', IPICD, .TRUE., IPLOT, NFRM,
     :                 STATUS )

*  Set the style. The plus sign requests that temporary attributes be
*  recognised.
      CALL KPG1_ASSET( APP, '+STYLE', IPLOT, STATUS )

*  Store the Plot with the DATA picture, and draw the axes.
      CALL KPG1_PLOTS( IPLOT, IPICD, ' ', AST__NOFRAME, 'DATAPLOT',
     :                 'AXIS', STATUS )
      CALL KPG1_ASGRD( IPLOT, IPICF, .TRUE., STATUS )

      CALL AST_EXPORT( IPLOT, STATUS )
      CALL AST_END( STATUS )

      END
