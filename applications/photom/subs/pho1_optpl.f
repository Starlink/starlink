      SUBROUTINE PHO1_OPTPL( TITLE, MXNP, N, NP, DIFF, RANGE, STATUS )
*+
*  Name:
*     PHO1_OPTPL

*  Purpose:
*     Draws the results of PHOTOPT.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PHO1_OPTPL( TITLE, MXNP, N, NP, DIFF, RANGE, STATUS )

*  Description:
*     This routine opens the graphics device, and draws two graphs for
*     each sky estimator within the current picture. The left one shows
*     the differences between the object and the sky, and the right one
*     has a histogram of them. Differences outside the range are drawn at
*     its limits with another marker.
*
*     The values of the parameters DEVICE, CLEAR and STYLE are used. Each
*     graph has a FRAME and a DATA picture in the graphics database, so
*     that other programs can add to it.

*  Arguments:
*     TITLE( 3 ) = CHARACTER * ( * ) (Given)
*        A title for each sky estimator.
*     MXNP = INTEGER (Given)
*        The first dimension of DIFF.
*     N = INTEGER (Given)
*        The number of samples.
*     NP = INTEGER (Given)
*        The number of samples the user has asked for. This is the length
*        of the X axis, and can be more than N.
*     DIFF( MXNP, 3 ) = REAL (Given)
*        The differences for each sky estimator.
*     RANGE = REAL (Given)
*        The largest difference to be shown on either side of zero.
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
      INTEGER MXNP
      CHARACTER TITLE( 3 ) * ( * )
      INTEGER N
      INTEGER NP
      REAL DIFF( MXNP, 3 )
      REAL RANGE

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER MXBIN              ! Maximum number of bins
      PARAMETER ( MXBIN = 200 )

*  Local Variables:
      DOUBLE PRECISION BOX( 4 )  ! Bounds of the graph
      DOUBLE PRECISION LINE( 2, 2 ) ! Ends of a line
      DOUBLE PRECISION POINT( 1, 2 ) ! Position of a marker
      DOUBLE PRECISION STEP( 2 * MXBIN + 2, 2 ) ! Outline of the histogram
      INTEGER I                  ! Loop counter
      INTEGER IBIN               ! Index of a bin
      INTEGER IPIC0              ! Identifier of the current picture
      INTEGER IPICD              ! Identifier of a DATA picture
      INTEGER IPICF              ! Identifier of a FRAME picture
      INTEGER IPLOT              ! AST pointer to a Plot
      INTEGER MARKER             ! PGPLOT marker type
      INTEGER NBIN               ! Number of bins
      INTEGER NMAX               ! Largest number of samples in a bin
      INTEGER NUM( MXBIN )       ! Number of samples in each bin
      INTEGER SKYEST             ! Index of the sky estimator
      REAL BINWID                ! Width of a bin
      REAL HMAX                  ! Upper limit of the histogram
      REAL HMIN                  ! Lower limit of the histogram
      REAL VALUE                 ! Difference to be drawn
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Begin an AST context.
      CALL AST_BEGIN( STATUS )

*  Open the device and clear the current picture if required.
      CALL KPG1_PLOTA( AST__NULL, 'NEW', ' ', IPIC0, IPICD, IPLOT,
     :                 STATUS )

*  Get the limits and the number of bins of the histograms. If there
*  are too many bins only show the values near zero.
      HMAX = RANGE
      HMIN = -RANGE
      NBIN = INT( 2 * RANGE + 1 )
      IF ( NBIN .GT. MXBIN ) THEN
         NBIN = 101
         HMIN = -50.0
         HMAX = 50.0
      END IF

      DO SKYEST = 1, 3

*  Draw the axes for the differences, and a line at zero. There is some
*  space for the markers at the limits of the range.
         BOX( 1 ) = 0.0D0
         BOX( 2 ) = -1.05D0 * DBLE( RANGE )
         BOX( 3 ) = DBLE( NP + 1 )
         BOX( 4 ) = 1.05D0 * DBLE( RANGE )
         CALL PHO1_PANEL( IPIC0, 1, SKYEST, BOX, TITLE( SKYEST ),
     :                    'Sample', 'Object-Sky', IPICF, IPLOT, STATUS )
         LINE( 1, 1 ) = 1.0D0
         LINE( 2, 1 ) = DBLE( NP )
         LINE( 1, 2 ) = 0.0D0
         LINE( 2, 2 ) = 0.0D0
         CALL AST_POLYCURVE( IPLOT, 2, 2, 2, LINE, STATUS )

*  Draw a marker for each sample, and join it to the line at zero.
         DO I = 1, N
            VALUE = MAX( -RANGE, MIN( RANGE, DIFF( I, SKYEST ) ) )
            IF ( VALUE .EQ. DIFF( I, SKYEST ) ) THEN
               MARKER = 3
            ELSE
               MARKER = 2
            END IF
            POINT( 1, 1 ) = DBLE( I )
            POINT( 1, 2 ) = DBLE( VALUE )
            CALL AST_MARK( IPLOT, 1, 2, 1, POINT, MARKER, STATUS )
            LINE( 1, 1 ) = DBLE( I )
            LINE( 2, 1 ) = DBLE( I )
            LINE( 1, 2 ) = 0.0D0
            LINE( 2, 2 ) = DBLE( VALUE )
            CALL AST_POLYCURVE( IPLOT, 2, 2, 2, LINE, STATUS )
         END DO
         CALL KPG1_ASGRD( IPLOT, IPICF, .TRUE., STATUS )

*  Count the samples in each bin.
         DO I = 1, NBIN
            NUM( I ) = 0
         END DO
         NMAX = 0
         BINWID = ( HMAX - HMIN ) / REAL( NBIN )
         DO I = 1, N
            VALUE = DIFF( I, SKYEST )
            IF ( VALUE .GE. HMIN .AND. VALUE .LT. HMAX ) THEN
               IBIN = MIN( NBIN, INT( ( VALUE - HMIN ) / BINWID ) + 1 )
               NUM( IBIN ) = NUM( IBIN ) + 1
               NMAX = MAX( NMAX, NUM( IBIN ) )
            END IF
         END DO

*  Draw the axes and the outline of the histogram.
         BOX( 1 ) = DBLE( HMIN )
         BOX( 2 ) = 0.0D0
         BOX( 3 ) = DBLE( HMAX )
         BOX( 4 ) = 1.05D0 * DBLE( MAX( 1, NMAX ) )
         CALL PHO1_PANEL( IPIC0, 2, SKYEST, BOX, TITLE( SKYEST ),
     :                    'Object-Sky', 'N', IPICF, IPLOT, STATUS )
         DO I = 1, NBIN
            STEP( 2 * I, 1 ) = DBLE( HMIN + REAL( I - 1 ) * BINWID )
            STEP( 2 * I, 2 ) = DBLE( NUM( I ) )
            STEP( 2 * I + 1, 1 ) = DBLE( HMIN + REAL( I ) * BINWID )
            STEP( 2 * I + 1, 2 ) = DBLE( NUM( I ) )
         END DO
         STEP( 1, 1 ) = DBLE( HMIN )
         STEP( 1, 2 ) = 0.0D0
         STEP( 2 * NBIN + 2, 1 ) = DBLE( HMAX )
         STEP( 2 * NBIN + 2, 2 ) = 0.0D0
         CALL AST_POLYCURVE( IPLOT, 2 * NBIN + 2, 2, 2 * MXBIN + 2,
     :                       STEP, STATUS )
         CALL KPG1_ASGRD( IPLOT, IPICF, .TRUE., STATUS )

      END DO

*  Close the device, with the same current picture as before.
      CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )

*  End the AST context.
      CALL AST_END( STATUS )

      END

************************************************************************

      SUBROUTINE PHO1_PANEL( IPIC0, COLUMN, ROW, BOX, TITLE, XLAB, YLAB,
     :                       IPICF, IPLOT, STATUS )
*+
*  Name:
*     PHO1_PANEL

*  Purpose:
*     Creates the pictures and the Plot for one graph of PHOTOPT.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PHO1_PANEL( IPIC0, COLUMN, ROW, BOX, TITLE, XLAB, YLAB,
*                      IPICF, IPLOT, STATUS )

*  Description:
*     This routine creates a FRAME picture in one part of a grid of two
*     columns and three rows, and a DATA picture in that. It returns a Plot
*     for the DATA picture.

*  Arguments:
*     IPIC0 = INTEGER (Given)
*        AGI identifier of the picture to be divided.
*     COLUMN = INTEGER (Given)
*        The column of the graph, 1 or 2 from the left.
*     ROW = INTEGER (Given)
*        The row of the graph, 1 to 3 from the top.
*     BOX( 4 ) = DOUBLE PRECISION (Given)
*        The bounds of the graph, as X and Y of the bottom left corner and
*        X and Y of the top right one.
*     TITLE = CHARACTER * ( * ) (Given)
*        The title of the graph.
*     XLAB = CHARACTER * ( * ) (Given)
*        The label of the X axis.
*     YLAB = CHARACTER * ( * ) (Given)
*        The label of the Y axis.
*     IPICF = INTEGER (Returned)
*        AGI identifier of the FRAME picture.
*     IPLOT = INTEGER (Returned)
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

*  Arguments Given:
      INTEGER IPIC0
      INTEGER COLUMN
      INTEGER ROW
      DOUBLE PRECISION BOX( 4 )
      CHARACTER * ( * ) TITLE
      CHARACTER * ( * ) XLAB
      CHARACTER * ( * ) YLAB

*  Arguments Returned:
      INTEGER IPICF
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      CHARACTER * ( * ) APP      ! Name of the program
      PARAMETER ( APP = 'PHOTOM_PHOTOPT' )

*  Local Variables:
      INTEGER FRAME              ! Frame for the co-ordinates of the data
      INTEGER IDUMMY( 1 )        ! Identifiers of extra pictures, not used
      INTEGER IPICD              ! Identifier of the DATA picture
      INTEGER IPICP              ! Identifier of the part of the grid
      INTEGER IWCS               ! FrameSet with FRAME
      INTEGER NFRM               ! Number of Frames, not used
      REAL DX                    ! Width of a column
      REAL DY                    ! Height of a row
      REAL MARGIN( 4 )           ! Space for the annotation
      REAL X1, X2, Y1, Y2        ! Bounds of the whole picture

*  Local Data:
      DATA MARGIN / 0.3, 0.1, 0.2, 0.2 /
*.

      IPLOT = AST__NULL

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Create a picture for this part of the grid. Rounding errors must not
*  put it outside the whole picture.
      CALL AGI_SELP( IPIC0, STATUS )
      CALL AGI_IWOCO( X1, X2, Y1, Y2, STATUS )
      DX = ( X2 - X1 ) / 2.0
      DY = ( Y2 - Y1 ) / 3.0
      CALL AGI_NUPIC( X1 + REAL( COLUMN - 1 ) * DX,
     :                MIN( X2, X1 + REAL( COLUMN ) * DX ),
     :                MAX( Y1, Y2 - REAL( ROW ) * DY ),
     :                Y2 - REAL( ROW - 1 ) * DY, 'FRAME', APP, 0.0, 1.0,
     :                0.0, 1.0, IPICP, STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )

*  Create the DATA picture in it.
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

*  Store the Plot with the DATA picture.
      CALL KPG1_PLOTS( IPLOT, IPICD, ' ', AST__NOFRAME, 'DATAPLOT',
     :                 'AXIS', STATUS )

      END
