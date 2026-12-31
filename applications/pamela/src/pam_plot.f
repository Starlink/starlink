      SUBROUTINE PAM_PLOT( TASK, LIMITS, LOGAX, XLABEL, YLABEL, TITLE,
     :                     STATUS )
*+
*  Name:
*     PAM_PLOT

*  Purpose:
*     Starts a plot in a new picture of the graphics database.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_PLOT( TASK, LIMITS, LOGAX, XLABEL, YLABEL, TITLE, STATUS )

*  Description:
*     The first call in a task opens the graphics device. It clears the
*     current picture of the device if parameter CLEAR is TRUE. A later
*     call goes on to a new page if the picture that was current before
*     the task is the whole of the device. Otherwise it clears that
*     picture.
*
*     In all cases a FRAME and a DATA picture are created within that
*     picture. An AST Plot is stored with the DATA picture, so that
*     other applications, such as CURSOR of KAPPA, can use the
*     co-ordinates of the plot.
*
*     On exit the PGPLOT viewport is that of the DATA picture, and the
*     window has the supplied limits, or their logarithms if the axes
*     are logarithmic. The caller draws its data in these co-ordinates.
*     PAM_AXES draws the axes with the labels and the title, and
*     PAM_DONE has to be called when all plots of the task are complete.

*  Environment Parameters:
*     CLEAR = _LOGICAL (Read)
*        TRUE if the current picture is to be cleared before the first
*        plot.
*     DEVICE = DEVICE (Read)
*        The graphics device.
*     STYLE = GROUP (Read)
*        A group of attribute settings that describe the plotting style
*        of the axes.

*  Arguments:
*     TASK = CHARACTER * ( * ) (Given)
*        The name of the task in upper case, such as "NOISE". The
*        pictures have "PAMELA_" and this name as their comment. The
*        defaults for STYLE are read from the file
*        pamela_<task>_style.def, if there is one, as described in the
*        prologue of KPG1_ASSET.
*     LIMITS( 4 ) = REAL (Given)
*        The values at the left, right, bottom and top edge of the plot.
*        These are the values themselves if the axes are logarithmic
*        too, and have to be positive then. If the values at two
*        opposite edges are equal, the plot is extended by half of the
*        absolute value to both sides, or by 0.5 if the value is zero.
*     LOGAX = LOGICAL (Given)
*        TRUE if both axes are logarithmic. STYLE cannot change this.
*     XLABEL = CHARACTER * ( * ) (Given)
*        The default for the label of the horizontal axis.
*     YLABEL = CHARACTER * ( * ) (Given)
*        The default for the label of the vertical axis.
*     TITLE = CHARACTER * ( * ) (Given)
*        The default for the title. It may be blank.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Prior Requirements:
*     -  The task has not opened a PGPLOT device by other means.

*  Notes:
*     -  The size of markers on a whole page is that with which PGPLOT
*     opens a device, and less in a smaller picture.
*     -  This routine never waits for the user before it clears a page.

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
*     PURPOSE.  See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51, Franklin Street, Fifth Floor, Boston, MA
*     02110-1301, USA.

*  Authors:
*     TIMJ: Tim Jenness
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
      INCLUDE 'AST_PAR'          ! AST constants and function declarations

*  Global Variables:
      INCLUDE 'PAM_PLT'          ! The plot of the task
*        PLIPL = INTEGER (Write)
*           AST pointer to the Plot
*        PLPIC0 = INTEGER (Read and Write)
*           AGI identifier of the picture that was current before the
*           task
*        PLPICF = INTEGER (Write)
*           AGI identifier of the FRAME picture
*        PLSIZE = REAL (Write)
*           Character size for the axes
*        PLOPEN = LOGICAL (Read and Write)
*           The task has called this routine before

*  Arguments Given:
      CHARACTER TASK*(*)
      REAL LIMITS( 4 )
      LOGICAL LOGAX
      CHARACTER XLABEL*(*)
      CHARACTER YLABEL*(*)
      CHARACTER TITLE*(*)

*  Status:
      INTEGER STATUS             ! Global status

*  External References:
      EXTERNAL PAM_BLOCK         ! Initialises the common block

*  Local Constants:
      REAL MARGIN                ! Width of the margins in units of the
      PARAMETER ( MARGIN = 0.15 )! size of the current picture
      REAL CHPAGE                ! Character size that KPG1_PLOTP sets for
      PARAMETER ( CHPAGE = 1.3 ) ! a whole page

*  Local Variables:
      CHARACTER APP*32           ! Name of the application
      CHARACTER NAME*16          ! Name of the picture
      CHARACTER STATE*8          ! State of PGPLOT
      DOUBLE PRECISION BOX( 4 )  ! Left, bottom, right and top edge
      INTEGER FRAME              ! AST pointer to the Frame of the values
      INTEGER FSET               ! AST pointer to the FrameSet of the Plot
      INTEGER I                  ! Loop count
      INTEGER IDUMMY             ! Unused identifiers
      INTEGER IPICD              ! AGI identifier of the DATA picture
      INTEGER NC                 ! Length of a string
      REAL EDGES( 4 )            ! Left, right, bottom and top edge
      REAL HALF                  ! Half of the width that is added
      REAL MARGNS( 4 )           ! Bottom, right, top and left margin

      DATA MARGNS / 4 * MARGIN /

*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Begin an AST context.
      CALL AST_BEGIN( STATUS )

*  If this is the first plot of the task, open the device and clear the
*  current picture if required. AGI would use a device that is open, so
*  close one that another task of the process has left.
      IF( .NOT. PLOPEN ) THEN
         CALL PGQINF( 'STATE', STATE, NC )
         IF( STATE( : NC ) .NE. 'CLOSED' ) CALL PGEND
         PLOPEN = .TRUE.
         PLIPL = AST__NULL
         CALL KPG1_PLOTA( AST__NULL, 'NEW', ' ', PLPIC0, IPICD, IDUMMY,
     :                    STATUS )

*  Otherwise see if the picture in which the task draws is the whole
*  device.
      ELSE
         IF( PLIPL .NE. AST__NULL ) CALL AST_ANNUL( PLIPL, STATUS )
         CALL AGI_SELP( PLPIC0, STATUS )
         CALL AGI_INAME( NAME, STATUS )

*  If so, start a new page, and empty the database of the pictures on
*  the old one. AGI can have opened the device so that a plot is added
*  to its page. The first PGPAGE does not clear such a page, but the
*  second one does. For another device the second one does nothing, as
*  nothing has been drawn on its new page.
         IF( NAME .EQ. 'BASE' .AND. STATUS .EQ. SAI__OK ) THEN
            CALL PGASK( .FALSE. )
            CALL PGPAGE
            CALL PGPAGE
            CALL AGI_NBASE( STATUS )
            CALL AGP_NVIEW( .FALSE., STATUS )

*  If not, clear the picture.
         ELSE
            CALL AGP_NVIEW( .FALSE., STATUS )
            CALL KPG1_PGCLR( STATUS )
         END IF
      END IF

*  Copy the limits, and give a width to the plot in a direction in which
*  it has none.
      DO I = 1, 3, 2
         EDGES( I ) = LIMITS( I )
         EDGES( I + 1 ) = LIMITS( I + 1 )
         IF( EDGES( I ) .EQ. EDGES( I + 1 ) ) THEN
            HALF = 0.5*ABS( EDGES( I ) )
            IF( HALF .EQ. 0.0 ) HALF = 0.5
            EDGES( I ) = EDGES( I ) - HALF
            EDGES( I + 1 ) = EDGES( I + 1 ) + HALF
         END IF
      END DO

*  Create the FRAME picture, and the DATA picture in it. This makes the
*  character size smaller in a small picture.
      BOX( 1 ) = DBLE( EDGES( 1 ) )
      BOX( 2 ) = DBLE( EDGES( 3 ) )
      BOX( 3 ) = DBLE( EDGES( 2 ) )
      BOX( 4 ) = DBLE( EDGES( 4 ) )
      APP = 'PAMELA_'//TASK
      CALL KPG1_PLOTP( -1, APP, MARGNS, 0, ' ', ' ', 0.0, 0.0, BOX,
     :                 IPICD, PLPICF, IDUMMY, STATUS )

*  Create a Plot that has only the co-ordinates of the data. KPG1_PLOT
*  adds others, such as those of the device, and AST would take them for
*  the same function of the data after LogPlot has been set. There are
*  two Frames for the data, as in the plots of LINPLOT, which can add a
*  curve to a plot with a DATAPLOT Frame.
      FSET = AST_FRAMESET( AST_FRAME( 2, 'Domain=AGI_WORLD', STATUS ),
     :                     ' ', STATUS )
      FRAME = AST_FRAME( 2, 'Domain=DATAPLOT', STATUS )
      CALL AST_SETC( FRAME, 'Label(1)', XLABEL, STATUS )
      CALL AST_SETC( FRAME, 'Label(2)', YLABEL, STATUS )
      CALL AST_SETC( FRAME, 'Title', TITLE, STATUS )
      CALL AST_ADDFRAME( FSET, AST__BASE, AST_UNITMAP( 2, ' ', STATUS ),
     :                   FRAME, STATUS )
      CALL KPG1_ASPLT( FSET, BOX, ' ', PLIPL, STATUS )

*  Set the style, but not the kind of the axes, for which the caller
*  draws its data.
      CALL KPG1_ASSET( APP, '+STYLE', PLIPL, STATUS )
      CALL AST_SETL( PLIPL, 'LogPlot(1)', LOGAX, STATUS )
      CALL AST_SETL( PLIPL, 'LogPlot(2)', LOGAX, STATUS )

*  Store the Plot with the DATA picture.
      CALL KPG1_PLOTS( PLIPL, IPICD, ' ', AST__NOFRAME, 'AGI_WORLD',
     :                 'DATAPLOT', STATUS )

*  Prepare PGPLOT for the data of the caller.
      IF( STATUS .EQ. SAI__OK ) THEN
         IF( LOGAX ) THEN
            DO I = 1, 4
               EDGES( I ) = LOG10( EDGES( I ) )
            END DO
         END IF
         CALL PGSWIN( EDGES( 1 ), EDGES( 2 ), EDGES( 3 ), EDGES( 4 ) )
         CALL PGQCH( PLSIZE )
         CALL PGSCH( PLSIZE/CHPAGE )
      END IF

*  Keep the Plot for PAM_AXES. This does nothing after an error, and the
*  end of the context annuls the Plot then.
      IF( STATUS .EQ. SAI__OK ) THEN
         CALL AST_EXPORT( PLIPL, STATUS )
      ELSE
         PLIPL = AST__NULL
      END IF

*  End the AST context.
      CALL AST_END( STATUS )

      END
