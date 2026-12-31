      SUBROUTINE PHOTGREY( STATUS )
*+
*  Name:
*     PHOTGREY

*  Purpose:
*     Displays a grey scale image.

*  Language:
*     Starlink Fortran 77

*  Type of Module:
*     ADAM A-task

*  Description:
*     Plots an image as a greyscale on a suitable device. The image is
*     put in the current picture, and is stored as a DATA picture in the
*     graphics database.

*  Usage:
*     PHOTGREY

*  ADAM Parameters:
*     AXES = _LOGICAL (Read)
*        TRUE if annotated axes are to be drawn round the image. They have
*        the co-ordinates of the current WCS Frame of the image. [FALSE]
*     CLEAR = _LOGICAL (Read)
*        TRUE if the current picture is to be cleared before the image is
*        displayed. [TRUE]
*     DEVICE = DEVICE (Read)
*        The image display device.
*     FILL = _LOGICAL (Read)
*        TRUE if the image is to fill the current picture. If it is FALSE
*        the pixels are square. [FALSE]
*     HIGH = _REAL (Read)
*        The data value corresponding to white on the display
*     IN = NDF (Read)
*        Name of the image.
*     LOW = _REAL (Read)
*        The data value corresponding to black on the display.
*     STYLE = GROUP (Read)
*        A group of attribute settings describing the plotting style to
*        use for the annotated axes. See section "Plotting Styles and
*        Attributes" in SUN/95 for details. [current value]
*     USEAXIS = GROUP (Read)
*        The two axes to annotate if the current WCS Frame of the image
*        has more than two. They can be given by number or by symbol.
*        The default is the axes with the same numbers as the pixel axes.
*     XEND = _INTEGER (Read)
*        The last X pixel of the image to be displayed.
*     XSTART = _INTEGER (Read)
*        The first X pixel of the image to be displayed.
*     YEND = _INTEGER (Read)
*        The last Y pixel of the image to be displayed.
*     YSTART = _INTEGER (Read)
*        The first Y pixel of the image to be displayed.

*  Authors:
*     NE: Nick Eaton (STARLINK - Durham University)
*     PDRAPER: Peter Draper (STARLINK - Durham University)
*     TIMJ: Tim Jenness (JAC, Hawaii)
*     {enter_new_authors_here}

*  History:
*     25 May 1988
*     22 Nov 1988  Updated with released version of AGI.
*     26 Nov 1990  Changed to NDF and new version of AGI.
*     12 Mar 1992  Unix version, GKS 7.4
*        Original version.
*     6-NOV-1996 (PDRAPER):
*        Converted prologue to new standard.
*     28-SEP-2004 (TIMJ):
*        Use CNF_PVAL
*     31-DEC-2026 (TIMJ):
*        Use KAPLIBS and AST. The image is put in the current picture, and
*        has its WCS in the graphics database. Added parameters AXES,
*        CLEAR, FILL, STYLE and USEAXIS.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'PRM_PAR'          ! VAL__ constants
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'AST_PAR'          ! AST constants and functions
      INCLUDE 'CNF_PAR'          ! For CNF_PVAL function
      INCLUDE 'CTM_PAR'          ! Colour table management constants

*  Status:
      INTEGER STATUS             ! Global status

*  Local variables:
      CHARACTER NAME * ( 256 )
      DOUBLE PRECISION BOX( 4 )
      INTEGER COLPIN, DATPIN, DX, DY, I, IDIMS( 2 ), IDUMMY( 1 ), INDF,
     :        IPICD, IPICF, IPLOT, ITEMP, IWCS, LBND( 2 ), LP, MAXPOS,
     :        MINPOS, NC, NDIM, NEL, NFRM, NINVAL, SDIM( 2 ), SECT,
     :        SLBND( 2 ), SUBND( 2 ), UBND( 2 ), UP, XEND, XSTART,
     :        YEND, YSTART
      LOGICAL ALIGN, AXES
      REAL GREY, MARGIN( 4 ), VMAX, VMIN, WLBND( 2 ), WUBND( 2 )
*.

*  Check inherited global status.
      IF ( STATUS .NE. SAI__OK ) RETURN

* Get the picture to plot. Abort if there are any problems.
      call AST_BEGIN( status )
      call NDF_BEGIN
      call NDF_ASSOC( 'IN', 'READ', indf, status )
      if ( status .ne. SAI__OK ) goto 99

* Check that a data is 2-dimensional
      call NDF_BOUND( indf, 2, lbnd, ubnd, ndim, status )
      if ( status .ne. SAI__OK ) goto 99
      if ( ndim .ne. 2 ) then
         status = sai__error
         call ERR_REP( 'PHOTGREY_BOUNDS',
     :                 'Data array not 2-dimensional', status )
         goto 99
      endif

* Calculate the pixel dimensions and output them
      idims( 1 ) = ubnd( 1 ) - lbnd( 1 ) + 1
      idims( 2 ) = ubnd( 2 ) - lbnd( 2 ) + 1
      call MSG_SETI( 'NX', idims( 1 ) )
      call MSG_SETI( 'NY', idims( 2 ) )
      call MSG_OUT( ' ', 'Array dimensions are ^NX, ^NY', status )

* Find out the dimensions of the array to plot
      call PAR_DEF0I( 'XSTART', 1, status )
      call PAR_GET0I( 'XSTART', xstart, status )
      call PAR_DEF0I( 'XEND', idims( 1 ), status )
      call PAR_GET0I( 'XEND', xend, status )
      call PAR_DEF0I( 'YSTART', 1, status )
      call PAR_GET0I( 'YSTART', ystart, status )
      call PAR_DEF0I( 'YEND', idims( 2 ), status )
      call PAR_GET0I( 'YEND', yend, status )
      if ( status .ne. SAI__OK ) goto 99

* Check that these have sensible values. If not set to default values
      if ( xstart .gt. xend ) then
         itemp = xstart
         xstart = xend
         xend = itemp
      endif
      if ( ystart .gt. yend ) then
         itemp = ystart
         ystart = yend
         yend = itemp
      endif
      if ( xstart .lt. 1 ) xstart = 1
      if ( xend .gt. idims( 1 ) ) xend = idims( 1 )
      if ( ystart .lt. 1 ) ystart = 1
      if ( yend .gt. idims( 2 ) ) yend = idims( 2 )

* Report an error if there is no part of the image between them
      if ( xstart .gt. xend .or. ystart .gt. yend ) then
         status = SAI__ERROR
         call ERR_REP( 'PHOTGREY_LIMITS',
     :                 'The limits are outside the image', status )
         goto 99
      endif

* Get the part of the image to be displayed, with the pixel indices of
* the whole image. Abort on error
      dx = xend - xstart + 1
      dy = yend - ystart + 1
      slbnd( 1 ) = lbnd( 1 ) + xstart - 1
      slbnd( 2 ) = lbnd( 2 ) + ystart - 1
      subnd( 1 ) = lbnd( 1 ) + xend - 1
      subnd( 2 ) = lbnd( 2 ) + yend - 1
      call NDF_SECT( indf, 2, slbnd, subnd, sect, status )
      call NDF_MAP( sect, 'DATA', '_REAL', 'READ', datpin, nel, status )
      if ( status .ne. SAI__OK ) goto 99

* Find the maximum and minimum data values
      call KPG1_MXMNR( .true., nel, %val( CNF_PVAL( datpin ) ), ninval,
     :                 vmax, vmin, maxpos, minpos, status )

* Get the black and white parameters, using max and min as defaults
      call PAR_DEF0R( 'LOW', vmin, status )
      call PAR_GET0R( 'LOW', vmin, status )
      call PAR_DEF0R( 'HIGH', vmax, status )
      call PAR_GET0R( 'HIGH', vmax, status )

      if ( status .ne. SAI__OK ) goto 99

* Abort if the levels are the same
      if ( abs( vmax - vmin ) .lt. 1.001 / abs( VAL__BADR ) ) then
         status = SAI__ERROR
         call ERR_REP( 'PHOTGREY_VALUES',
     :                 'The values must be different', status )
         goto 99
      endif

* Get the WCS of the image
      call KPG1_ASGET( sect, 2, .false., .true., .true., sdim, slbnd,
     :                 subnd, iwcs, status )

* Leave space for the axes only if they are wanted
      call PAR_GET0L( 'AXES', axes, status )
      do i = 1, 4
         if ( axes ) then
            margin( i ) = 0.15
         else
            margin( i ) = 0.0
         endif
      enddo

* Open the device and create a DATA picture for the image, with its name
* and WCS. The world coordinates of the picture are pixel coordinates
      do i = 1, 2
         wlbnd( i ) = real( slbnd( i ) - 1 )
         wubnd( i ) = real( subnd( i ) )
         box( i ) = dble( wlbnd( i ) )
         box( i + 2 ) = dble( wubnd( i ) )
      enddo
      call KPG1_NDFNM( indf, name, nc, status )
      call KPG1_PLOT( iwcs, 'NEW', 'PHOTOM_PHOTGREY', name( : nc ),
     :                margin, 0, ' ', ' ', 0.0, real( dy ) / real( dx ),
     :                'PIXEL', box, ipicd, ipicf, idummy, iplot, nfrm,
     :                align, status )
      if ( status .ne. SAI__OK ) goto 98

* Use the pens above those reserved for lines and text. Check that there
* are at least 8
      call PGQCOL( lp, up )
      lp = CTM__RSVPN
      if ( up - lp .lt. 7 ) then
         status = SAI__ERROR
         call ERR_REP( 'PHOTGREY_DEVICE', 'Device not suitable',
     :                 status )
         goto 98
      endif

* Set up the colour table as grey levels between 0 and 1
      do i = lp, up
         grey = real( i - lp ) / real( up - lp )
         call PGSCR( i, grey, grey, grey )
      enddo

* Scale the data to pens. Bad pixels have the colour of the background
      call MSG_OUT( ' ', 'Scaling image', status )
      call PSX_CALLOC( nel, '_INTEGER', colpin, status )
      call KPG1_ISCLR( .true., dx, dy, %val( CNF_PVAL( datpin ) ),
     :                 .false., vmin, vmax, lp, up, 0,
     :                 %val( CNF_PVAL( colpin ) ), status )

* Plot out the image, and the axes if they are wanted
      call MSG_OUT( ' ', 'Plotting image', status )
      call KPG1_PGPIX( iplot, 'PIXEL', wlbnd, wubnd, dx, dy,
     :                 %val( CNF_PVAL( colpin ) ), status )
      if ( axes ) call KPG1_ASGRD( iplot, ipicf, .true., status )
      call PSX_FREE( colpin, status )

* Close the device, with the same current picture as before
  98  continue
      call KPG1_PGCLS( 'DEVICE', .false., status )

  99  continue

* Close down
      call NDF_END( status )
      call AST_END( status )

*  If an error occurred, then report a contextual message.
      IF ( STATUS .NE. SAI__OK ) THEN
          CALL ERR_REP( 'PHOTGREY_ERR',
     :        'PHOTGREY: Error displaying image.', STATUS )
      END IF

      END

* $Id$
