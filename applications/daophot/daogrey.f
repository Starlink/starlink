*-----------------------------------------------------------------------
*+  DAOGREY - Plot out a grey scale image
      subroutine daogrey( status )
*
*    Description :
*     Plot out a grey scale image on a raster device.
*
*    Invocation :
*     call daogrey( status )
*
*    Parameters :
*     image=real(given)
*           The name of the HDS container file containing the image to
*           be plotted. The file must contain a top level object
*           DATA_ARRAY. The only VARIANT allowed is the SIMPLE type.
*     xstart=real(given)
*           The first X pixel of the data array to be displayed
*     xend=real(given)
*           The last X pixel of the data array to be displayed
*     ystart=real(given)
*           The first Y pixel of the data array to be displayed
*     yend=real(given)
*           The last Y pixel of the data array to be displayed
*     low=real(given)
*           The data value corresponding to black on the display
*     high=real(given)
*           The data value corresponding to white on the display
*     device=device(given)
*           The image display
*     axes=logical(given)
*           Are annotated axes to be drawn round the image? They have the
*           co-ordinates of the current WCS frame of the image
*     clear=logical(given)
*           Is the current picture to be cleared first?
*     fill=logical(given)
*           Is the image to fill the picture? Otherwise the pixels are
*           square
*     style=group(given)
*           The plotting style of the annotated axes
*     useaxis=group(given)
*           The axes to annotate if the image has more than two
*
*    Method :
*     Check status on entry.
*     Get hds container file. Check it has a DATA_ARRAY top-level
*     structure. If it has a variant structure, check it is SIMPLE.
*     Get the parameters specifying the subarray to be plotted, and get
*     this section of the NDF.
*     Find the maximum and minimum data values in the subarray.
*     Get the parameters specifying the low and high data values to plot.
*     Add the co-ordinates of DAOPHOT to the WCS of the image, so that
*     DAOPLOT and DAOCURS find them in the graphics database.
*     Create a DATA picture of the correct shape, as large as possible.
*     Set the pens to grey levels, and scale the data to pen numbers.
*     Plot the image, and the axes if they are wanted.
*     Close the device and tidy up the data areas.
*
*    Bugs :
*     None known.
*
*    Authors :
*     Nick Eaton  ( DUVAD::NE )
*     Mark Taylor (STARLINK)
*     Tim Jenness
*
*    History :
*     25 May 1988
*     22 Nov 1988  Use released version of AGI
*     21 Jan 1991  Changed to NDF and new version of AGI
*      6 Jan 1992  Use 'PRM_PAR' instead of 'BAD_PAR'
*     11 Mar 1992  Unix version, GKS 7.4
*     13 Feb 1995  Mended the plot error when image has non-zero origin (GJP)
*      8 Jun 2000  Fixed to work with other apps for non-zero origins (MBT)
*     31 Dec 2026  Use KAPLIBS, AST and PGPLOT. Add axes and styles (TIMJ)
*    endhistory
*
*    Type Definitions :
      implicit none

*    Global constants :
      include 'PRM_PAR'
      include 'SAE_PAR'
      include 'AST_PAR'
      include 'CNF_PAR'
      include 'CTM_PAR'

*    Status :
      integer status

*    Local variables :
      character name * ( 256 )
      double precision box( 4 ), shift( 2 )
      integer colpin, datpin, dx, dy, i, icurr, idims( 2 ), idummy( 1 )
      integer indf, ipicd, ipicf, iplot, itemp, iwcs, lbnd( 2 ), lp
      integer maxpos, minpos, nc, ndim, nel, nfrm, ninval, sdim( 2 )
      integer sect, slbnd( 2 ), subnd( 2 ), ubnd( 2 ), up, xend, xstart
      integer yend, ystart
      logical align, axes
      real grey, margin( 4 ), vmax, vmin, wlbnd( 2 ), wubnd( 2 )
*-

* Check the input status value
      if ( status .ne. SAI__OK ) return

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
         call ERR_REP( 'DAOGREY_BOUNDS',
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
         call ERR_REP( 'DAOGREY_LIMITS',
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
         call ERR_REP( 'DAOGREY_VALUES',
     :                 'The values must be different', status )
         goto 99
      endif

* Get the WCS of the image
      call KPG1_ASGET( sect, 2, .false., .true., .true., sdim, slbnd,
     :                 subnd, iwcs, status )

* Add the co-ordinates of DAOPHOT, in which the centre of the first pixel
* of the whole image is at 1.0. The axes have those of the current frame
      shift( 1 ) = dble( xstart - 1 )
      shift( 2 ) = dble( ystart - 1 )
      icurr = AST_GETI( iwcs, 'CURRENT', status )
      call AST_ADDFRAME( iwcs, AST__BASE,
     :                   AST_SHIFTMAP( 2, shift, ' ', status ),
     :                   AST_FRAME( 2, 'DOMAIN=DAOPHOT', status ),
     :                   status )
      call AST_SETI( iwcs, 'CURRENT', icurr, status )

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
      call KPG1_PLOT( iwcs, 'NEW', 'DAOPHOT_DAOGREY', name( : nc ),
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
         call ERR_REP( 'DAOGREY_DEVICE', 'Device not suitable',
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

      end
