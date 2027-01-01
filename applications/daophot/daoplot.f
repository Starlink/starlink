*-----------------------------------------------------------------------
*+  DAOPLOT - plot out positions of objects from DAOPHOT
      subroutine daoplot( status )
*
*    Description :
*     This plots out the positions of objects from a DAOPHOT results
*     file on top of a grey image created by DAOGREY. The file has to
*     be one of the results files created by DAOPHOT.
*
*    Invocation :
*     call daoplot( status )
*
*    Parameters :
*     pfile=character*(32)(given)
*           name of file containing DAOPHOT positions
*     device=device(given)
*           The image display
*     style=group(given)
*           The plotting style of the crosses, which are curves
*
*    Method :
*     Check status on entry.
*     Open the DAOPHOT results file and read the header.
*     Get the Plot of the last image on the display.
*     For each record in the results file plot a cross on the screen.
*
*    Bugs :
*     None known.
*
*    Authors :
*     Nick Eaton  ( DUVAD::NE )
*
*    History :
*     26 May 1988
*     22 Nov 1988  Use released version of AGI
*     21 Jan 1991  Use new version of AGI
*     14 Feb 1995  Mend the offset problem when images have non-zero origin (GJP)
*     31 Dec 2026  Use KAPLIBS, AST and PGPLOT. Add a style (TIMJ)
*    endhistory
*
*    Type Definitions :
      implicit none

*    Global constants :
      include 'SAE_PAR'
      include 'AST_PAR'

*    Status :
      integer status

*    Local Constants :
      integer lun
      parameter ( lun = 1 )

*    Local variables :
      character pfile * 32
      double precision finish( 2 ), start( 2 )
      integer fstat, id, iplot, ncol, nl, nrow
      logical badat
      real amag, ap1, frad, hibad, lobad, phpadu, readns, sky, thresh
      real x, y
*-

* Check the input status value
      if ( status .ne. SAI__OK ) goto 99

* Get the name of the file to be plotted
      call PAR_GET0C( 'PFILE', pfile, status )

* Open the DAOPHOT file for reading.
      call INFILE( lun, pfile, fstat )

* Check the status is OK
      if ( fstat .ne. 0 ) then
         status = SAI__ERROR
         call ERR_REP( 'DAOPLOT_INFILE',
     :                 'File could not be opened', status )
         goto 99
      endif

* Read the DAOPHOT file header. Set nl = -1 on entry
      call RDHEAD( lun, nl, ncol, nrow, lobad, hibad, thresh, ap1,
     :             phpadu, readns, frad )

* If the file does not have the required header then abort
      if ( nl .le. 0 ) then
         call CLFILE( lun )
         status = SAI__ERROR
         call ERR_REP( 'DAOPLOT_HEADER',
     :                 'File does not have correct header', status )
         goto 99
      endif

* Open the display and get the Plot of the image
      call AST_BEGIN( status )
      call DAO_GROPN( .false., iplot, status )
      if ( status .ne. SAI__OK ) goto 98

* Set the style, without that of the program that made the picture. The
* plus sign requests that temporary attributes be recognised. The crosses
* are green if the user has not given a colour
      call AST_CLEAR( iplot,
     :                'COLOUR(CURVES),WIDTH(CURVES),STYLE(CURVES)',
     :                status )
      call KPG1_ASSET( 'DAOPHOT_DAOPLOT', '+STYLE', iplot, status )
      call KPG1_ASSTS( 'COLOUR(CURVES)=#66FF00', .true., .false., iplot,
     :                 badat, status )

* Plot out the positions of the stars from the DAOPHOT file
* Id = - 1 indicates end of file
      id = 0
      do while ( id .ge. 0 )
         call RDSTAR( 1, nl, id, x, y, amag, sky )
         if ( id .gt. 0 ) then
            start( 1 ) = dble( x ) - 2.0d0
            start( 2 ) = dble( y )
            finish( 1 ) = dble( x ) + 2.0d0
            finish( 2 ) = dble( y )
            call AST_CURVE( iplot, start, finish, status )
            start( 1 ) = dble( x )
            start( 2 ) = dble( y ) - 2.0d0
            finish( 1 ) = dble( x )
            finish( 2 ) = dble( y ) + 2.0d0
            call AST_CURVE( iplot, start, finish, status )
         endif
      enddo

* Close the data file and the display
  98  continue
      call CLFILE( lun )
      call KPG1_PGCLS( 'DEVICE', .false., status )
      call AST_END( status )

  99  continue

      end
