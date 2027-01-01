*-----------------------------------------------------------------------
*+  DAO_GROPN - Open the image display for drawing on an image
      subroutine dao_gropn( cursor, iplot, status )
*
*    Description :
*     This opens the device without clearing it, and returns a Plot for
*     the last DATA picture in the current picture. The current frame of
*     the Plot has the co-ordinates of DAOPHOT, in which the centre of
*     the first pixel of the image is at 1.0.
*
*     DAOGREY stores these co-ordinates with its pictures. They are the
*     GRID co-ordinates in the picture of another program, such as the
*     DISPLAY command of KAPPA. The first pixel is then the first one
*     that was displayed, so that program has to display the whole image.
*
*     The device has to be closed with KPG1_PGCLS in all cases.
*
*    Invocation :
*     call dao_gropn( cursor, iplot, status )
*
*    Arguments :
*     cursor=logical(given)
*           Report an error if the device has no cursor
*     iplot=integer(returned)
*           An AST pointer to the Plot
*     status=integer(given and returned)
*
*    Authors :
*     Tim Jenness
*
*    History :
*     31 Dec 2026
*    endhistory
*
*    Type Definitions :
      implicit none

*    Global constants :
      include 'SAE_PAR'
      include 'AST_PAR'

*    Import :
      logical cursor

*    Export :
      integer iplot

*    Status :
      integer status

*    Local variables :
      character answer * 8
      integer frame, ipic, ipic0, nc
*-

      iplot = AST__NULL
      if ( status .ne. SAI__OK ) return

* Open the device
      call KPG1_PGOPN( 'DEVICE', 'UPDATE', ipic0, status )
      if ( status .ne. SAI__OK ) return

* Check that it has a cursor if one is needed
      if ( cursor ) then
         call PGQINF( 'CURSOR', answer, nc )
         if ( answer( 1 : 1 ) .ne. 'Y' ) then
            status = SAI__ERROR
            call ERR_REP( 'DAO_GROPN_CURSOR',
     :                    'Device not suitable. It has no cursor.',
     :                    status )
            return
         endif
      endif

* Find the image, and get its Plot
      call KPG1_GDFND( 'DATA', ipic, status )
      if ( status .ne. SAI__OK ) then
         call ERR_REP( 'DAO_GROPN_IMAGE',
     :                 'There is no image on the display', status )
         return
      endif
      call KPG1_GDGET( ipic, AST__NULL, .false., iplot, status )

* Use the co-ordinates of DAOPHOT
      call KPG1_ASFFR( iplot, 'DAOPHOT', frame, status )
      if ( frame .eq. AST__NOFRAME ) then
         call KPG1_ASFFR( iplot, 'GRID', frame, status )
      endif
      if ( frame .eq. AST__NOFRAME .and. status .eq. SAI__OK ) then
         status = SAI__ERROR
         call ERR_REP( 'DAO_GROPN_COORD',
     :                 'The last picture on the display is no image',
     :                 status )
         return
      endif
      call AST_SETI( iplot, 'CURRENT', frame, status )

      end
