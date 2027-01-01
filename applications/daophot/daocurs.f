*-----------------------------------------------------------------------
*+  DAOCURS - Put up cursor over an image created by DAOGREY
      subroutine daocurs( status )
*
*    Description :
*     Display a cursor over an image created by DAOGREY. Positions are
*     measured and output to the results file until the right hand mouse
*     button or the zero key is pressed.
*
*    Invocation :
*     call daocurs( status )
*
*    Parameters :
*     rfile=character*(30)(given)
*           name of file for results
*     device=device(given)
*           The image display
*
*    Method :
*     Check status on entry.
*     Get the file name for the results from the parameter system and
*     open it for writing with FIO.
*     Get the Plot of the last image on the display.
*     Loop around requesting the cursor position and outputting the
*     results until the right hand mouse button or the zero key is
*     pressed, or the window is closed.
*     Close the results file and the display.
*
*    Bugs :
*     None known.
*
*    Authors :
*     Nick Eaton  ( DUVAD::NE )
*
*    History :
*     26 May 1988
*     22 Nov 1988  Use released versions of AGI and FIO
*     21 Jan 1991  Use new version of AGI
*     19 Aug 1991  Added call to OUTMEN
*     31 Dec 2026  Use KAPLIBS, AST and PGPLOT (TIMJ)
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
      integer fcols
      parameter ( fcols = 24 )

*    Local variables :
      character text * ( fcols )
      character key * 1
      double precision xin, xout, yin, yout
      integer fout, iplot, n
      integer PGBAND
      logical more
      real x, x1, x2, y, y1, y2
*-

* Check the input status value
      if ( status .ne. SAI__OK ) goto 99

* Get the name of the file for the results
      call FIO_ASSOC( 'RFILE', 'WRITE', 'LIST', fcols, fout, status )

* Open the display and get the Plot of the image
      call AST_BEGIN( status )
      call DAO_GROPN( .true., iplot, status )
      if ( status .ne. SAI__OK ) goto 98

* Indicate the selection options
      call OUTMEN( status )

* Start in the middle of the image
      call PGQWIN( x1, x2, y1, y2 )
      x = 0.5 * ( x1 + x2 )
      y = 0.5 * ( y1 + y2 )

* Request cursor position until the right hand button or zero is pressed.
* There is no position if the user has closed the window
      n = 0
      more = status .eq. SAI__OK
      do while ( more )
         if ( PGBAND( 0, 1, x, y, x, y, key ) .ne. 1 ) then
            call MSG_OUT( ' ', 'The window has been closed.', status )
            more = .false.
         else if ( index( '0Xx', key ) .gt. 0 ) then
            more = .false.
         else
            xin = dble( x )
            yin = dble( y )
            call AST_TRAN2( iplot, 1, xin, yin, .true., xout, yout,
     :                      status )
            n = n + 1
            write( text, '( 1x, i5, 2f9.2 )' ) n, xout, yout
            call FIO_WRITE( fout, text, status )
            call MSG_OUT( ' ', text, status )
            call MSG_SYNC( status )
            more = status .eq. SAI__OK
         endif
      enddo

* Close the results file and the display
  98  continue
      call FIO_CANCL( 'RFILE', status )
      call FIO_DEACT( status )
      call KPG1_PGCLS( 'DEVICE', .false., status )
      call AST_END( status )

  99  continue

      end

*-----------------------------------------------------------------------

      SUBROUTINE OUTMEN( STATUS )

*+
*   ------
*   OUTMEN
*   ------
*
*   This informs which buttons operate the cursor selection.
*
*   External
*       MSG_OUT
*
*   Nick Eaton  Aug 1991
*   Tim Jenness  Dec 2026: Name the keys and the buttons of a window
*+

      IMPLICIT NONE

      INTEGER STATUS

      CALL MSG_OUT( ' ',
     : 'Select position - Press left hand mouse button, or any key '//
     : 'but 0 and X', STATUS )
      CALL MSG_OUT( ' ',
     : 'Exit            - Press right hand mouse button, or key 0 or X',
     :              STATUS )
      CALL MSG_SYNC( STATUS )

      END
