      SUBROUTINE KAPLIBS_PENS( STATUS )
*+
*  Name:
*     KAPLIBS_PENS

*  Purpose:
*     Test the pens that KAPLIBS chooses for colours.

*  Language:
*     Starlink Fortran 77

*  Type of Module:
*     ADAM A-task

*  Description:
*     This checks the pens that KPG1_PLCIP and KPG1_PGCOL return for
*     colours in the palette and for others, on a device with exact
*     colours and on one with shades of grey only. It checks that
*     KPG1_GDPUT saves no pen that another program does not have, and
*     which "#" starts a colour in a style and which a comment.

*  ADAM Parameters:
*     DEVICE = DEVICE (Read)
*        A device with colours, whose background is black.
*     PRINTER = DEVICE (Read)
*        A device that has shades of grey only, on white.
*     STYLE = LITERAL (Read)
*        The test gives this parameter its values itself.

*  Authors:
*     TIMJ: Tim Jenness

*  History:
*     28-DEC-2026 (TIMJ):
*        Original version.

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER IPIC               ! AGI identifier for current picture
      LOGICAL FAILED             ! Has a check failed?
*.

*  Check the inherited global status.
      IF( STATUS .NE. SAI__OK ) RETURN

      FAILED = .FALSE.

*  The pens that are set belong to the device, and are free again when
*  it is opened for the second time.
      CALL KPG1_PGOPN( 'DEVICE', 'WRITE', IPIC, STATUS )
      CALL KPT1_PENS( FAILED, STATUS )
      CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )

      CALL KPG1_PGOPN( 'DEVICE', 'WRITE', IPIC, STATUS )
      CALL KPT1_PEN( '#112233', 272, FAILED, STATUS )
      CALL KPT1_PLOT( FAILED, STATUS )
      CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )

      CALL KPG1_PGOPN( 'DEVICE', 'WRITE', IPIC, STATUS )
      CALL KPT1_PEN( '#FFBB12', 272, FAILED, STATUS )
      CALL KPT1_PEN( '#010203', 273, FAILED, STATUS )
      CALL KPT1_STYLES( FAILED, STATUS )
      CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )

      CALL KPG1_PGOPN( 'PRINTER', 'WRITE', IPIC, STATUS )
      CALL KPT1_GREYS( FAILED, STATUS )
      CALL KPG1_PGCLS( 'PRINTER', .FALSE., STATUS )

*  Say how the test ended.
      IF( FAILED .AND. STATUS .EQ. SAI__OK ) STATUS = SAI__ERROR
      IF( STATUS .NE. SAI__OK ) THEN
         CALL ERR_REP( ' ', 'KAPLIBS pens test failed', STATUS )
      ELSE
         CALL MSG_OUT( ' ', 'KAPLIBS pens test passed', STATUS )
      END IF

      END


      SUBROUTINE KPT1_PENS( FAILED, STATUS )
*  Checks the pens for colours on a device that has them all.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Constants:
      INTEGER NSPARE             ! Number of spare pens
      PARAMETER ( NSPARE = 64 )

*  Local Variables:
      CHARACTER COLOUR*7         ! HTML code of a colour
      INTEGER I                  ! Loop count
      INTEGER PEN                ! PGPLOT colour index
*.

      IF( STATUS .NE. SAI__OK ) RETURN

*  A colour of the palette has its pen, whatever way it is written.
      CALL KPT1_PEN( 'RED', 2, FAILED, STATUS )
      CALL KPT1_PEN( '#FF0000', 2, FAILED, STATUS )
      CALL KPT1_PEN( 'WHITE', 1, FAILED, STATUS )
      CALL KPT1_PEN( 'BLACK', 0, FAILED, STATUS )
      CALL KPT1_PEN( 'GREY150', 1, FAILED, STATUS )

*  Another one has a spare pen, and always the same one.
      CALL KPT1_PEN( '#FFBB12', 272, FAILED, STATUS )
      CALL KPT1_HAS( 272, 255, 187, 18, FAILED, STATUS )
      CALL KPT1_PEN( '#FFBB12', 272, FAILED, STATUS )
      CALL KPT1_PEN( '@ffbb12', 272, FAILED, STATUS )
      CALL KPT1_PEN( '#FFBB13', 273, FAILED, STATUS )
      CALL KPT1_HAS( 273, 255, 187, 19, FAILED, STATUS )
      CALL KPT1_PEN( '#FFBB12', 272, FAILED, STATUS )
      CALL KPT1_PEN( 'RED', 2, FAILED, STATUS )

*  A colour that is close to the background is exact too.
      CALL KPT1_PEN( '#010203', 274, FAILED, STATUS )
      CALL KPT1_HAS( 274, 1, 2, 3, FAILED, STATUS )

*  No pen is used up by something that is not a colour.
      IF( STATUS .EQ. SAI__OK ) THEN
         CALL ERR_MARK
         CALL KPG1_PLCIP( '#FFBB1', PEN, STATUS )
         IF( STATUS .EQ. SAI__OK ) THEN
            CALL KPT1_SAME( 'The pen of something that is not a '//
     :                      'colour', PEN, -1, FAILED, STATUS )
         ELSE
            CALL ERR_ANNUL( STATUS )
         END IF
         CALL ERR_RLSE
      END IF

*  A number is limited to the pens of images.
      CALL KPG1_PGCOL( '300', 16, 271, PEN, STATUS )
      CALL KPT1_SAME( 'The pen of number 300', PEN, 271, FAILED,
     :                STATUS )
      CALL KPG1_PGCOL( 'MAX', 16, 271, PEN, STATUS )
      CALL KPT1_SAME( 'The pen of MAX', PEN, 271, FAILED, STATUS )
      CALL KPG1_PGCOL( ' #ffbb12', 16, 271, PEN, STATUS )
      CALL KPT1_SAME( 'The pen of #ffbb12', PEN, 272, FAILED, STATUS )

*  Use the pens that are left.
      DO I = 4, NSPARE
         WRITE( COLOUR, '(''#00'',Z2.2,''80'')' ) I
         CALL KPT1_PEN( COLOUR, 271 + I, FAILED, STATUS )
      END DO

*  The next colour has the nearest pen of the palette. Others keep
*  theirs.
      CALL KPT1_PEN( '#FE0102', 2, FAILED, STATUS )
      CALL KPT1_PEN( '#010203', 274, FAILED, STATUS )
      CALL KPT1_PEN( '#FFBB12', 272, FAILED, STATUS )
      CALL KPT1_HAS( 272, 255, 187, 18, FAILED, STATUS )

      END


      SUBROUTINE KPT1_GREYS( FAILED, STATUS )
*  Checks the pens on a device that has shades of grey only.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Constants:
      INTEGER LASTPL             ! Last pen of the palette
      PARAMETER ( LASTPL = 15 )
      INTEGER NSPARE             ! Number of spare pens
      PARAMETER ( NSPARE = 64 )

*  Local Variables:
      CHARACTER COLOUR*7         ! HTML code of a colour
      INTEGER GREY               ! Intensity from 0 to 255
      INTEGER I                  ! Loop count
      INTEGER PEN                ! PGPLOT colour index
      INTEGER PENS( NSPARE )     ! Pens of the shades of grey
*.

      IF( STATUS .NE. SAI__OK ) RETURN

*  A colour that the device cannot have is one of the palette, and any
*  shade of grey is exact.
      CALL KPG1_PLCIP( 'YELLOW', PEN, STATUS )
      CALL KPT1_SAME( 'Yellow is in the palette (1)',
     :                MIN( PEN, LASTPL ), PEN, FAILED, STATUS )
      CALL KPG1_PLCIP( '#FFBB12', PEN, STATUS )
      CALL KPT1_SAME( '#ffbb12 is in the palette (1)',
     :                MIN( PEN, LASTPL ), PEN, FAILED, STATUS )
      CALL KPG1_PLCIP( '#C0C0C0', PEN, STATUS )
      CALL KPT1_HAS( PEN, 192, 192, 192, FAILED, STATUS )

*  That is so with as many shades of grey as there are spare pens, and
*  with any number of other colours before and between them.
      DO I = 1, NSPARE
         WRITE( COLOUR, '(''#FF'',Z2.2,''12'')' ) I
         CALL KPG1_PLCIP( COLOUR, PEN, STATUS )
         CALL KPT1_SAME( COLOUR//' is in the palette (1)',
     :                   MIN( PEN, LASTPL ), PEN, FAILED, STATUS )
      END DO
      DO I = 1, NSPARE - 1
         GREY = 2 * I + 1
         WRITE( COLOUR, '(''#'',3Z2.2)' ) GREY, GREY, GREY
         CALL KPG1_PLCIP( COLOUR, PENS( I ), STATUS )
         CALL KPG1_PLCIP( '#FFBB12', PEN, STATUS )
         CALL KPT1_SAME( '#ffbb12 is in the palette (1)',
     :                   MIN( PEN, LASTPL ), PEN, FAILED, STATUS )
      END DO
      DO I = 1, NSPARE - 1
         GREY = 2 * I + 1
         CALL KPT1_HAS( PENS( I ), GREY, GREY, GREY, FAILED, STATUS )
      END DO

      END


      SUBROUTINE KPT1_PLOT( FAILED, STATUS )
*  Checks the Plot that is saved in the graphics database.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'AST_PAR'          ! AST_ constants and functions

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Variables:
      DOUBLE PRECISION BASBOX( 4 ) ! Bounds in base Frame
      INTEGER IPLOT              ! Plot that is saved
      INTEGER IPLOT2             ! Plot from the database
      REAL GRFBOX( 4 )           ! Bounds in graphics coordinates

      DATA GRFBOX / 0.0, 0.0, 100.0, 100.0 /,
     :     BASBOX / 0.0D0, 0.0D0, 1.0D0, 1.0D0 /
*.

      IF( STATUS .NE. SAI__OK ) RETURN
      CALL AST_BEGIN( STATUS )

      IPLOT = AST_PLOT( AST_FRAME( 2, ' ', STATUS ), GRFBOX, BASBOX,
     :                  ' ', STATUS )
      CALL AST_SET( IPLOT, 'Colour(border)=272,Colour(title)=2,'//
     :              'Colour(numlab1)=271,Colour(numlab2)=335,'//
     :              'Colour(axis1)=300,Colour(axis2)=0,'//
     :              'Colour(curves)=301,Width(border)=3', STATUS )
      CALL KPG1_GDPUT( -1, ' ', ' ', IPLOT, STATUS )
      CALL KPG1_GDGET( -1, AST__NULL, .FALSE., IPLOT2, STATUS )

*  What other programs do not have is not set.
      CALL KPT1_ATTR( IPLOT2, 'Colour(border)', -1, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour(numlab2)', -1, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour(axis1)', -1, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour(curves)', -1, FAILED, STATUS )

*  The rest is as it was.
      CALL KPT1_ATTR( IPLOT2, 'Colour(title)', 2, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour(numlab1)', 271, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour(axis2)', 0, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Width(border)', 3, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour(grid)', -1, FAILED, STATUS )

*  So is the Plot of this program.
      CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(numlab2)', 335, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(axis1)', 300, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(curves)', 301, FAILED, STATUS )

*  A pen can be set for all elements at once.
      CALL AST_SET( IPLOT, 'Colour=300', STATUS )
      CALL KPG1_GDPUT( -1, ' ', ' ', IPLOT, STATUS )
      CALL KPG1_GDGET( -1, AST__NULL, .FALSE., IPLOT2, STATUS )
      CALL KPT1_ATTR( IPLOT2, 'Colour', -1, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(ticks2)', 300, FAILED, STATUS )

      CALL AST_END( STATUS )
      END


      SUBROUTINE KPT1_STYLES( FAILED, STATUS )
*  Checks the colours in styles. #ffbb12 has pen 272 and #010203 has pen
*  273.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'GRP_PAR'          ! GRP constants

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER ELEM*(GRP__SZNAM) ! Element of a group
      CHARACTER PARAM*6          ! Parameter name and prefix
      INTEGER I                  ! Loop count
      INTEGER IGRP               ! GRP identifier
      INTEGER IPLOT              ! Plot with the style
      INTEGER SIZE               ! Number of elements in the group
*.

      IF( STATUS .NE. SAI__OK ) RETURN

*  A file with attributes, in which each "#" starts a comment.
      OPEN( UNIT = 10, FILE = 'style.txt', STATUS = 'NEW' )
      WRITE( 10, '(A)' ) 'width(border)=4 #ffbb12'
      WRITE( 10, '(A)' ) '#ffbb12'
      WRITE( 10, '(A)' ) 'colour(grid)=#ffbb12'
      WRITE( 10, '(A)' ) 'colour(title)=red # ffbb12'
      CLOSE( UNIT = 10 )

*  Check the same with KPG1_GTGRP and KPG1_GTGPT, of which KPG1_ASSET
*  uses the latter if the name has a prefix.
      DO I = 1, 2
         PARAM = 'STYLE'
         IF( I .EQ. 2 ) PARAM = '+STYLE'

*  A colour alone.
         CALL KPT1_STYLE( PARAM, 'colour(border)=#ffbb12', IPLOT,
     :                    STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )

*  Colours between other attributes.
         CALL KPT1_STYLE( PARAM, 'width(border)=3,colour(border)='//
     :                    '#FFBB12,colour(ticks)=#010203 ,'//
     :                    'colour(title)=@ff0000,width(grid)=2', IPLOT,
     :                    STATUS )
         CALL KPT1_ATTR( IPLOT, 'Width(border)', 3, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(ticks1)', 273, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(title)', 2, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Width(grid)', 2, FAILED, STATUS )

*  A colour after a file, whose comments are still comments.
         CALL KPT1_STYLE( PARAM, '^style.txt,colour(border)=#ffbb12',
     :                    IPLOT, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Width(border)', 4, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(grid)', -1, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(title)', 2, FAILED, STATUS )

*  Comments, also some that are almost a colour.
         CALL KPT1_NOTE( PARAM, '# note', FAILED, STATUS )
         CALL KPT1_NOTE( PARAM, '#', FAILED, STATUS )
         CALL KPT1_NOTE( PARAM, '#ffbb1', FAILED, STATUS )
         CALL KPT1_NOTE( PARAM, '#ffbb123', FAILED, STATUS )
         CALL KPT1_NOTE( PARAM, '#ffbb12g', FAILED, STATUS )
         CALL KPT1_NOTE( PARAM, '#fgbb12', FAILED, STATUS )
         CALL KPT1_NOTE( PARAM, '##ffbb12', FAILED, STATUS )

*  A comment after a colour, with another colour in it.
         CALL KPT1_STYLE( PARAM, 'colour(border)=#ffbb12 # not '//
     :                    '#010203,colour(title)=red', IPLOT, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(title)', -1, FAILED, STATUS )

*  A colour in text that is to be used as it is.
         CALL KPT1_STYLE( PARAM, '<!!colour(border)=#ffbb12!!>', IPLOT,
     :                    STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
         CALL KPT1_STYLE( PARAM, '<!!colour(border)=#ffbb12!!>,'//
     :                    'colour(title)=#010203', IPLOT, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
         CALL KPT1_ATTR( IPLOT, 'Colour(title)', 273, FAILED, STATUS )
      END DO

*  Attributes for this time only, after others that are used again.
      CALL KPT1_STYLE( '+STYLE', 'colour(title)=#010203+colour('//
     :                 'border)=#ffbb12', IPLOT, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(border)', 272, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(title)', 273, FAILED, STATUS )
      CALL KPT1_STYLE( '+STYLE', '+colour(ticks)=#ffbb12', IPLOT,
     :                 STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(ticks1)', 272, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(title)', 273, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(border)', -1, FAILED, STATUS )

*  In a group for something else than a style, every "#" starts a
*  comment.
      CALL KPT1_GIVE( 'a,b#ffbb12,c', STATUS )
      IGRP = GRP__NOID
      CALL KPG1_GTGRP( 'STYLE', IGRP, SIZE, STATUS )
      CALL KPT1_SAME( 'Elements in another group', SIZE, 2, FAILED,
     :                STATUS )
      CALL GRP_GET( IGRP, 2, 1, ELEM, STATUS )
      CALL KPT1_SAME( 'Place of its "#"', INDEX( ELEM, '#' ), 0, FAILED,
     :                STATUS )
      CALL GRP_DELET( IGRP, STATUS )

      END


      SUBROUTINE KPT1_NOTE( PARAM, NOTE, FAILED, STATUS )
*  Checks that some text in a style starts a comment.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER PARAM*(*)
      CHARACTER NOTE*(*)

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER IPLOT              ! Plot with the style
*.

      IF( STATUS .NE. SAI__OK ) RETURN
      CALL KPT1_STYLE( PARAM, 'width(border)=2'//NOTE//
     :                 ',colour(title)=red', IPLOT, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Width(border)', 2, FAILED, STATUS )
      CALL KPT1_ATTR( IPLOT, 'Colour(title)', -1, FAILED, STATUS )

      END


      SUBROUTINE KPT1_STYLE( PARAM, STYLE, IPLOT, STATUS )
*  Returns a new Plot with a style that a user could have typed.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'AST_PAR'          ! AST_ constants and functions

*  Arguments Given:
      CHARACTER PARAM*(*)
      CHARACTER STYLE*(*)

*  Arguments Returned:
      INTEGER IPLOT

*  Status:
      INTEGER STATUS

*  Local Variables:
      DOUBLE PRECISION BASBOX( 4 ) ! Bounds in base Frame
      REAL GRFBOX( 4 )           ! Bounds in graphics coordinates

      DATA GRFBOX / 0.0, 0.0, 100.0, 100.0 /,
     :     BASBOX / 0.0D0, 0.0D0, 1.0D0, 1.0D0 /
*.

      IPLOT = AST__NULL
      IF( STATUS .NE. SAI__OK ) RETURN
      IPLOT = AST_PLOT( AST_FRAME( 2, ' ', STATUS ), GRFBOX, BASBOX,
     :                  ' ', STATUS )
      CALL KPT1_GIVE( STYLE, STATUS )
      CALL KPG1_ASSET( 'KAPLIBS_PENS', PARAM, IPLOT, STATUS )

      END


      SUBROUTINE KPT1_GIVE( VALUE, STATUS )
*  Gives the STYLE parameter a value.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER VALUE*(*)

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER IPAR               ! SUBPAR pointer to the parameter
*.

      IF( STATUS .NE. SAI__OK ) RETURN
      CALL PAR_CANCL( 'STYLE', STATUS )
      CALL SUBPAR_FINDPAR( 'STYLE', IPAR, STATUS )
      CALL SUBPAR_PUTNAME( IPAR, VALUE, STATUS )

      END


      SUBROUTINE KPT1_PEN( COLOUR, WANT, FAILED, STATUS )
*  Checks the pen that KPG1_PLCIP returns for a colour.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER COLOUR*(*)
      INTEGER WANT

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER PEN                ! PGPLOT colour index
*.

      IF( STATUS .NE. SAI__OK ) RETURN
      CALL KPG1_PLCIP( COLOUR, PEN, STATUS )
      CALL KPT1_SAME( 'The pen of '//COLOUR, PEN, WANT, FAILED,
     :                STATUS )

      END


      SUBROUTINE KPT1_HAS( PEN, R, G, B, FAILED, STATUS )
*  Checks the colour of a pen, which is given from 0 to 255.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      INTEGER PEN
      INTEGER R
      INTEGER G
      INTEGER B

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Variables:
      REAL RGB( 3 )              ! Colour of the pen
*.

      IF( STATUS .NE. SAI__OK ) RETURN
      CALL PGQCR( PEN, RGB( 1 ), RGB( 2 ), RGB( 3 ) )
      CALL KPT1_SAME( 'Red', NINT( 255*RGB( 1 ) ), R, FAILED, STATUS )
      CALL KPT1_SAME( 'Green', NINT( 255*RGB( 2 ) ), G, FAILED, STATUS )
      CALL KPT1_SAME( 'Blue', NINT( 255*RGB( 3 ) ), B, FAILED, STATUS )

      END


      SUBROUTINE KPT1_ATTR( IPLOT, ATTR, WANT, FAILED, STATUS )
*  Checks an attribute of a Plot, which is not set if WANT is -1.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'AST_PAR'          ! AST_ constants and functions

*  Arguments Given:
      INTEGER IPLOT
      CHARACTER ATTR*(*)
      INTEGER WANT

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER VALUE              ! Value of the attribute
*.

      IF( STATUS .NE. SAI__OK ) RETURN
      VALUE = -1
      IF( AST_TEST( IPLOT, ATTR, STATUS ) ) THEN
         VALUE = AST_GETI( IPLOT, ATTR, STATUS )
      END IF
      CALL KPT1_SAME( ATTR, VALUE, WANT, FAILED, STATUS )

      END


      SUBROUTINE KPT1_SAME( WHAT, GOT, WANT, FAILED, STATUS )
*  Reports a number that is not the one that is wanted.

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER WHAT*(*)
      INTEGER GOT
      INTEGER WANT

*  Arguments Given and Returned:
      LOGICAL FAILED

*  Status:
      INTEGER STATUS
*.

      IF( STATUS .NE. SAI__OK .OR. GOT .EQ. WANT ) RETURN

      FAILED = .TRUE.
      STATUS = SAI__ERROR
      CALL MSG_SETC( 'WHAT', WHAT )
      CALL MSG_SETI( 'GOT', GOT )
      CALL MSG_SETI( 'WANT', WANT )
      CALL ERR_REP( ' ', '^WHAT: ^GOT and not ^WANT.', STATUS )
      CALL ERR_FLUSH( STATUS )

      END
