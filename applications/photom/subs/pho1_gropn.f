      SUBROUTINE PHO1_GROPN( INDF, IPLOT, STATUS )
*+
*  Name:
*     PHO1_GROPN

*  Purpose:
*     Opens the graphics device to measure a displayed image.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PHO1_GROPN( INDF, IPLOT, STATUS )

*  Description:
*     This routine opens the device given by the DEVICE parameter
*     without clearing it, and finds the last DATA picture in the current
*     picture. It aligns the NDF with that picture, so the image on the
*     display does not have to be made from the NDF that is measured.
*
*     A Plot is returned for each type of aperture. All have the same
*     co-ordinates. The current Frame gives the array co-ordinates of
*     PHOTOM, in which the first pixel of the NDF covers the range 0 to 1
*     on each axis. The base Frame is the PGPLOT window, in millimetres.
*     The aperture is a curve of the Plot, for which the STYLE parameter
*     has the names "Star", "Sky" and "PSF", as in "Colour(sky)=yellow".

*  Arguments:
*     INDF = INTEGER (Given)
*        The NDF to be measured.
*     IPLOT( 3 ) = INTEGER (Returned)
*        AST pointers to the Plots for the apertures of a star, the sky
*        and a PSF star. All are AST__NULL if an error occurs.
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
      INTEGER INDF

*  Arguments Returned:
      INTEGER IPLOT( 3 )

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      CHARACTER * ( * ) ARYDOM   ! Domain of the array co-ordinates
      PARAMETER ( ARYDOM = 'PHOTOM_ARRAY' )

*  Local Variables:
      CHARACTER ANSWER * ( 8 )   ! Does the device have a cursor?
      CHARACTER COLOUR( 3 ) * ( 5 ) ! Default colour of each aperture
      CHARACTER NAME( 3 ) * ( 6 ) ! Name of each aperture in a style
      DOUBLE PRECISION SHIFT( 2 ) ! GRID to array co-ordinates
      INTEGER I                  ! Loop counter
      INTEGER IARY               ! Index of array co-ordinate Frame
      INTEGER ICURR              ! Index of current Frame of the NDF
      INTEGER IPIC               ! Identifier of DATA picture
      INTEGER IPIC0              ! Identifier of current picture
      INTEGER IPLOT0             ! Plot of the DATA picture
      INTEGER IWCS               ! WCS FrameSet of the NDF
      INTEGER NC                 ! Length of ANSWER
      INTEGER SDIM( 2 )          ! Significant axes of the NDF
      INTEGER SLBND( 2 )         ! Lower bounds of these axes
      INTEGER SUBND( 2 )         ! Upper bounds of these axes
      LOGICAL BADAT              ! Attribute setting not valid?

*  Local Data:
      DATA NAME / '(STAR)', '(SKY)', '(PSF)' /
      DATA COLOUR / 'green', 'red', 'blue' /
      DATA SHIFT / 2 * -0.5D0 /
*.

*  Initialise the returned values.
      DO I = 1, 3
         IPLOT( I ) = AST__NULL
      END DO

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Open the device. There is nothing to close if this fails.
      CALL KPG1_PGOPN( 'DEVICE', 'UPDATE', IPIC0, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Begin an AST context.
      CALL AST_BEGIN( STATUS )

*  Report an error if the positions cannot be given with a cursor.
      CALL PGQINF( 'CURSOR', ANSWER, NC )
      IF ( ANSWER( 1 : 1 ) .NE. 'Y' ) THEN
         STATUS = SAI__ERROR
         CALL ERR_REP( 'PHO1_GROPN_CURSOR', 'Device not suitable. It '//
     :                 'does not have a cursor.', STATUS )
         GO TO 99
      END IF

*  Find the last DATA picture and get its Plot.
      CALL KPG1_GDFND( 'DATA', IPIC, STATUS )
      IF ( STATUS .NE. SAI__OK ) THEN
         CALL ERR_REP( 'PHO1_GROPN_IMAGE', 'Image has not been '//
     :                 'properly displayed', STATUS )
         GO TO 99
      END IF
      CALL KPG1_AGATC( STATUS )
      CALL KPG1_GDGET( IPIC, AST__NULL, .FALSE., IPLOT0, STATUS )

*  Get the co-ordinates of the NDF, and add the array co-ordinates of
*  PHOTOM to them. The centre of the first pixel is at 1.0 in the base
*  Frame, which has the GRID co-ordinates, and at 0.5 in the new Frame.
*  The current Frame must stay the same, as it is used for the alignment.
      CALL KPG1_ASGET( INDF, 2, .FALSE., .FALSE., .FALSE., SDIM, SLBND,
     :                 SUBND, IWCS, STATUS )
      ICURR = AST_GETI( IWCS, 'CURRENT', STATUS )
      CALL AST_ADDFRAME( IWCS, AST__BASE,
     :                   AST_SHIFTMAP( 2, SHIFT, ' ', STATUS ),
     :                   AST_FRAME( 2, 'DOMAIN='//ARYDOM, STATUS ),
     :                   STATUS )
      CALL AST_SETI( IWCS, 'CURRENT', ICURR, STATUS )

*  Align the NDF with the picture.
      CALL KPG1_ASMRG( IPLOT0, IWCS, ' ', .FALSE., 0, STATUS )

*  Use the array co-ordinates of the NDF to draw.
      CALL KPG1_ASFFR( IPLOT0, ARYDOM, IARY, STATUS )
      CALL AST_SETI( IPLOT0, 'CURRENT', IARY, STATUS )

*  Do not use the curves of the program that made the picture.
      CALL AST_CLEAR( IPLOT0,
     :                'COLOUR(CURVES),WIDTH(CURVES),STYLE(CURVES)',
     :                STATUS )

*  Make the Plot for each type of aperture. The user can give a style
*  for all of them, or for one of them by its name. The default colour is
*  only used if the user has not given one. The plus sign requests that
*  temporary attributes be recognised.
      DO I = 1, 3
         IPLOT( I ) = AST_COPY( IPLOT0, STATUS )
         CALL KPG1_ASPSY( NAME( I ), '(CURVES)', STATUS )
         CALL KPG1_ASSET( 'PHOTOM_PHOTOM', '+STYLE', IPLOT( I ),
     :                    STATUS )
         CALL KPG1_ASPSY( ' ', ' ', STATUS )
         CALL KPG1_ASSTS( 'COLOUR(CURVES)='//COLOUR( I ), .TRUE.,
     :                    .FALSE., IPLOT( I ), BADAT, STATUS )
         CALL AST_EXPORT( IPLOT( I ), STATUS )
      END DO

*  Tidy up. PHO1_GRCLS closes the device if an error has occurred.
  99  CONTINUE
      CALL AST_END( STATUS )
      IF ( STATUS .NE. SAI__OK ) CALL PHO1_GRCLS( IPLOT, STATUS )

      END
