      SUBROUTINE ESP1_IMOPN( APP, COLOUR, NDF1, IWCS, IPLOT, STATUS )
*+
*  Name:
*     ESP1_IMOPN

*  Purpose:
*     Opens the display of an image to give positions with the cursor.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_IMOPN( APP, COLOUR, NDF1, IWCS, IPLOT, STATUS )

*  Description:
*     This routine opens the device given by the IMGDEV parameter without
*     clearing it, and finds the last image on it. If the NDF is not known
*     yet, it is the one that was displayed, unless the user gives another
*     one for the IN parameter on the command line.
*
*     The NDF is aligned with the picture. The current Frame of the
*     returned Plot has the GRID co-ordinates of the NDF, whatever section
*     of it, or other image, is on the display. The base Frame is the
*     PGPLOT window, in millimetres. The STYLE parameter gives the style of
*     the curves and markers that are drawn with the Plot.
*
*     Use ESP1_IMCLS to close the device. It is closed already if an error
*     occurs.

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
*     COLOUR = INTEGER (Given)
*        The colour index of the curves and markers. The style decides if
*        it is negative.
*     NDF1 = INTEGER (Given and Returned)
*        The NDF. If this is NDF__NOID on entry, an identifier is returned.
*     IWCS = INTEGER (Returned)
*        An AST pointer to the WCS FrameSet of the NDF.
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
      INCLUDE 'NDF_PAR'          ! NDF constants

*  Arguments Given:
      CHARACTER * ( * ) APP
      INTEGER COLOUR

*  Arguments Given and Returned:
      INTEGER NDF1

*  Arguments Returned:
      INTEGER IWCS
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      CHARACTER * ( * ) GRDDOM   ! Domain of the array co-ordinates
      PARAMETER ( GRDDOM = 'ESP_GRID' )

*  Local Variables:
      CHARACTER * ( 10 ) ANSWER  ! Answer of PGPLOT
      CHARACTER * ( 255 ) REFNAM ! Reference to the displayed NDF
      INTEGER ICURR              ! Index of the current Frame
      INTEGER IGRID              ! Index of the Frame for GRDDOM
      INTEGER IPIC               ! Identifier of the image's picture
      INTEGER IPIC0              ! Identifier of the current picture
      INTEGER IWCS2              ! Co-ordinates for the alignment
      INTEGER NC                 ! Length of ANSWER
      INTEGER SDIM( 2 )          ! Indices of the axes of the image
      INTEGER SLBND( 2 )         ! Lower bounds of the image
      INTEGER SUBND( 2 )         ! Upper bounds of the image
      LOGICAL THERE              ! Is there a reference to an NDF?
*.

      IWCS = AST__NULL
      IPLOT = AST__NULL

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Open the device. There is nothing to close if this fails.
      CALL KPG1_PGOPN( 'IMGDEV', 'UPDATE', IPIC0, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Begin an AST context.
      CALL AST_BEGIN( STATUS )

*  Report an error if the positions cannot be given with a cursor.
      CALL PGQINF( 'CURSOR', ANSWER, NC )
      IF ( ANSWER( 1 : 1 ) .NE. 'Y' ) THEN
         STATUS = SAI__ERROR
         CALL ERR_REP( 'ESP1_IMOPN_CURSOR', 'Device not suitable. It '//
     :                 'does not have a cursor.', STATUS )
         GO TO 99
      END IF

*  Find the image, and its NDF.
      CALL ESP1_IMFND( IPIC, THERE, REFNAM, STATUS )
      IF ( NDF1 .EQ. NDF__NOID ) THEN
         CALL MSG_BLANK( STATUS )
         CALL KPG1_ASREF( 'IN', 'READ', THERE, REFNAM, NDF1, STATUS )
      END IF
      CALL NDF_GTWCS( NDF1, IWCS, STATUS )

*  Get the Plot of the picture.
      CALL KPG1_GDGET( IPIC, AST__NULL, .FALSE., IPLOT, STATUS )

*  Get the co-ordinates of the NDF, and add a copy of the GRID Frame with
*  a name that no other Frame has. The current Frame must stay the same, as
*  it is used for the alignment.
      CALL KPG1_ASGET( NDF1, 2, .FALSE., .FALSE., .FALSE., SDIM, SLBND,
     :                 SUBND, IWCS2, STATUS )
      ICURR = AST_GETI( IWCS2, 'CURRENT', STATUS )
      CALL AST_ADDFRAME( IWCS2, AST__BASE,
     :                   AST_UNITMAP( 2, ' ', STATUS ),
     :                   AST_FRAME( 2, 'DOMAIN='//GRDDOM, STATUS ),
     :                   STATUS )
      CALL AST_SETI( IWCS2, 'CURRENT', ICURR, STATUS )

*  Align the NDF with the picture, and use its GRID co-ordinates to draw.
      CALL KPG1_ASMRG( IPLOT, IWCS2, ' ', .FALSE., 0, STATUS )
      CALL KPG1_ASFFR( IPLOT, GRDDOM, IGRID, STATUS )
      CALL AST_SETI( IPLOT, 'CURRENT', IGRID, STATUS )

*  Set the style, without that of the program that made the picture. The
*  plus sign requests that temporary attributes be recognised.
      CALL AST_CLEAR( IPLOT, 'COLOUR(CURVES),WIDTH(CURVES),'//
     :                'STYLE(CURVES),COLOUR(MARKERS),WIDTH(MARKERS),'//
     :                'STYLE(MARKERS),SIZE(MARKERS)', STATUS )
      CALL KPG1_ASSET( APP, '+STYLE', IPLOT, STATUS )
      IF ( COLOUR .GE. 0 ) THEN
         CALL AST_SETI( IPLOT, 'COLOUR(CURVES)', COLOUR, STATUS )
         CALL AST_SETI( IPLOT, 'COLOUR(MARKERS)', COLOUR, STATUS )
      END IF

*  Tidy up.
      CALL AST_EXPORT( IWCS, STATUS )
      CALL AST_EXPORT( IPLOT, STATUS )
 99   CONTINUE
      CALL AST_END( STATUS )
      IF ( STATUS .NE. SAI__OK ) CALL ESP1_IMCLS( IWCS, IPLOT, STATUS )

      END
