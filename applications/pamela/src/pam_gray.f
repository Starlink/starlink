      SUBROUTINE PAM_GRAY( NX, NY, DATA, XLO, YLO, LOW, HIGH, STATUS )
*+
*  Name:
*     PAM_GRAY

*  Purpose:
*     Draws a gray image in the plot that PAM_PLOT has started.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_GRAY( NX, NY, DATA, XLO, YLO, LOW, HIGH, STATUS )

*  Description:
*     This routine draws an array as an image, in which the center of a
*     pixel is at the numbers of its column and row. LOW has the color
*     of the background, HIGH that of the axes, and the values between
*     them a mixture of the two.
*
*     The image hides what is below it, so it is drawn before the axes.
*
*     There is no image if LOW and HIGH are equal, and the user is told
*     so.

*  Arguments:
*     NX = INTEGER (Given)
*        The number of columns.
*     NY = INTEGER (Given)
*        The number of rows.
*     DATA( NX, NY ) = REAL (Given)
*        The values. A bad one is less than any limit, and has the color
*        of the lower one of LOW and HIGH.
*     XLO = INTEGER (Given)
*        The number of the first column.
*     YLO = INTEGER (Given)
*        The number of the first row.
*     LOW = REAL (Given)
*        The value with the color of the background.
*     HIGH = REAL (Given)
*        The value with the color of the axes.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Prior Requirements:
*     -  PAM_PLOT has been called with linear axes.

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

*  Arguments Given:
      INTEGER NX
      INTEGER NY
      REAL DATA( NX, NY )
      INTEGER XLO
      INTEGER YLO
      REAL LOW
      REAL HIGH

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      REAL TR( 6 )               ! Transformation from indices to pixels

*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      IF( LOW .EQ. HIGH ) THEN
         CALL MSG_SETR( 'LOW', LOW )
         CALL MSG_OUT( ' ', 'The image is blank, because its lower '//
     :                 'and upper limit are both ^LOW.', STATUS )
      ELSE
         TR( 1 ) = REAL( XLO - 1 )
         TR( 2 ) = 1.0
         TR( 3 ) = 0.0
         TR( 4 ) = REAL( YLO - 1 )
         TR( 5 ) = 0.0
         TR( 6 ) = 1.0
         CALL PGGRAY( DATA, NX, NY, 1, NX, 1, NY, HIGH, LOW, TR )
      END IF

      END
