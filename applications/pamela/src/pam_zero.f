      SUBROUTINE PAM_ZERO( STATUS )
*+
*  Name:
*     PAM_ZERO

*  Purpose:
*     Draws a line at zero in the plot that PAM_PLOT has started.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_ZERO( STATUS )

*  Description:
*     This routine draws a horizontal line at zero over the whole width
*     of the plot, and leaves the color of PGPLOT as it was.

*  Arguments:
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

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      INTEGER COLOR              ! Color index before the line
      REAL X1, X2                ! Ends of the X axis
      REAL Y1, Y2                ! Ends of the Y axis

*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL PGQWIN( X1, X2, Y1, Y2 )
      CALL PGQCI( COLOR )
      CALL PGSCI( 5 )
      CALL PGMOVE( X1, 0.0 )
      CALL PGDRAW( X2, 0.0 )
      CALL PGSCI( COLOR )

      END
