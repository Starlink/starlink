      SUBROUTINE AGP_NPIX( WHOLE, XSIZE, YSIZE, STATUS )
*+
*  Name:
*     AGP_NPIX

*  Purpose:
*     Inquire how many pixels of the screen the viewport has

*  Invocation:
*     CALL AGP_NPIX( WHOLE, XSIZE, YSIZE, STATUS )

*  Description:
*     This routine returns how many pixels there are across and up the
*     current PGPLOT viewport, or the whole view surface. An application
*     can use it to choose the detail of what it draws, such as the number
*     of elements of an array that are averaged for one pixel.
*
*     The page of a window has the size with which it was made, and the
*     window shows it larger or smaller if the user has changed the size
*     of the window. The size returned is that of the viewport in the
*     window as it is now. A screen can have several pixels for each unit
*     of the page also in a window that nobody has changed.
*
*     The size is that in device units, which PGQVP and PGQVSZ return, if
*     the device is not a window, if the size of the window cannot be
*     found, for instance because the user has just closed it, and with
*     versions of PGPLOT that do not have PAGE PIXELS as an item of
*     PGQINF.

*  Arguments:
*     WHOLE = LOGICAL (Given)
*        If true, the size of the whole view surface is returned and not
*        that of the viewport.
*     XSIZE = REAL (Returned)
*        The width in pixels. It need not be a whole number.
*     YSIZE = REAL (Returned)
*        The height in pixels. It need not be a whole number.
*     STATUS = INTEGER (Given and Returned)
*        The global status

*  Notes:
*     -  A PGPLOT device must be open, and its page must not be divided
*     into panels by PGSUBP or PGBEG.
*     -  Use this only to choose the detail of a plot. Positions and sizes
*     on the page, and in the database, are in device units.

*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful,but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*  Authors:
*     TIMJ: Tim Jenness

*  History:
*     31-DEC-2026 (TIMJ):
*        Original version.
*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'SAE_PAR'

*  Arguments Given:
      LOGICAL WHOLE

*  Arguments Returned:
      REAL XSIZE
      REAL YSIZE

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER TEXT*40            ! Size of the page on the screen
      INTEGER IOS                  ! Fortran I/O status
      INTEGER NC                   ! Used length of TEXT
      INTEGER NPX                  ! Width of the page on the screen
      INTEGER NPY                  ! Height of the page on the screen
      REAL SX1, SX2, SY1, SY2      ! Bounds of the view surface
      REAL X1, X2, Y1, Y2          ! Bounds of the viewport
*.

*  Initialize
      XSIZE = 0.0
      YSIZE = 0.0

*  Check status on entry
      IF( STATUS .NE. SAI__OK ) RETURN

*  Get the size in device units.
      CALL PGQVSZ( 3, SX1, SX2, SY1, SY2 )
      IF( WHOLE ) THEN
         XSIZE = SX2 - SX1
         YSIZE = SY2 - SY1
      ELSE
         CALL PGQVP( 3, X1, X2, Y1, Y2 )
         XSIZE = X2 - X1
         YSIZE = Y2 - Y1
      END IF

*  A window says how many pixels it has for its page now. The reply is
*  "?" for any other device, which cannot be read as numbers.
      CALL PGQINF( 'PAGE PIXELS', TEXT, NC )
      READ( TEXT, *, IOSTAT = IOS ) NPX, NPY
      IF( IOS .EQ. 0 .AND. SX2 .GT. SX1 .AND. SY2 .GT. SY1 ) THEN
         IF( NPX .GT. 0 .AND. NPY .GT. 0 ) THEN
            XSIZE = XSIZE*( REAL( NPX )/( SX2 - SX1 ) )
            YSIZE = YSIZE*( REAL( NPY )/( SY2 - SY1 ) )
         END IF
      END IF

      END
