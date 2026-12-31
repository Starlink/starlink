      SUBROUTINE OPEN_TRACK( STATUS )
*+
*  Name:
*     OPEN_TRACK

*  Purpose:
*     Reads the track of a spectrum.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL OPEN_TRACK( STATUS )

*  Description:
*     This routine asks for the file with the track of a spectrum, and
*     stores the spline and the polynomial that TRACK has fitted. After
*     that GET_TRACK gives the position of the spectrum in any row.
*
*     Each task that uses a track calls this routine once, as a program
*     can run several tasks with different tracks. Everything is read
*     here, so that nothing of the file is mapped or located after it.

*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  ADAM Parameters:
*     TRACK = NDF (Read)
*        The file that TRACK has made.

*  Prior Requirements:
*     -  An NDF context has begun. The NDF is released when it ends.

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
      INCLUDE 'DAT_PAR'          ! HDS constants
      INCLUDE 'CNF_PAR'          ! For CNF_PVAL function

*  Global Variables:
      INCLUDE 'PAM_TRK'          ! The track of the task
*        TKKNOT( TKMKNT ) = DOUBLE PRECISION (Write)
*           Rows of the knots
*        TKSPL( TKMSPL ) = DOUBLE PRECISION (Write)
*           Coefficients of the spline
*        TKPOL( TKMPOL ) = DOUBLE PRECISION (Write)
*           Coefficients of the polynomial
*        TKNSPL = INTEGER (Write)
*           Number of splines
*        TKNORD = INTEGER (Write)
*           Order of the splines
*        TKNPOL = INTEGER (Write)
*           Number of polynomial coefficients

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( DAT__SZLOC ) LOC ! Locator to the TRACK structure
      CHARACTER * ( DAT__SZLOC ) XLOC ! Locator to the extension
      INTEGER DIM                ! Number of elements in the data array
      INTEGER EL                 ! Number of elements that are read
      INTEGER IPDATA             ! Pointer to the data array
      INTEGER NDIM               ! Number of dimensions
      INTEGER TRACK              ! NDF identifier

*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  A number that is not in the file is an error below.
      TKNPOL = 0
      TKNSPL = 0
      TKNORD = 0

      CALL NDF_ASSOC( 'TRACK', 'READ', TRACK, STATUS )
      CALL NDF_XGT0I( TRACK, 'PAMELA', 'TRACK.NPOLY', TKNPOL, STATUS )
      CALL NDF_XGT0I( TRACK, 'PAMELA', 'TRACK.NSPLINE', TKNSPL, STATUS )
      CALL NDF_XGT0I( TRACK, 'PAMELA', 'TRACK.NORD', TKNORD, STATUS )

*  The data array of the NDF holds the polynomial, if there is one.
      IF ( TKNPOL .GT. 0 .AND. STATUS .EQ. SAI__OK ) THEN
         CALL NDF_DIM( TRACK, 1, DIM, NDIM, STATUS )
         IF ( STATUS .EQ. SAI__OK ) THEN
            IF ( DIM .NE. TKNPOL ) THEN
               STATUS = SAI__ERROR
               CALL ERR_REP( 'OPEN_TRACK', 'Conflict between '//
     :                       'PAMELA.TRACK.NPOLY and actual number '//
     :                       'of coefficients', STATUS )
            ELSE IF ( TKNPOL .GT. TKMPOL ) THEN
               STATUS = SAI__ERROR
               CALL MSG_SETI( 'N', TKNPOL )
               CALL MSG_SETI( 'MAX', TKMPOL )
               CALL ERR_REP( 'OPEN_TRACK', 'The track has ^N '//
     :                       'polynomial coefficients, and ^MAX are '//
     :                       'possible', STATUS )
            END IF
         END IF
         CALL NDF_MAP( TRACK, 'Data', '_DOUBLE', 'READ', IPDATA, EL,
     :                 STATUS )
         IF ( STATUS .EQ. SAI__OK ) THEN
            CALL TDATD( %VAL( CNF_PVAL( IPDATA ) ), TKPOL, TKNPOL )
         END IF
         CALL NDF_UNMAP( TRACK, 'Data', STATUS )
      END IF

*  Read the knots and the coefficients of the spline.
      CALL NDF_XLOC( TRACK, 'PAMELA', 'READ', XLOC, STATUS )
      CALL DAT_FIND( XLOC, 'TRACK', LOC, STATUS )
      CALL CMP_GET1D( LOC, 'XKNOT', TKMKNT, TKKNOT, EL, STATUS )
      IF ( STATUS .EQ. SAI__OK .AND.
     :     TKNSPL + 2 * TKNORD - 1 .NE. EL ) THEN
         STATUS = SAI__ERROR
         CALL ERR_REP( 'OPEN_TRACK', 'Incorrect number of knots given '
     :                 //'NSPLINE & NORD', STATUS )
      END IF
      CALL CMP_GET1D( LOC, 'CSPLINE', TKMSPL, TKSPL, EL, STATUS )
      IF ( STATUS .EQ. SAI__OK .AND.
     :     TKNSPL + TKNORD - 1 .NE. EL ) THEN
         STATUS = SAI__ERROR
         CALL ERR_REP( 'OPEN_TRACK', 'Incorrect number of coeffs '//
     :                 'given NSPLINE & NORD', STATUS )
      END IF
      CALL DAT_ANNUL( LOC, STATUS )
      CALL DAT_ANNUL( XLOC, STATUS )
      CALL NDF_ANNUL( TRACK, STATUS )

      END
