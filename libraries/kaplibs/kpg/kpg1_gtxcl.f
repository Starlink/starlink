      SUBROUTINE KPG1_GTXCL( PARAM, IGRP, SIZE, ADDED, FLAG, STATUS )
*+
*  Name:
*     KPG1_GTXCL

*  Purpose:
*     Obtains a group expression in which "#" can start a colour.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL KPG1_GTXCL( PARAM, IGRP, SIZE, ADDED, FLAG, STATUS )

*  Description:
*     This routine obtains a GRP group expression from the environment
*     and appends the strings that it gives to a group, as GRP_GROUP
*     does (see SUN/150). The only difference is that the HTML code of a
*     colour does not start a comment in it. See KPG1_GRPCL, which
*     expands the expression. Keep the rest of this routine in step with
*     GRP_GROUP.
*
*     The value of the parameter is what the user supplied. If an error
*     occurs while the expression is expanded, the user is asked for
*     another one.

*  Arguments:
*     PARAM = CHARACTER * ( * ) (Given)
*        The name of the parameter to use.
*     IGRP = INTEGER (Given)
*        The group to which the strings are appended.
*     SIZE = INTEGER (Returned)
*        The number of strings in the group, and 1 if an error occurs
*        while it is empty.
*     ADDED = INTEGER (Returned)
*        The number of strings added to the group.
*     FLAG = LOGICAL (Returned)
*        Whether the last character is the flag character of the group.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Notes:
*     -  STATUS is PAR__NULL if a null value (!) is given for the
*     parameter.

*  Copyright:
*     Copyright (C) 1992, 1993, 1994 Science & Engineering Research
*                   Council.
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
*     DSB: David S. Berry (STARLINK)
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     28-DEC-2026 (TIMJ):
*        Original version, from GRP_GROUP by DSB.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'GRP_PAR'          ! GRP constants
      INCLUDE 'PAR_ERR'          ! PAR error constants
      INCLUDE 'DAT_ERR'          ! HDS error constants

*  Arguments Given:
      CHARACTER PARAM*(*)
      INTEGER IGRP

*  Arguments Returned:
      INTEGER SIZE
      INTEGER ADDED
      LOGICAL FLAG

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER GRPEXP*(GRP__SZGEX) ! The group expression
      INTEGER IPAR               ! SUBPAR pointer to the parameter
      INTEGER SIZE0              ! Size of the group on entry
*.

*  Initialise.
      SIZE = 1
      ADDED = 0
      FLAG = .FALSE.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Ensure that error reports are deferred.
      CALL ERR_MARK

*  Save the current size of the group.
      SIZE0 = 1
      CALL GRP_GRPSZ( IGRP, SIZE0, STATUS )
      SIZE = SIZE0

*  Get a group expression from the environment.
 10   CONTINUE
      CALL SUBPAR_FINDPAR( PARAM, IPAR, STATUS )
      CALL SUBPAR_GETNAME( IPAR, GRPEXP, STATUS )

*  Abort if an error has occurred.
      IF ( STATUS .NE. SAI__OK ) GO TO 999

*  Append the strings to the group.
      CALL KPG1_GRPCL( GRPEXP, IGRP, SIZE, ADDED, FLAG, STATUS )

*  If that fails, tell the user, forget the value and ask for another.
      IF( STATUS .NE. SAI__OK ) THEN
         CALL MSG_SETC( 'P', PARAM )
         CALL ERR_REP( 'KPG1_GTXCL_ERR1', 'Unable to associate a '//
     :                 'group of names with parameter %^P.', STATUS )
         CALL ERR_FLUSH( STATUS )
         CALL SUBPAR_CANCL( IPAR, STATUS )
         IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
         GO TO 10
      END IF

 999  CONTINUE

*  Report an error with the name of the parameter. The text for a null
*  value and for an aborted request replaces that of the parameter
*  system.
      IF( STATUS .EQ. PAR__NULL ) THEN
         CALL ERR_ANNUL( STATUS )
         STATUS = PAR__NULL
         CALL MSG_SETC( 'P', PARAM )
         CALL ERR_REP( 'KPG1_GTXCL_ERR2', 'Null group expression '//
     :                 'given for the %^P parameter.', STATUS )

      ELSE IF ( STATUS .EQ. PAR__ABORT ) THEN
         CALL ERR_ANNUL( STATUS )
         STATUS = PAR__ABORT
         CALL MSG_SETC( 'P', PARAM )
         CALL ERR_REP( 'KPG1_GTXCL_ERR3', 'Aborted attempt to '//
     :                 'associate a group expression with the %^P '//
     :                 'parameter.', STATUS )

      ELSE IF( STATUS .EQ. DAT__TRUNC ) THEN
         CALL MSG_SETC( 'P', PARAM )
         CALL ERR_REP( 'KPG1_GTXCL_ERR4', 'The list of values '//
     :                 'supplied for parameter %^P was too long.',
     :                 STATUS )

      ELSE IF( STATUS .NE. SAI__OK ) THEN
         CALL MSG_SETC( 'P', PARAM )
         CALL ERR_REP( 'KPG1_GTXCL_ERR5', 'Unable to associate a '//
     :                 'group of names with parameter %^P.', STATUS )
      END IF

*  Return the initial size after an error. If it was zero, return 1 to
*  avoid adjustable array dimension errors.
      IF( STATUS .NE. SAI__OK ) SIZE = MAX( 1, SIZE0 )

*  Release the error stack.
      CALL ERR_RLSE

      END
