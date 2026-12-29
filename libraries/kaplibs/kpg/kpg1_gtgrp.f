      SUBROUTINE KPG1_GTGRP( PARAM, IGRP, SIZE, STATUS )
*+
*  Name:
*     KPG1_GTGRP

*  Purpose:
*     Obtains a group of strings from the environment.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL KPG1_GTGRP( PARAM, IGRP, SIZE, STATUS )

*  Description:
*     This routine obtains  group of strings using the specified
*     parameter, and returns them in a GRP group (see SUN/150).
*
*     The user specifies the strings by supplying a GRP group expression
*     for the parameter value. If the final character in the supplied
*     string is the group "flag character" (a minus sign by default), then
*     the user is re-prompted for another group expression, and the strings
*     specified by the second group expression are appended to the
*     returned group. This continues until a group expression is supplied
*     which does not end with the continuation character, or a null value is
*     supplied (which is annulled).
*
*     Normally, the "current value" for the parameter on exit would be
*     the final group expression. If more than one group expression was
*     supplied, then this will not represent the entire group. For this
*     reason, this routine concatenates all the group expressions supplied,
*     and stores the total group expression as the parameter value before
*     exiting. Since a new value is stored for the parameter, the parameter
*     should ne be given an access mode of READ in the interface file.
*
*     If a null value is supplied the first time the parameter value is
*     obtained, then the PAR__NULL status is returned, and SIZE is returned
*     as zero (a valid GRP identifier is still returned however). If a null
*     value is supplied on a subsequent access to the parameter, then the
*     PAR__NULL status is annulled, and the group is returned containing
*     any values obtained earlier.
*
*     Each "#" in the group expression starts a comment. KPG1_GTGCL can
*     accept the HTML code of a colour.

*  Arguments:
*     PARAM = CHARACTER * ( * ) (Given)
*        The name of the parameter to use.
*     IGRP = INTEGER (Given and Returned)
*        The group to use. If this is GRP__NOID then a new group is
*        created with default control characters and its identifier is
*        returned. If the group already exists, its contents are discarded
*        before adding new strings.
*     SIZE = INTEGER (Returned)
*        The total size of the returned group. Returned equal to zero if an
*        error occurs.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Copyright:
*     Copyright (C) 1998 Central Laboratory of the Research Councils.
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
*     18-MAR-1998 (DSB):
*        Original version.
*     6-OCT-2009 (DSB):
*        Use SUBPAR_CURSAV to save the concatenated group expression rather
*        than SUBPAR_PUTNAME.
*     28-DEC-2026 (TIMJ):
*        Call KPG1_GTGCL.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER PARAM*(*)
      INTEGER IGRP

*  Arguments Returned:
      INTEGER SIZE

*  Status:
      INTEGER STATUS             ! Global status

*.

*  Initialize the returned size.
      SIZE = 0

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL KPG1_GTGCL( PARAM, .FALSE., IGRP, SIZE, STATUS )

      END
