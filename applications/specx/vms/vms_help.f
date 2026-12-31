      SUBROUTINE VMS_HELP( TOPIC, IFAIL )
*+
*  Name:
*     VMS_HELP

*  Purpose:
*     Provide Specx on-line help.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL SPE_HELP( STATUS )

*  Arguments:
*     TOPIC = CHARACTER * ( * ) (Given)
*        A initial topic to be looked for in the library. If this is not
*        given, the top level of the library will be presented.
*     IFAIL = INTEGER (Given and Returned)
*        The global status.

*  Description:
*     This routine interfaces the portable help library for Specx
*     package with a terminal. The argument TOPIC is used only for
*     the initial entry into the help library. The user can then
*     navigate through the library with the following responses to the
*     prompt:
*     -  A blank response gets you one level up in the topic hierarchy.
*     -  A question mark (?) re-displays the current topic.
*     -  An end-of-file character exits spe_help. Note that this is
*        Ctrl-z under VMS but usually Ctrl-d under Unix.
*     -  Any normal text specifies (sub-) topics to look for.
*     -  Each blank-separated word stands for one topic in the
*        hierarchy. E.g. three blank-separated words go down three
*        levels in the hierarchy.
*     -  Each underscore-separated word stands for an
*        underscore-separated word in a single topic
*     -  Words (whether separated by blanks or underscores) that are not
*        unique topics or include wild card characters are expanded and
*        help is given on all matching topics. Wild card characters are
*        % for a single character and * for any number of characters
*        including none. In the word expansion A_G_N would match
*        active_galactic_nuclei, which is one topic. The same is true
*        for A*_G*_N* or active or active*.
*
*     The answers come from GET_ALINE as all others do, so that an interrupt
*     goes back to the prompt of Specx. SHL_GETHLP does not do here: after an
*     interrupt during its READ statement no other READ can follow.
*
*     When the help text to be printed is longer than the terminal page,
*     then the user is asked to press the Return key before proceeding
*     with output. At this point, too, can an end-of-file character be
*     given to exit spe_help immediately.

*  Authors:
*     hme: Horst Meyerdierks (UoE, Starlink)
*     timj: Tim Jenness (JAC, Hawaii)
*     {enter_new_authors_here}

*  History:
*     09 Dec 1993 (hme):
*        Original version, adapted from Specdre's SPE_HELP.
*     28 Jul 2004 (timj):
*        Now uses SHL library (simplifies this a lot)
*     19 Oct 2004 (timj):
*        SHL_GETHLP interface change
*     {enter_further_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER * ( * ) TOPIC

*  Status:
      INTEGER IFAIL              ! Global status

*  External References:

      INTEGER CHR_LEN            ! Used length of a string
      INTEGER HLP_HELP           ! Interactive help
      INTEGER HELP_ANSWER        ! Get an answer of the user
      INTEGER HELP_LINE          ! Print a line of the help text
      EXTERNAL HELP_ANSWER
      EXTERNAL HELP_LINE
      EXTERNAL HLP_NAMETR        ! Translate a library name

*  Global Variables:
      INTEGER PAGE               ! Number of lines on a page
      INTEGER NLINE              ! Number of lines printed on this page
      LOGICAL ACTIVE             ! False if the user does not want more
      CHARACTER * ( 80 ) NEXT    ! Topics given at the end of a page
      COMMON / HELP_PAGE / PAGE, NLINE, ACTIVE
      COMMON / HELP_NEXT / NEXT

*  Local Variables:
      INTEGER ISTAT              ! Status of the help system
      INTEGER STATUS             ! Global status
      INTEGER WIDTH              ! Width of the terminal
      CHARACTER * ( 80 ) ERRMSG  ! Error message of the help system
      CHARACTER * ( 132 ) LIBRA  ! Help library name

*.

*  Check inherited global status.
      IF ( IFAIL .NE. 0 ) RETURN

*  Begin a new Starlink error context.
      STATUS = SAI__OK
      CALL ERR_MARK

*  Call SHL routine to determine help library
      CALL SHL_TRNVAR( 'SPECX', .TRUE., LIBRA, STATUS )

*  Start with a new page of the size of the terminal
      NLINE = 0
      ACTIVE = .TRUE.
      NEXT = ' '
      CALL ONE_SCRSZ( WIDTH, PAGE, STATUS )

*  Show the topic, and those that the user asks for then. (The help system
*  does not use the logical unit number.)
      IF ( STATUS .EQ. SAI__OK ) THEN
         ISTAT = HLP_HELP( HELP_LINE, WIDTH,
     :                     TOPIC( : CHR_LEN( TOPIC ) ), 0,
     :                     LIBRA( : CHR_LEN( LIBRA ) ), 1,
     :                     HELP_ANSWER, HLP_NAMETR )
         IF ( ISTAT .NE. 1 ) THEN
            CALL HLP_ERRMES( ISTAT, ERRMSG )
            CALL MSG_SETC( 'ERR', ERRMSG )
            CALL MSG_SETC( 'TOPIC', TOPIC )
            CALL MSG_SETC( 'LIB', LIBRA )
            STATUS = SAI__ERROR
            CALL ERR_REP( 'VMS_HELP_ERR',
     :        'Error accessing help on topic ''^TOPIC'' in library '//
     :        '^LIB. Reason was "^ERR". ', STATUS )
         END IF
      END IF

*  Tidy up error context
      IF ( STATUS .NE. SAI__OK ) CALL ERR_FLUSH( STATUS )
      CALL ERR_RLSE

*  Return.
      END

      INTEGER FUNCTION HELP_LINE( STRING )
*+
*  Name:
*     HELP_LINE

*  Purpose:
*     Print a line of the help text.

*  Language:
*     Starlink Fortran 77

*  Description:
*     The help system calls this routine. At the end of a page the user is
*     asked to press the Return key. After any other answer the rest of the
*     text is left out.

*  Arguments:
*     STRING = CHARACTER * ( * ) (Given)
*        The line.

*  Returned Value:
*     HELP_LINE = INTEGER
*        1, which tells the help system that all is well.

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Arguments Given:
      CHARACTER * ( * ) STRING

*  External References:
      INTEGER CHR_LEN            ! Used length of a string

*  Global Variables:
      INTEGER PAGE               ! Number of lines on a page
      INTEGER NLINE              ! Number of lines printed on this page
      LOGICAL ACTIVE             ! False if the user does not want more
      CHARACTER * ( 80 ) NEXT    ! Topics given at the end of a page
      COMMON / HELP_PAGE / PAGE, NLINE, ACTIVE
      COMMON / HELP_NEXT / NEXT

*.

      HELP_LINE = 1

*  At the end of a page ask whether to go on. (There is no page if the
*  height of the terminal is not known.)
      IF ( ACTIVE .AND. PAGE .GT. 1 .AND. NLINE .GE. PAGE - 3 ) THEN
         PRINT *
         CALL HELP_ASK( ' Press RETURN to continue ... ', NEXT )
         IF ( NEXT .NE. ' ' ) ACTIVE = .FALSE.
         NLINE = 0
      END IF

*  An interrupt of the user waits for the end of the output.
      IF ( ACTIVE ) THEN
         CALL HOLD_SIGNALS
         IF ( NLINE .EQ. 0 ) WRITE( 6, '( // )' )
         WRITE( 6, '( 1X, A )' ) STRING( : CHR_LEN( STRING ) )
         NLINE = NLINE + 1
         CALL RELEASE_SIGNALS
      END IF

      END

      INTEGER FUNCTION HELP_ANSWER( STRING, PROMPT, LENGTH )
*+
*  Name:
*     HELP_ANSWER

*  Purpose:
*     Get the next topics from the user of the help.

*  Language:
*     Starlink Fortran 77

*  Description:
*     The help system calls this routine. If the user has given topics at the
*     end of a page these are returned. After the end of the input an empty
*     string is returned each time, which leaves the help.

*  Arguments:
*     STRING = CHARACTER * ( * ) (Returned)
*        The topics.
*     PROMPT = CHARACTER * ( * ) (Given)
*        The prompt.
*     LENGTH = INTEGER (Returned)
*        The used length of STRING.

*  Returned Value:
*     HELP_ANSWER = INTEGER
*        1, which tells the help system that all is well.

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Arguments Given:
      CHARACTER * ( * ) PROMPT

*  Arguments Returned:
      CHARACTER * ( * ) STRING
      INTEGER LENGTH

*  External References:
      INTEGER CHR_LEN            ! Used length of a string

*  Global Variables:
      INTEGER PAGE               ! Number of lines on a page
      INTEGER NLINE              ! Number of lines printed on this page
      LOGICAL ACTIVE             ! False if the user does not want more
      CHARACTER * ( 80 ) NEXT    ! Topics given at the end of a page
      COMMON / HELP_PAGE / PAGE, NLINE, ACTIVE
      COMMON / HELP_NEXT / NEXT

*.

      HELP_ANSWER = 1

      IF ( NEXT .NE. ' ' ) THEN
         ACTIVE = .TRUE.
      ELSE IF ( ACTIVE ) THEN
         CALL HELP_ASK( ' ' // PROMPT, NEXT )
      END IF
      STRING = NEXT
      LENGTH = CHR_LEN( STRING )
      NEXT = ' '
      NLINE = 0

      END

      SUBROUTINE HELP_ASK( PROMPT, ANSWER )
*+
*  Name:
*     HELP_ASK

*  Purpose:
*     Get an answer from the user of the help.

*  Language:
*     Starlink Fortran 77

*  Description:
*     After the end of the input the answer is blank, and no more text is
*     printed.

*  Arguments:
*     PROMPT = CHARACTER * ( * ) (Given)
*        The prompt.
*     ANSWER = CHARACTER * ( * ) (Returned)
*        The answer without leading blanks.

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Arguments Given:
      CHARACTER * ( * ) PROMPT

*  Arguments Returned:
      CHARACTER * ( * ) ANSWER

*  External References:
      INTEGER GET_ALINE          ! Read a line

*  Global Variables:
      INTEGER PAGE               ! Number of lines on a page
      INTEGER NLINE              ! Number of lines printed on this page
      LOGICAL ACTIVE             ! False if the user does not want more
      COMMON / HELP_PAGE / PAGE, NLINE, ACTIVE

*  Local Variables:
      INTEGER ISTAT              ! Length of the line, or -1 at the end
      CHARACTER * ( 132 ) LINE   ! The line

*.

      CALL AT_INPUT( 1 )
      ISTAT = GET_ALINE( LINE, PROMPT, 0 )
      CALL AT_INPUT( 0 )

      IF ( ISTAT .EQ. -1 ) THEN
         ANSWER = ' '
         ACTIVE = .FALSE.
         PRINT *
      ELSE
         CALL CHR_CLEAN( LINE )
         CALL CHR_LDBLK( LINE )
         ANSWER = LINE
      END IF

      END
