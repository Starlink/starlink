/*+
 * Name:
 *    run_specx

 * Purpose:
 *    Sets up signal handling and runs the Specx main routine.

 * Language:
 *    ANSI C

 * Description:
 *    This function sets up handlers for most signals and then
 *    activates the main Specx Fortran subroutine. The signal handling is
 *    done is C because there seems to be no way of doing a long jump in
 *    fortran (i.e. a GOTO from one subroutine back to a place in a higher
 *    level subroutine). The standard C library functions "longjmp" and
 *    "setjmp" are therefore used for this purpose. There is a restriction on
 *    the use of these library functions in that the function into which the
 *    jump is to be made must still be active at the time of the jump (i.e. it
 *    must not have returned). The only place to put a function so that it is
 *    guaranteed not to have returned is at the very top level (the scl_main.f
 *    routine would have done were it not for the fact that the destination of
 *    the jump must be written in C). For this reason, it is necessary to put
 *    a C layer on top of the main dipso subroutine.

 * Notes:
 *    To produce the executable, this function must first be compiled
 *    to produce an object module ("cc -c run_specx.c"), and then linked in
 *    with the other Specx routines using f77
 *    ("f77 -o specx run_specx.o scl_main.f ...").

 * Authors:
 *    dsb: David Berry (STARLINK)
 *    hme: Horst Meyerdierks (UoE, Starlink)
 *    ajc: Alan Chipperfield (RAL, Starlink)
 *    timj: Tim Jenness (JAC, Hawaii)
 *    {enter_new_authors_here}

 * History:
 *    20 Sep 1994 (dsb):
 *       Original version.
 *    05 Oct 1995 (hme):
 *       Copied and adapted from Dipso for use in Specx.
 *    02 Aug 2000 (ajc):
 *       Don't use SIGSYS and SIGEMT if not defined (on Linux)
 *    22 Aug 2005 (timj):
 *       Reintegrate the DIPSO changes
 *    02 Sep 2005 (timj):
 *       Now use C main and inti runtime library. Do not try to
 *       stay running if SIGBUS or SIGSEGV occurs.
 *    07 Mar 2009 (timj):
 *       Integrate dipso changes for HAVE_FC_MAIN
 *    {enter_changes_here}

 * Bugs:
 *    {note_any_bugs_here}

*-
*/

#if HAVE_CONFIG_H
#  include <config.h>
#endif

#include <errno.h>
#include <setjmp.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "f77.h"

#if HAVE_FLOATINGPOINT_H
# include <floatingpoint.h>
#endif

void hand1( int );
void hand2( int );
struct sigaction act, oact;

/* What the signal handlers and the Fortran routines tell each other. */
static volatile sig_atomic_t started = 0;  /* Specx has read its dump file */
static volatile sig_atomic_t leaving = 0;  /* The command EXIT has begun */
static volatile sig_atomic_t waiting = 0;  /* Specx waits for the user */
static volatile sig_atomic_t holding = 0;  /* Number of HOLD_SIGNALS calls */

/* Signals that came and still have to have their effect. */
static volatile sig_atomic_t gone = 0;     /* A hangup: no more terminal */
static volatile sig_atomic_t ending = 0;   /* A request to terminate */
static volatile sig_atomic_t noted = 0;    /* The first interrupt */
static volatile sig_atomic_t again = 0;    /* The next, in the same command */

/* The signals that the user or the system sends to stop something, and the
 * one that tells that a command has not stopped in time. */
static sigset_t requests;

/* The seconds that a command has to get to a place where it can stop. */
#define GRACE 1

/* The seconds that were left of an alarm that was set before SPECX began. */
static volatile sig_atomic_t alarm_left = 0;

extern F77_SUBROUTINE(scl_main)( INTEGER(n) );
extern F77_SUBROUTINE(ndf_end)( INTEGER(status) );
extern F77_SUBROUTINE(hds_stop)( INTEGER(status) );

F77_SUBROUTINE(can_stop)( void );
F77_SUBROUTINE(hold_signals)( void );
F77_SUBROUTINE(release_signals)( void );
F77_SUBROUTINE(at_input)( INTEGER(state) );
F77_SUBROUTINE(end_command)( void );
F77_SUBROUTINE(begin_exit)( void );
F77_INTEGER_FUNCTION(hung_up)( void );

static void describe( int sig );

/*  Global Variables: */
sigjmp_buf here;

/* FC_MAIN can be a macro expanding to the entry point used by the
 * Fortran RTL. When that is true assume all Fortran initialisations are
 * done, otherwise we need to take more care.
 */

#if HAVE_FC_MAIN
int FC_MAIN ( void ) {
#else
int main ( void ) {
#endif


/*  Local Variables: */
      DECLARE_INTEGER(n);

#if HAVE_IEEE_HANDLER

/*  Switch off ieee floating point exception handling, so that it doesn't
 *  interfere with the handling set up by the following calls to "signal".
 */
      ieee_handler( "set", "common", SIGFPE_ABORT );
      nonstandard_arithmetic();

#endif

      /* Initialise fortran runtime if not a fortran main */
#if ! HAVE_FC_MAIN
      cnfInitRTL( 0, NULL );
#endif

/*  Use the sigsetjmp function to define here to be the place to which the
 *  signal handling function will jump when a signal is detected. Zero is
 *  returned on the first invocation of sigsetjmp. If a signal is detected,
 *  a jump is made into sigsetjmp which then returns a positive signal
 *  identifier. The jump also unblocks the signals that the handler or
 *  readline has blocked. */
      n = sigsetjmp( here, 1 );
      if( n ) describe( n );

/*  Set up handlers for the signals we want to catch. If any of these
 *  signals occur, the function "hand" will be called.
 *  One requirement in Specx is to catch user interrupts via Ctrl-C.
 *  These should go back to the prompt. The other requirement is that
 *  signals that abort Specx should cause NDF and HDS to be closed down
 *  properly so that open HDS files are not corrupted.
 *  A hangup does not interrupt a command, as it can come at any time, also
 *  while a file is written, and more than once. scl_main ends Specx after the
 *  command. If the hangup signal is ignored, e.g. by nohup, it stays so.
 *  A command can go on after these signals, so that system calls are
 *  restarted.
 *  The first requirement has been addressed by Remo Tilanus and the
 *  list of signals is (explanation after Nemeth et al., p. 65):
 *  SIGHUP   hangup, generated when terminal disconnects
 *  SIGINT   interrupt (Ctrl-C)
 *  SIGQUIT  quit
 *  SIGILL   illegal instruction
 *  SIGTRAP  trace trap
 *  SIGABRT  IOT trap - abort process
 *  SIGFPE   arithmetic exception
 *  SIGBUS   bus error
 *  SIGSEGV  segmentation violation
 *  SIGSYS   bad argument to system call

 *  Other signals that by default terminate the process are:
 *  SIGEMT    EMT trap - EMT instruction
 *  SIGKILL   kill
 *  SIGPIPE   write on pipe with no reader
 *  SIGALRM   alarm clock timeout
 *  SIGTERM   software termination signal
 *  SIGXCPU   CPU time limit exceeded
 *  SIGXFSZ   file size limit exceeded
 *  SIGVTALRM virtual time alarm
 *  SIGPROF   profiling timer alarm
 *  SIGUSR1   first user-defined signal
 *  SIGUSR2   second user-defined signal
 */
      act.sa_handler = hand1;
      act.sa_flags = SA_RESTART;
      sigemptyset (&requests);
      sigaddset (&requests, SIGHUP);
      sigaddset (&requests, SIGINT);
      sigaddset (&requests, SIGQUIT);
      sigaddset (&requests, SIGTERM);
      sigaddset (&requests, SIGALRM);
      act.sa_mask = requests;
      sigemptyset (&oact.sa_mask);
      sigaction( SIGHUP,   NULL, &oact );
      if( oact.sa_handler != SIG_IGN ) sigaction( SIGHUP,   &act, &oact );
      sigaction( SIGINT,   &act, &oact );
      sigaction( SIGQUIT,  &act, &oact );
      sigaction( SIGFPE,   &act, &oact );
      sigaction( SIGALRM,  &act, &oact );

#ifdef SIGSYS
      sigaction( SIGSYS,   &act, &oact );
#endif
      act.sa_handler = hand2;
      sigemptyset (&act.sa_mask);
#ifdef SIGEMT
      sigaction( SIGEMT,   &act, &oact );
#endif
      sigaction( SIGILL,   &act, &oact );
      sigaction( SIGTRAP,  &act, &oact );
      sigaction( SIGABRT,  &act, &oact );
      sigaction( SIGBUS,   &act, &oact );
      sigaction( SIGSEGV,  &act, &oact );
      sigaction( SIGKILL,  &act, &oact );
      sigaction( SIGPIPE,  &act, &oact );
      sigaction( SIGTERM,  &act, &oact );
      sigaction( SIGXCPU,  &act, &oact );
      sigaction( SIGXFSZ,  &act, &oact );
      sigaction( SIGVTALRM,&act, &oact );
      sigaction( SIGPROF,  &act, &oact );
      sigaction( SIGUSR1,  &act, &oact );
      sigaction( SIGUSR2,  &act, &oact );

/*  Now call the specx main routine, passing zero on the initial entry, but
 *  a positive signal identifier if a subsequent entry is being made as a
 *  result of a trapped signal. */
      F77_CALL(scl_main)( INTEGER_ARG( &n )  );

      return EXIT_SUCCESS;
}




/*+
 * Name:
 *    describe

 * Purpose:
 *    Tell the user which signal came.

 * Language:
 *    ANSI C

*-
*/
static void describe( int sig )
{
   const char *text;

   switch( sig )
     {
     case SIGHUP:  text = "(sighup): hangup"; break;
     case SIGINT:  text = "(sigint): interrupt (rubout)"; break;
     case SIGQUIT: text = "(sigquit): quit (ascii fs)"; break;
     case SIGILL:  text = "(sigill): illegal instruction"; break;
     case SIGABRT: text = "(sigabrt): abort"; break;
     case SIGFPE:  text = "(sigfpe): floating point exception"; break;
     case SIGBUS:  text = "(sigbus): bus error"; break;
     case SIGSEGV: text = "(sigsegv): segmentation violation"; break;
#ifdef SIGSYS
     case SIGSYS:  text = "(sigsys): bad argument to system call"; break;
#endif
     case SIGTERM: text = "(sigterm): termination signal from kill"; break;
     case SIGXCPU: text = "(sigxcpu): exceeded cpu limit"; break;
     case SIGXFSZ: text = "(sigxfsz): exceeded file size limit"; break;
     default:      text = "detected by signal handler"; break;
     }
   printf( "\n\n Signal %d %s\n\n", sig, text );
   fflush( stdout );
}




/*+
 * Name:
 *    say

 * Purpose:
 *    Print a line from a signal handler.

 * Language:
 *    ANSI C

 * Description:
 *    A handler may use neither the C library nor the Fortran library for
 *    this, as the signal can have interrupted them.

*-
*/
static void say( const char *line )
{
   size_t length = strlen( line );
   ssize_t done;

   while( length > 0 )
     {
        done = write( STDOUT_FILENO, line, length );
        if( done < 0 ) return;
        line += done;
        length -= (size_t) done;
     }
}




/*+
 * Name:
 *    go_back

 * Purpose:
 *    Abandon what Specx does, and go back to the prompt.

 * Language:
 *    ANSI C

 * Description:
 *    This function jumps to the location defined by the global variable
 *    "here", with the number of the signal. It is called in a signal handler
 *    or outside.
 *
 *    Before Specx has read its dump file it ends instead. EXIT would replace
 *    that file by one without the state of the last session. It also ends if
 *    a request to terminate has come that waits for the end of something.

*-
*/
static void go_back( int sig )
{
   struct sigaction ignore, handler;

   sigprocmask( SIG_BLOCK, &requests, NULL );
   leaving = 0;
   waiting = 0;
   holding = 0;
   if( ending ) hand2( SIGTERM );
   if( !started ) hand2( sig );
   if( again )
     {
/*  The alarm can have come since the signals are blocked. A signal that is
 *  pending is discarded as it is ignored. */
        alarm( 0 );
        ignore.sa_handler = SIG_IGN;
        ignore.sa_flags = 0;
        sigemptyset( &ignore.sa_mask );
        sigaction( SIGALRM, &ignore, &handler );
        sigaction( SIGALRM, &handler, NULL );
        alarm( alarm_left > GRACE ? alarm_left - GRACE : alarm_left );
     }
   noted = 0;
   again = 0;
   siglongjmp( here, sig );
}




/*+
 * Name:
 *    hand1

 * Purpose:
 *    Called when an ignorable exception or interrupt occured.

 * Language:
 *    ANSI C

 * Description:
 *    This function is called when an exception or interrupt
 *    signal is detected.
 *
 *    While Specx waits for the user, it jumps back to the prompt. A jump out
 *    of a command can do harm: files are left half written, the unit of a
 *    Fortran I/O statement stays locked, so that the next one that uses it
 *    ends Specx or waits forever, and Cairo cannot go on. So
 *    - a hangup has no effect before the end of the command. HUNG_UP tells
 *      that it came.
 *    - the first interrupt has no effect before the end of the command
 *      either, see END_COMMAND. After EXIT there is no more command, and
 *      Specx ends.
 *    - another interrupt in the same command has its effect at the next place
 *      where the command can stop: HOLD_SIGNALS, RELEASE_SIGNALS, CAN_STOP or
 *      its end. A command that does not get there in time calculates, or
 *      waits for another program that does not answer. Then SIGALRM jumps
 *      out of it, but not between HOLD_SIGNALS and RELEASE_SIGNALS.
 *    - an interrupt has no effect if Specx ends because of another signal.

 * Authors:
 *    DSB: David Berry (STARLINK)
 *    {enter_new_authors_here}

 * History:
 *    20-SEP-1994 (DSB):
 *       Original version.
 *    {enter_changes_here}

 * Bugs:
 *    {note_any_bugs_here}

*-
*/

/*  Entry point: */
void hand1( int sig )
{
   int error = errno;

   if( sig == SIGHUP )
     {
        gone = 1;
        if( waiting ) go_back( sig );
     }
   else if( sig == SIGALRM )
     {
        if( !again ) hand2( sig );
        if( !holding ) go_back( again );
     }
   else if( sig != SIGINT && sig != SIGQUIT )
     {
        go_back( sig );
     }
   else if( waiting )
     {
        go_back( sig );
     }
   else if( gone || ending )
     {
        ;
     }
   else if( !noted )
     {
        noted = sig;
        if( !leaving )
          say( "\n Interrupt: SPECX stops after this command."
               " Ctrl-C again stops it at once.\n" );
        else if( !holding )
          say( "\n Interrupt: SPECX ends all the same."
               " Ctrl-C again goes back to the prompt.\n" );
     }
   else if( !again )
     {
        again = sig;
        alarm_left = (sig_atomic_t) alarm( GRACE );
     }
   errno = error;
}




/*+
 * Name:
 *    hand2

 * Purpose:
 *    Called when an inevitable exception or interrupt occured.

 * Language:
 *    ANSI C

 * Description:
 *    This function is called when an exception or interrupt
 *    signal is detected. It calls NDF_END and HDS_STOP before exit().
 *    A request to terminate after HOLD_SIGNALS waits for RELEASE_SIGNALS,
 *    unless Specx waits for the user. After EXIT the first request has no
 *    effect, as Specx ends.

 * Authors:
 *    hme: Horst Meyerdierks (UoE, Starlink)
 *    {enter_new_authors_here}

 * History:
 *    05 Oct 1995 (hme):
 *       Original version.
 *    {enter_changes_here}

 * Bugs:
 *    {note_any_bugs_here}

*-
*/

/*  Entry point: */
void hand2( int sig )
{
   F77_INTEGER_TYPE status = 0;

   if( sig == SIGTERM && !waiting && ( holding || ( leaving && !ending ) ) )
     {
        ending = 1;
        return;
     }

   describe( sig );

   F77_CALL(ndf_end)(&status);
   F77_CALL(hds_stop)(&status);

   exit(sig);
}




/*+
 * Name:
 *    HOLD_SIGNALS, RELEASE_SIGNALS, CAN_STOP

 * Purpose:
 *    Complete something in spite of an interrupt, and tell where a command
 *    can stop.

 * Language:
 *    ANSI C, called from Fortran

 * Description:
 *    No interrupt (Ctrl-C), quit or terminate signal stops what is between
 *    the calls. RELEASE_SIGNALS makes up for it if it came. The calls can be
 *    nested. The outermost ones do not return if the user has interrupted the
 *    command twice, and neither does CAN_STOP, which is for a place that is
 *    not between them.
 *
 *    They belong around input and output that must not stay incomplete, and
 *    around values that change for a time. Where Specx can wait without
 *    limit, e.g. for another program or for an answer, there has to be a way
 *    out for the user, so that they do not belong there.
 *
 *    CAN_STOP belongs into each loop that can print many lines, once for a
 *    line. A slow terminal can take longer for them than a command has, and
 *    SIGALRM would jump out of a Fortran WRITE.

*-
*/
F77_SUBROUTINE(can_stop)( void )
{
   if( again && !holding ) go_back( again );
}

F77_SUBROUTINE(hold_signals)( void )
{
   F77_CALL(can_stop)();
   holding = holding + 1;
}

F77_SUBROUTINE(release_signals)( void )
{
   holding = holding - 1;
   if( holding ) return;
   if( ending && !leaving ) raise( SIGTERM );
   F77_CALL(can_stop)();
}




/*+
 * Name:
 *    AT_INPUT

 * Purpose:
 *    Tell whether Specx waits for the user.

 * Language:
 *    ANSI C, called from Fortran

 * Description:
 *    Call it with 1 before Specx waits for a line or for the cursor, and with
 *    0 after that. An interrupt or a hangup jumps back to the prompt from
 *    there. If one has come before, the first call does not return, and
 *    neither does it after a request to terminate.

*-
*/
F77_SUBROUTINE(at_input)( INTEGER(state) )
{
   GENPTR_INTEGER(state)

   waiting = *state;
   if( waiting && ending ) go_back( SIGTERM );
   if( waiting && gone ) go_back( SIGHUP );
   if( waiting && noted ) go_back( noted );
}




/*+
 * Name:
 *    END_COMMAND

 * Purpose:
 *    Let an interrupt have its effect after a command.

 * Language:
 *    ANSI C, called from Fortran

 * Description:
 *    It does not return if an interrupt has come during the last command. The
 *    first call tells that Specx has started and has read its dump file.

*-
*/
F77_SUBROUTINE(end_command)( void )
{
   started = 1;
   if( noted ) go_back( noted );
}




/*+
 * Name:
 *    BEGIN_EXIT

 * Purpose:
 *    Tell that the command EXIT has begun.

 * Language:
 *    ANSI C, called from Fortran

 * Description:
 *    The first interrupt or request to terminate has no effect from now on,
 *    see hand1 and hand2.

*-
*/
F77_SUBROUTINE(begin_exit)( void )
{
   leaving = 1;
}




/*+
 * Name:
 *    HUNG_UP

 * Purpose:
 *    Return 1 if the terminal is gone, and 0 otherwise.

 * Language:
 *    ANSI C, called from Fortran

*-
*/
F77_INTEGER_FUNCTION(hung_up)( void )
{
   return gone;
}
