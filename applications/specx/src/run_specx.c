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

#include <stdlib.h>
#include <stdio.h>
#include <signal.h>
#include <setjmp.h>
#include "f77.h"

#if HAVE_FLOATINGPOINT_H
# include <floatingpoint.h>
#endif

void hand1( int );
void hand2( int );
struct sigaction act, oact;

/* What the signal handlers and the Fortran routines tell each other. */
static volatile sig_atomic_t gone = 0;     /* The terminal is gone */
static volatile sig_atomic_t cursor = 0;   /* Specx waits for the cursor */
static volatile sig_atomic_t holding = 0;  /* Number of HOLD_SIGNALS calls */
static volatile sig_atomic_t held = 0;     /* Signal that came since then */

extern F77_SUBROUTINE(scl_main)( INTEGER(n) );
extern F77_SUBROUTINE(ndf_end)( INTEGER(status) );
extern F77_SUBROUTINE(hds_stop)( INTEGER(status) );

F77_SUBROUTINE(hold_signals)( void );
F77_SUBROUTINE(release_signals)( void );
F77_SUBROUTINE(at_cursor)( INTEGER(waiting) );
F77_INTEGER_FUNCTION(hung_up)( void );

/*  Global Variables: */
jmp_buf here;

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

/*  Use the setjmp function to define here to be the place to which the
 *  signal handling function will jump when a signal is detected. Zero is
 *  returned on the first invocation of setjmp. If a signal is detected,
 *  a jump is made into setjmp which then returns a positive signal
 *  identifier. */
      n = setjmp( here );


/*  Set up handlers for the signals we want to catch. If any of these
 *  signals occur, the function "hand" will be called.
 *  One requirement in Specx is to catch user interrupts via Ctrl-C.
 *  These should in effect be ignored. The other requirement is that
 *  signals that abort Specx should cause NDF and HDS to be closed down
 *  properly so that open HDS files are not corrupted.
 *  A hangup does not interrupt a command, as it can come at any time, also
 *  while a file is written, and more than once. scl_main ends Specx after the
 *  command. If the hangup signal is ignored, e.g. by nohup, it stays so.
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
      act.sa_flags = 0;
      sigemptyset (&act.sa_mask);
      sigemptyset (&oact.sa_mask);
      sigaction( SIGHUP,   NULL, &oact );
      if( oact.sa_handler != SIG_IGN ) sigaction( SIGHUP,   &act, &oact );
      sigaction( SIGINT,   &act, &oact );
      sigaction( SIGQUIT,  &act, &oact );
      sigaction( SIGFPE,   &act, &oact );

#ifdef SIGSYS
      sigaction( SIGSYS,   &act, &oact );
#endif
      act.sa_handler = hand2;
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
      sigaction( SIGALRM,  &act, &oact );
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
 *    hand1

 * Purpose:
 *    Called when an ignorable exception or interrupt occured.

 * Language:
 *    ANSI C

 * Description:
 *    This function is called when an exception or interrupt
 *    signal is detected. It just jumps back to the location defined by
 *    the global variable "here", returning the signal value.
 *
 *    A jump out of a Fortran I/O statement leaves the unit locked, and out
 *    of WDUMP leaves half of a dump file. So there is no jump
 *    - for a hangup, unless Specx waits for the cursor, which would go on
 *      without the terminal. HUNG_UP tells that it came.
 *    - for an interrupt after a hangup, as Specx ends then.
 *    - for an interrupt after HOLD_SIGNALS. RELEASE_SIGNALS makes up for it.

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
   sigset_t set;

   if( sig == SIGHUP )
     {
        gone = 1;
        if( !cursor ) return;
     }
   else if( ( sig == SIGINT || sig == SIGQUIT ) && ( gone || holding ) )
     {
        if( !held ) held = sig;
        return;
     }

/*
** Give info on exception. This information was obtained
** from the signal man pages and <sys/signal.h>
*/
  if( sig ==  1 )
    printf( "\n\n Signal 1 (sighup): hangup\n\n" );
  else if( sig ==  2 )
    printf( "\n\n Signal 2 (sigint): interrupt (rubout)\n\n" );
  else if( sig ==  3 )
    printf( "\n\n Signal 3 (sigquit): quit (ascii fs)\n\n" );
  else if( sig ==  4 )
    printf( "\n\n Signal 4 (sigill): illegal instruction\n\n" );
  else if( sig ==  8 )
    printf( "\n\n Signal 8 (sigfpe): floating point exception\n\n" );
  else if( sig ==  9 )
    printf( "\n\n Signal 9 (sigkill): kill (cannot be caught or ignored)\n\n");
  else if( sig == 10 )
    printf( "\n\n Signal 10 (sigbus): bus error\n\n" );
  else if( sig == 11 )
    printf( "\n\n Signal 11 (sigsegv): segmentation violation\n\n" );
  else if( sig == 12 )
    printf( "\n\n Signal 12 (sigsys): bad argument to system call\n\n" );
  else if( sig == 15 )
    printf( "\n\n Signal 15 (sigterm): termination signal from kill\n\n" );
  else if( sig == 26 )
    printf( "\n\n Signal 26 (sigttin): background tty read attempted\n\n" );
  else if( sig == 27 )
    printf( "\n\n Signal 27 (sigttou): background tty write attempted\n\n" );
  else if( sig == 30 )
    printf( "\n\n Signal 30 (sigxcpu): exceeded cpu limit\n\n" );
  else if( sig == 31 )
    printf( "\n\n Signal 31 (sigxfsz): exceeded file size limit\n\n" );
  else
    printf( "\n\n Exception %d detected by signal handler\n\n", sig );

/*
** Unblock SIGBLOCK e.g. set by readline.
*/
   sigemptyset (&set);
   sigprocmask (SIG_SETMASK, &set, (sigset_t *)NULL);
   cursor = 0;
   holding = 0;
   held = 0;
   longjmp( here, sig);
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
 *    A request to terminate after HOLD_SIGNALS waits for RELEASE_SIGNALS.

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

   if( sig == SIGTERM && holding )
     {
        held = sig;
        return;
     }

   if( sig ==  1 )
     printf( "\n\n Signal 1 (sighup): hangup\n\n" );
   else if( sig ==  2 )
     printf( "\n\n Signal 2 (sigint): interrupt (rubout)\n\n" );
   else if( sig ==  3 )
     printf( "\n\n Signal 3 (sigquit): quit (ascii fs)\n\n" );
   else if( sig ==  4 )
     printf( "\n\n Signal 4 (sigill): illegal instruction\n\n" );
   else if( sig ==  8 )
     printf( "\n\n Signal 8 (sigfpe): floating point exception\n\n" );
   else if( sig ==  9 )
     printf( "\n\n Signal 9 (sigkill): kill (cannot be caught or ignored)\n\n");
   else if( sig == 10 )
     printf( "\n\n Signal 10 (sigbus): bus error\n\n" );
   else if( sig == 11 )
     printf( "\n\n Signal 11 (sigsegv): segmentation violation\n\n" );
   else if( sig == 12 )
     printf( "\n\n Signal 12 (sigsys): bad argument to system call\n\n" );
   else if( sig == 15 )
     printf( "\n\n Signal 15 (sigterm): termination signal from kill\n\n" );
   else if( sig == 26 )
     printf( "\n\n Signal 26 (sigttin): background tty read attempted\n\n" );
   else if( sig == 27 )
     printf( "\n\n Signal 27 (sigttou): background tty write attempted\n\n" );
   else if( sig == 30 )
     printf( "\n\n Signal 30 (sigxcpu): exceeded cpu limit\n\n" );
   else if( sig == 31 )
     printf( "\n\n Signal 31 (sigxfsz): exceeded file size limit\n\n" );
   else
     printf( "\n\n Exception %d detected by signal handler\n\n", sig );

   F77_CALL(ndf_end)(&status);
   F77_CALL(hds_stop)(&status);

   exit(sig);
}




/*+
 * Name:
 *    HOLD_SIGNALS, RELEASE_SIGNALS

 * Purpose:
 *    Complete something in spite of an interrupt.

 * Language:
 *    ANSI C, called from Fortran

 * Description:
 *    An interrupt (Ctrl-C), quit or terminate signal that comes between the
 *    calls has its effect in the call of RELEASE_SIGNALS. The calls can be
 *    nested. There is no call of RELEASE_SIGNALS for the command EXIT, so
 *    these signals do not stop it.

*-
*/
F77_SUBROUTINE(hold_signals)( void )
{
   holding = holding + 1;
}

F77_SUBROUTINE(release_signals)( void )
{
   int sig;

   holding = holding - 1;
   if( !holding && held )
     {
        sig = held;
        held = 0;
        raise( sig );
     }
}




/*+
 * Name:
 *    AT_CURSOR

 * Purpose:
 *    Tell whether Specx waits for the cursor in a window.

 * Language:
 *    ANSI C, called from Fortran

 * Description:
 *    A hangup ends this wait. Call it with 1 before the wait, look at
 *    HUNG_UP then, and call it with 0 after the wait.

*-
*/
F77_SUBROUTINE(at_cursor)( INTEGER(waiting) )
{
   GENPTR_INTEGER(waiting)

   cursor = *waiting;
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
