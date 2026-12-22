#include <signal.h>
#include <setjmp.h>
#include "f77.h"
#include "sae_par.h"

/*  The "setjmp" target used by "hand". It is set in run_dipso.c. */
jmp_buf here;

/*+
*  Name:
*     hand

*  Purpose:
*     Called when a floating point exception or interupt occurs.

*  Language:
*     ANSI C

*  Description:
*     This function is called when a floating point exception or interupt
*     signal is detected. It just jumps back to the location defined by
*     the global variable "here", returning the signal value.

*  Authors:
*     DSB: David Berry (STARLINK)
*     {enter_new_authors_here}

*  History:
*     20-SEP-1994 (DSB):
*        Original version.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-
*/
/*  Entry point: */
void hand( int sig ){

/*  Jump back to the "setjmp" call which defined the global variable
 *  "here", returning the signal identifier. */
      longjmp( here, sig);

}

/*
 *   Name:
 *      handlev
 *
 *   Purpose:
 *      Set up handlers for the requested signals.
 *
 *   Description:
 *      If the LEVEL argument is zero or less, then the default signal
 *      handlers are re-established. Otherwise, the "hand" routine is
 *      established as the handler for FPE INT and SEGV signals.
 */

F77_SUBROUTINE(handlev)( INTEGER( level), INTEGER( status ) ){
      GENPTR_INTEGER( level )
      GENPTR_INTEGER( status )
      if( *status == SAI__OK ){

         if( *level <= 0 ) {
            signal( SIGFPE, SIG_DFL );
            signal( SIGINT, SIG_DFL );
            signal( SIGSEGV, SIG_DFL );

         } else {
            signal( SIGFPE, hand );
            signal( SIGINT, hand );
            signal( SIGSEGV, hand );
         }

      }
}
