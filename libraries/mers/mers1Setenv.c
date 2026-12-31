/*
*+
*  Name:
*     mers1Setenv

*  Purpose:
*     Select the MERS routines that depend on the software environment.

*  Language:
*     Starlink ANSI C

*  Invocation:
*     mers1Setenv( const Mers1Env * env );

*  Description:
*     MERS formats messages, delivers message and error text, and
*     synchronises with the user interface differently in each software
*     environment. This file holds the routines that the rest of MERS
*     calls for those operations (err1Prerr, msg1Form, msg1Prtln and
*     msgSync). Each calls the version for the current environment.
*     The standalone versions are used until mers1Setenv selects others;
*     a library that provides MERS for another software environment,
*     such as ADAM, calls it when the library is loaded.

*  Arguments:
*     env = const Mers1Env * (Given)
*        The routines to use. A NULL pointer, or a NULL member, selects
*        the standalone version.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful, but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*-
*/

#include <stddef.h>
#include "merswrap.h"
#include "mers1.h"

static Mers1Env Mers1_env = {
  err1PrerrStand, msg1FormStand, msg1PrtlnStand, msgSyncStand
};

void mers1Setenv( const Mers1Env * env ) {
  Mers1_env.err1Prerr = ( env && env->err1Prerr ) ? env->err1Prerr :
                                                   err1PrerrStand;
  Mers1_env.msg1Form = ( env && env->msg1Form ) ? env->msg1Form :
                                                 msg1FormStand;
  Mers1_env.msg1Prtln = ( env && env->msg1Prtln ) ? env->msg1Prtln :
                                                   msg1PrtlnStand;
  Mers1_env.msgSync = ( env && env->msgSync ) ? env->msgSync :
                                               msgSyncStand;
}

/* Deliver error message text. */
void err1Prerr( const char * text, int * status ) {
  Mers1_env.err1Prerr( text, status );
}

/* Expand a message, including its tokens, into a string. */
void msg1Form ( const char * param, const char * text, int clean,
                int useformat, size_t msglen, char * msgstr, int * status ) {
  Mers1_env.msg1Form( param, text, clean, useformat, msglen, msgstr,
                      status );
}

/* Deliver message text. */
void msg1Prtln( const char * text, int * status ) {
  Mers1_env.msg1Prtln( text, status );
}

/* Synchronise message output with the user interface. */
void msgSync( int * status ) {
  Mers1_env.msgSync( status );
}
