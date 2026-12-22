/*
*+
*  Name:
*     mers1Adamenv

*  Purpose:
*     Select the ADAM versions of the environment-dependent routines.

*  Language:
*     Starlink ANSI C

*  Description:
*     This routine runs when the ADAM MERS library is loaded, before the
*     program's main function. It makes MERS format messages using the
*     ADAM parameter system and deliver message and error text through
*     the ADAM user interface, so that every program linked against the
*     ADAM MERS library gets ADAM behaviour without making any call
*     itself.

*  Notes:
*     -  The constructor attribute is supported by GCC and by the
*     compilers that accept its extensions (clang, Intel).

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

#if !defined( __GNUC__ )
#error "The ADAM MERS library needs a compiler that supports __attribute__((constructor))"
#endif

static void mers1Adamenv( void ) __attribute__(( constructor ));

static void mers1Adamenv( void ) {
  static const Mers1Env adam = {
    err1PrerrAdam, msg1FormAdam, msg1PrtlnAdam, msgSyncAdam
  };
  mers1Setenv( &adam );
}
