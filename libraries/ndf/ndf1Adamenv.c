#include "ndf1.h"

/*
*+
*  Name:
*     ndf1Adamenv

*  Purpose:
*     Select the ADAM versions of the environment-dependent functions.

*  Description:
*     This function runs when the ADAM NDF library is loaded, before the
*     program's main function. It makes NDF obtain the application name
*     from the current ADAM action and write the current parameter
*     values as default history text, so that every program linked
*     against the ADAM NDF library gets ADAM behaviour without making
*     any call itself.

*  Notes:
*     -  The constructor attribute is supported by GCC and by the
*     compilers that accept its extensions (clang, Intel).

*  Licence:
*     This program is free software; you can redistribute it and/or modify
*     it under the terms of the GNU General Public License as published by
*     the Free Software Foundation; either version 2 of the License, or (at
*     your option) any later version.
*
*     This program is distributed in the hope that it will be useful,but
*     WITHOUT ANY WARRANTY; without even the implied warranty of
*     MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
*     General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*-
*/

#if !defined( __GNUC__ )
#error "The ADAM NDF library needs a compiler that supports __attribute__((constructor))"
#endif

static void ndf1Adamenv( void ) __attribute__(( constructor ));

static void ndf1Adamenv( void ){
   ndf1Setenv( ndf1GetapAdam, ndf1HwenvAdam );
}
