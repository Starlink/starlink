#include "ndf1.h"

/* The functions that supply the application name and the default
   history text. They start as the standalone versions and are replaced
   by the functions for another software environment when its library
   calls ndf1Setenv. */
static Ndf1GetapFun Ndf1_getap = ndf1GetapStand;
static Ndf1HwenvFun Ndf1_hwenv = ndf1HwenvStand;

void ndf1Setenv( Ndf1GetapFun getap, Ndf1HwenvFun hwenv ){
/*
*+
*  Name:
*     ndf1Setenv

*  Purpose:
*     Select the functions that depend on the software environment.

*  Synopsis:
*     void ndf1Setenv( Ndf1GetapFun getap, Ndf1HwenvFun hwenv )

*  Description:
*     This function selects the functions that ndf1Getap and ndf1Hwenv
*     call to obtain the name of the current application and to write
*     default history text. Until it is called, the standalone versions
*     (ndf1GetapStand and ndf1HwenvStand) are used. A library that
*     provides NDF for another software environment, such as ADAM, calls
*     it when the library is loaded, before any NDF is accessed.

*  Parameters:
*     getap
*        The function that returns the application name, or NULL to
*        use the standalone version.
*     hwenv
*        The function that writes default history text, or NULL to use
*        the standalone version.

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

   Ndf1_getap = getap ? getap : ndf1GetapStand;
   Ndf1_hwenv = hwenv ? hwenv : ndf1HwenvStand;
}

void ndf1Getap( char *appn, size_t appn_length, int *status ){
/*
*+
*  Name:
*     ndf1Getap

*  Purpose:
*     Get the name of the currently-executing application.

*  Synopsis:
*     void ndf1Getap( char *appn, size_t appn_length, int *status )

*  Description:
*     This function returns the name of the currently-running
*     application, using the function for the current software
*     environment (see ndf1Setenv). The returned value will be truncated
*     without error if the variable supplied is too short.

*  Parameters:
*     appn
*        Pointer to an array in which to return a null terminated string
*        holding application name.
*     appn_length
*        The length of the supplied 'appn' array. This should include
*        room for the terminating null.
*     *status
*        The global status.

*-
*/

   Ndf1_getap( appn, appn_length, status );
}

void ndf1Hwenv( NdfDCB *dcb, const char *appn, int *status ){
/*
*+
*  Name:
*     ndf1Hwenv

*  Purpose:
*     Write default history text derived from the software environment.

*  Synopsis:
*     void ndf1Hwenv( NdfDCB *dcb, const char *appn, int *status )

*  Description:
*     This function writes default history text to the current history
*     record of an NDF, creating a new history record if necessary,
*     using the function for the current software environment (see
*     ndf1Setenv).

*  Parameters:
*     dcb
*        Pointer to the DCB for the NDF whose history record is to be
*        updated.
*     appn
*        Pointer to a null terminated string holding the name of the
*        current application. This will be used to initialise the new
*        history record if a current record does not initially exist,
*        otherwise it is ignored. If a blank value is given, then a
*        suitable default will be used instead.
*     *status
*        The global status.

*-
*/

   Ndf1_hwenv( dcb, appn, status );
}
