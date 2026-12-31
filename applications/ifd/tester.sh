
#+
#  Name:
#     tester.sh

#  Purpose:
#     Automake test script for IFD package.

#  Description:
#     This is a short script which does regression tests on some of
#     the IFD scripts, comparing output against runs done previously.
#     It is not exhaustive.  It was copied from the old-style Starlink
#     IFD makefile.

#  Exit Value:
#     Zero for success, non-zero for failure.

#  Notes:
#     The tests will only run correctly if they are run *after*
#     installation, since the scripts source files in $(bindir) to work.
#     This is not the way that make check normally works.

#  Authors:
#     MBT: Mark Taylor (Starlink)

#  History:
#     12-MAY-2003 (MBT):
#        Initial version (taken from original IFD makefile).
#-

#  Run the IFD scripts in a work directory, on a copy of the input
#  interface file, since they write files named after their input.
srcdir=`cd ${srcdir-.} && pwd` || exit 1
work=tester.dir
rm -rf $work
mkdir $work || exit 1
cp $srcdir/test.ifl $work/ || exit 1
cd $work || exit 1

#  Remove the creation date, which is the line after "Created
#  automatically from", so that only the generated content is compared.
undate() {
   sed '/Created automatically from/{n;d;}' "$1"
}

status=0
compare() {
   undate "$1" > out.tmp
   undate "$srcdir/$2" > control.tmp
   if ! diff control.tmp out.tmp; then
      echo "$1 differs from control file $2"
      status=1
   fi
}

../ifl2ifd test && compare test.ifd testc.ifd || status=1
../ifd2star test && compare test.ifl testc.ifl || status=1
../ifd2iraf test && compare test.cl testc.cl || status=1

cd ..
if test $status -eq 0; then
   rm -rf $work
else
   echo "Note check target only works *after* installation"
fi
exit $status
