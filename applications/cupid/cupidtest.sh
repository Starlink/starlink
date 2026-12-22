#!/bin/sh

# Run the CUPIDHELP task from the build directory and check that it shows
# the help on its parameters.  A monolith runs the task named by its
# command name, so the task is run through a link to cupid_mon, as in an
# installed system.  CUPID_HELP names the help library built here.

echo "Running CUPID test: CUPIDHELP should show its parameter help"

rm -f cupidhelp
ln -s cupid_mon cupidhelp || exit 1
CUPID_HELP=`pwd`/cupid
export CUPID_HELP

out=`./cupidhelp cupidhelp par < /dev/null 2>&1`
status=$?
rm -f cupidhelp
echo "$out"

if test $status -ne 0; then
    echo "CUPIDHELP failed with exit status $status"
    exit 1
fi
case "$out" in
    *"For information on individual parameters"*)
        exit 0 ;;
esac
echo "CUPIDHELP did not show the parameter help"
exit 1
