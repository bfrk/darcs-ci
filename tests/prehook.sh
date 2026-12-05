#!/usr/bin/env bash

. ./lib

rm -rf temp1
mkdir temp1
cd temp1
darcs init
touch foo
darcs add foo

# Check that prehook runs
darcs whatsnew -s --prehook 'touch prehook-ran'
test -f prehook-ran
rm prehook-ran

# Check that --prehook works with defaults...
echo ALL --prehook touch prehook-ran > _darcs/prefs/defaults
darcs whatsnew -s
test -f prehook-ran
rm prehook-ran


echo Successful.

cd ..
rm -rf temp1

# Check that DARCS_HOOK and DARCS_CMD are correctly set
rm -rf R
darcs init      --repo R
cd R

echo 'ALL  prehook  echo "HOOK: $DARCS_HOOK"' > _darcs/prefs/defaults
touch f
darcs record -lam 'Add f' | grep '^HOOK: prehook$'

echo 'ALL  prehook  echo "CMD: $DARCS_CMD"' > _darcs/prefs/defaults
touch g
darcs record -lam 'Add g' | grep '^CMD: record$'
# two-word command
darcs show repo | grep '^CMD: show repo$'

cd ..
