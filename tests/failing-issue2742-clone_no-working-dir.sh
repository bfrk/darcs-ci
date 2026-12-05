#!/usr/bin/env bash
## Test for issue2742 - When invoked with --no-working-dir option,
## clone does not create all the pristin.hashed/ files

# every test script MUST source lib
. lib

# every test script should remove directories before creating them
rm -rf R S
darcs init R

cd R
# change the working tree
# The issue only appears wrt the content of files, so `touch f` would succeed
echo 'Example content.' > f
darcs record -lam 'Add file f'
cd ..

darcs clone --no-working-dir R S
R_COUNT=$(ls -1 R/_darcs/pristine.hashed | wc -l)
S_COUNT=$(ls -1 S/_darcs/pristine.hashed | wc -l)
# The number of files in _darcs/pristine.hashed should be the same
test $R_COUNT -eq $S_COUNT
