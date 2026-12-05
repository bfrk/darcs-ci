#!/usr/bin/env bash
## Test for issue2743 - repair recreates the pristine tree even when called
## with --dry-run (and also claims it did nothing: "The repository is
## consistent!")

# every test script MUST source lib
. lib

# every test script should remove directories before creating them
rm -rf R
darcs init R

filename='foobar-issue2743'
pristine_dir='_darcs/pristine.hashed/'

cd R
# change the working tree
echo "Example content." > "$filename"
darcs record -lam "Add file '$filename'"

hash=$(darcs show pristine | grep "$filename" | cut -d' ' -f1)
test -n "$hash"

pristine_file="${pristine_dir}/${hash}"
rm -f "$pristine_file"
darcs repair --dry-run

not ls "$pristine_file"
cd ..
