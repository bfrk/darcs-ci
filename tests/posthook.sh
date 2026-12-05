#!/usr/bin/env bash

. ./lib

rm -rf temp1
mkdir temp1
cd temp1
darcs init
touch foo
darcs add foo

# Check that posthook works...
darcs whatsnew -s --posthook 'touch posthook-ran'
test -f posthook-ran
rm posthook-ran

# Check that posthook works with defaults...
echo ALL --posthook touch posthook-ran > _darcs/prefs/defaults
darcs whatsnew -s
test -f posthook-ran
rm posthook-ran

cd ..
rm -rf temp1

# Check that DARCS_PATCHES_XML works
rm -rf R S                      # another script may have left a mess
darcs init      --repo R        # Create our test repos.
darcs init      --repo S        # Create our test repos.

cd R
cat > _darcs/prefs/defaults << END
apply posthook printenv DARCS_PATCHES_XML
END
cd ..

cd S
echo 'Example content.' > f
darcs record -lam 'Add f'
darcs push -a ../R | grep 'patch author'
cd ..

# Check that DARCS_HOOK and DARCS_CMD are correctly set
rm -rf R
darcs init      --repo R
cd R

echo 'ALL  posthook  echo "HOOK: $DARCS_HOOK"' > _darcs/prefs/defaults
touch f
darcs record -lam 'Add f' | grep '^HOOK: posthook$'

echo 'ALL  posthook  echo "CMD: $DARCS_CMD"' > _darcs/prefs/defaults
touch g
darcs record -lam 'Add g' | grep '^CMD: record$'
# two-word command
darcs show repo | grep '^CMD: show repo$'

cd ..
