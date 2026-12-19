# Read the named account before Guix isolates the desktop keyring.
unset GH_TOKEN GITHUB_TOKEN
if GH_TOKEN=$(gh auth token -h github.com -u ROCKTAKEY 2>/dev/null); then
    export GH_TOKEN
else
    unset GH_TOKEN
fi
