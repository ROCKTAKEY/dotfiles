;; What follows is a "manifest" equivalent to the command line you gave.
;; You can store it in a file that you may then pass to any 'guix' command
;; that accepts a '--manifest' (or '-m') option.

(specifications->manifest
  (list "opencode"
        "nss-certs"
        "coreutils"
        "gcc-toolchain"
        "findutils"
        "grep"
        "sed"
        "bash"
        "git"
        "gnupg"
        "forgejo-cli"
        "git-credential-oauth"
        "python"
        "perl"
        "ripgrep"
        "curl"))
