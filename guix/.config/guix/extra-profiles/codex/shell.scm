(use-modules (roquix extra-profiles shell-configuration))

(let* ((home (getenv "HOME"))
       (project-directory (getcwd))
       (worktree-mounts
        (load (string-append (dirname (current-filename))
                             "/../git-worktree.scm")))
       (state-directory (string-append project-directory "/.guix-shell"))
       (runtime-directory
        (string-append "/run/user/" (number->string (getuid))))
       (agent-socket (string-append runtime-directory "/gnupg/S.gpg-agent")))
  (define (share-state-directory name target)
    (share (string-append state-directory "/" name)
           #:target target
           #:on-missing 'create-directory))

  (define (home-mounts)
    ;; At HOME, share the host home so it also remains the working directory.
    (if (string=? project-directory home)
        (list (share home)
              (share-state-directory "home/.gnupg" (string-append home "/.gnupg")))
        (append
         (list
          (share-state-directory "home" home)
          ;; Sharing HOME hides Guix's automatic project mount beneath it.
          ;; https://codeberg.org/guix/guix/src/branch/master/guix/scripts/environment.scm
          (share project-directory))
         (map (lambda (directory)
                (share (string-append home "/" directory)))
              '(".codex" ".agents" "dotfiles" ".config/gh" ".config/glab-cli"
                ".config/git/ignore" ".config/git/config")))))

  ;; Start the host agent before Guix resolves the socket mount.
  (unless (zero? (system* "gpgconf" "--launch" "gpg-agent"))
    (error "Could not start the host GPG agent"))

  (shell-configuration
   (container? #t)
   (network? #t)
   (nesting? #t)
   (writable-root? #f)
   (emulate-fhs? #t)
   (preserve '("^COLORTERM$" "^GH_TOKEN$"))
   (mounts
    (append
     (home-mounts)
     worktree-mounts
     (load (string-append (dirname (current-filename)) "/../forgejo.scm"))
     (list (share-state-directory "tmp" "/tmp")
           (share-state-directory "runtime" runtime-directory)
           (expose (string-append home "/.ssh/known_hosts"))
           (expose (string-append home "/.ssh/ai"))
           (expose (string-append home "/.ssh/ai.pub"))
           ;; Only forward the restricted socket, never the host key files.
           (expose (string-append agent-socket ".extra") #:target agent-socket)
           (expose (string-append home "/.gnupg/pubring.kbx"))
           (share (string-append home "/.config/git/config.codex.local")
                  #:target (string-append home "/.config/git/config.local")))))))
