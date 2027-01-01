(use-modules (roquix extra-profiles shell-configuration))

(let* ((home (getenv "HOME"))
       (project-directory (getcwd))
       (state-directory (string-append project-directory "/.guix-shell"))
       (runtime-directory
        (string-append "/run/user/" (number->string (getuid))))
       (agent-socket (string-append runtime-directory "/gnupg/S.gpg-agent")))
  (define (share-state-directory name target)
    (share (string-append state-directory "/" name)
           #:target target
           #:on-missing 'create-directory))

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
     ;; Starting at HOME grants write access to the entire host home.
     (if (string=? project-directory home)
         (list (share home))
         (append
          (list
           (share-state-directory "home" home)
           ;; The private HOME covers Guix's automatic project mount beneath it.
           ;; https://codeberg.org/guix/guix/src/branch/master/guix/scripts/environment.scm
           (share project-directory)
           (share (string-append home "/.codex"))
           (share (string-append home "/.agents"))
           (share (string-append home "/.config/gh"))
           (share (string-append home "/.config/glab-cli"))

           (expose (string-append home "/.config/git/ignore"))
           (expose (string-append home "/.config/git/config"))
           (expose (string-append home "/.config/git/config.codex.local")
                   #:target (string-append home "/.config/git/config.local"))
           (expose (string-append home "/.ssh/known_hosts"))
           (expose (string-append home "/.ssh/ai"))
           (expose (string-append home "/.ssh/ai.pub"))
           (expose (string-append home "/.gnupg/pubring.kbx")))
          (load (string-append (dirname (current-filename)) "/../git-worktree.scm"))
          (load (string-append (dirname (current-filename)) "/../forgejo.scm"))))

     (list (share-state-directory "tmp" "/tmp")
           (share-state-directory "runtime" runtime-directory)
           (expose (string-append agent-socket ".extra") #:target agent-socket))))))
