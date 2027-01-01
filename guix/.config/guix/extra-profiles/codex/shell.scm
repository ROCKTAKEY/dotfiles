(use-modules (roquix extra-profiles shell-configuration))

(let ((home (getenv "HOME")))
  (shell-configuration
   (preserve '("^GH_TOKEN$"))
   (mounts
    (if (string=? (getcwd) home)
        '()
        (list (share (string-append home "/.codex"))
              (share (string-append home "/.config/gh"))
              (share (string-append home "/.config/glab-cli")))))))
