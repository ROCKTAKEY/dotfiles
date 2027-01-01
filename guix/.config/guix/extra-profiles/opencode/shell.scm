(use-modules (roquix extra-profiles shell-configuration))

(let* ((private-data (string-append (getenv "HOME") "/.local/share"))
       (host-data (or (getenv "XDG_DATA_HOME") private-data)))
  (shell-configuration
   (preserve '("^OPENCODE_PASSWORD$"))
   ;; OpenCode imports auth.json into SQLite, which needs writable journal files.
   (mounts
    (list (share (string-append host-data "/opencode")
                 #:target (string-append private-data "/opencode")
                 #:on-missing 'create-directory)))))
