;; This is an operating system configuration generated
;; by the graphical installer.
;;
;; Once installation is complete, you can learn and modify
;; this file to tweak the system configuration, and pass it
;; to the 'guix system reconfigure' command to effect your
;; changes.


;; Indicate which modules to import to access the variables
;; used in this configuration.
(use-modules (gnu)
             (gnu packages linux)
             (roquix services tailscale))
(use-service-modules cups cuirass desktop networking ssh web xorg admin virtualization databases shepherd)


(define %cuirass-specs
  #~(list
     (specification
      (name "roquix")
      (build '(channels roquix))
      (channels
       (cons* (channel
               (name 'roquix)
               (url "https://github.com/ROCKTAKEY/roquix")
               (introduction
                (make-channel-introduction
                 "7b57670de5a7a87865f04e0a6e64f914555af1ef"
                 (openpgp-fingerprint
                  "03FB E296 FA1A 3BD4 96D2  54A3 9EE1 4034 3FB4 91CD"))))
              %default-channels)))
     (specification
      (name "guix-jp")
      (build '(channels guix-jp))
      (channels
       (cons* (channel
               (name 'guix-jp)
               (url "https://gitlab.com/guix-jp/channel")
               (branch "main"))
              %default-channels)))
     ;; (specification
     ;;  (name "my-channel")
     ;;  (build '(channels my-channel))
     ;;  (channels
     ;;   (cons (channel
     ;;          (name 'my-channel)
     ;;          (url "https://my-channel.git"))
     ;;         %default-channels)))
     ))

(define %guix-publish-host "localhost")
(define %guix-publish-port 3000)
(define %nginx-publish-listen "127.0.0.1:80")
(define %nginx-publish-read-timeout "10m")

(define %cuirass-swap-uuid "d88c4464-dcae-45b8-bf2a-a4782656c64c")
(define %cuirass-root-uuid "d273e713-bbc0-46c9-892a-1879716663ba")
(define %cuirass-store-uuid "89a5a0d8-f551-4c8d-b0fe-62fe9b7f966f")

(define %cuirass-store-free-space "80G")
(define %cuirass-build-max-silent-time (* 3 60 60))

(define %guix-publish-upstream
  (string-append "http://"
                 %guix-publish-host
                 ":"
                 (number->string %guix-publish-port)))

(define garbage-collection-timer
  ;; Run 'guix gc' everyday at 5AM.
  (shepherd-timer '(garbage-collection)
                  #~(calendar-event #:hours '(5) #:minutes '(0))
                  #~("/run/current-system/profile/bin/guix"
                     "gc" "-F" #$%cuirass-store-free-space)
                  #:requirement '(guix-daemon)))

(define cuirass-ssh-firewall
  (shepherd-service
   (provision '(cuirass-ssh-firewall))
   (requirement '(networking))
   (documentation "Restrict SSH access to Tailscale.")
   (one-shot? #t)
   (start #~(lambda _
              (invoke #$(file-append nftables "/sbin/nft")
                      "--file"
                      #$(local-file "cuirass-ssh-start.nft"))))
   ;; Tailscale owns separate tables.  Creating the table before deleting it
   ;; makes cleanup atomic and harmless when the rules are already absent.
   (stop #~(lambda _
             (invoke #$(file-append nftables "/sbin/nft")
                     "--file"
                     #$(local-file "cuirass-ssh-stop.nft"))
             #f))))

(define (require-cuirass-ssh-firewall service)
  (shepherd-service
   (inherit service)
   (requirement
    (cons 'cuirass-ssh-firewall
          (shepherd-service-requirement service)))))

(define cuirass-openssh-service-type
  (service-type
   (inherit openssh-service-type)
   (extensions
    (map (lambda (extension)
           (if (eq? (service-extension-target extension)
                    shepherd-root-service-type)
               (service-extension
                shepherd-root-service-type
                (lambda (config)
                  (map require-cuirass-ssh-firewall
                       ((service-extension-compute extension) config))))
               extension))
         (service-type-extensions openssh-service-type)))))

(operating-system
  (locale "ja_JP.utf8")
  (timezone "Asia/Tokyo")
  (keyboard-layout (keyboard-layout "jp,us"
                                    #:options '("grp:alt_shift_toggle")))
  (host-name "cuirass")

  ;; The list of user accounts ('root' is implicit).
  (users (cons* (user-account
                  (name "rocktakey")
                  (comment "ROCKTAKEY")
                  (group "users")
                  (home-directory "/home/rocktakey")
                  (supplementary-groups '("wheel" "netdev" "audio" "video")))
                %base-user-accounts))

  ;; Below is the list of system services.  To search for available
  ;; services, run 'guix system search KEYWORD' in a terminal.
  (services
   (append (list (service dhcpcd-service-type)
                 (service ntp-service-type)
                 (service gpm-service-type)
                 (service cups-service-type)

                 (service tailscale-service-type)

                 (simple-service 'cuirass-ssh-firewall
                                 shepherd-root-service-type
                                 (list cuirass-ssh-firewall))
                 (service cuirass-openssh-service-type
                          (openssh-configuration
                           (public-key-authentication? #t)
                           (password-authentication? #f)
                           (challenge-response-authentication? #f)
                           (permit-root-login 'prohibit-password)
                           ;; Shepherd owns the listener in inetd mode, so sshd
                           ;; checks the accepted socket's peer and destination
                           ;; even if the host firewall rules have been removed.
                           ;; https://man.openbsd.org/sshd_config#RefuseConnection
                           (extra-content
                            "Match Address *,!100.64.0.0/10
    RefuseConnection yes
Match LocalAddress *,!100.64.0.0/10
    RefuseConnection yes
Match all
")))

                 (service unattended-upgrade-service-type)
                 (service qemu-guest-agent-service-type)
                 (service postgresql-service-type
                          (postgresql-configuration
                           (postgresql (@ (gnu packages databases) postgresql-15))))
                 (service cuirass-service-type
                          (cuirass-configuration
                           (specifications %cuirass-specs)
                           (host "127.0.0.1")))

                 (service guix-publish-service-type
                          (guix-publish-configuration
                            (host %guix-publish-host)
                            (port %guix-publish-port)
                            (cache "/var/cache/guix/publish")))

                 (service nginx-service-type
                          (nginx-configuration
                           (server-blocks
                            (list
                             (nginx-server-configuration
                              (listen (list %nginx-publish-listen))
                              (root "")
                              (index '())
                              (locations
                               (list
                                (nginx-location-configuration
                                 (uri "/")
                                 (body
                                  (list
                                   (string-append
                                    "proxy_pass "
                                    %guix-publish-upstream
                                    ";")
                                   ;; Live NAR responses have no length or chunk
                                   ;; framing, so EOF must delimit the response.
                                   ;; https://www.rfc-editor.org/rfc/rfc9112.html#section-6.3
                                   "proxy_set_header Connection close;"
                                   (string-append
                                    "proxy_read_timeout "
                                    %nginx-publish-read-timeout
                                    ";")))))))))))

                 (simple-service 'garbage-collection
                                 shepherd-root-service-type
                                 (list garbage-collection-timer)))

           ;; This is the default list of services we
           ;; are appending to.
           (modify-services %base-services
             (guix-service-type
                             config => (guix-configuration
                                        (inherit config)
                                        (max-silent-time %cuirass-build-max-silent-time)
                                        (timeout (* 7 24 60 60))
                                        (substitute-urls
                                         (cons* "https://substitutes.nonguix.org"
                                                "https://guix.bordeaux.inria.fr"
                                                %default-substitute-urls))
                                        (authorized-keys
                                         (cons*
                                          (plain-file "nonguix.pub"
                                                      "\
(public-key
 (ecc
  (curve Ed25519)
  (q #C1FD53E5D4CE971933EC50C9F307AE2171A2D3B52C804642A7A35F84F3A4EA98#)))\
"
                                                      )
                                          (plain-file "inria.pub"
                                                      "\
(public-key
 (ecc
  (curve Ed25519)
  (q #89FBA276A976A8DE2A69774771A92C8C879E0F24614AAAAE23119608707B3F06#)))\
"
                                                      )
                                          %default-authorized-guix-keys)))))))
  (bootloader (bootloader-configuration
                (bootloader grub-bootloader)
                (targets (list "/dev/sda"))
                (keyboard-layout keyboard-layout)))
  (initrd-modules (append '("virtio_scsi") %base-initrd-modules))
  (swap-devices (list (swap-space
                        (target (uuid
                                 %cuirass-swap-uuid)))))

  ;; The list of file systems that get "mounted".  The unique
  ;; file system identifiers there ("UUIDs") can be obtained
  ;; by running 'blkid' in a terminal.
  (file-systems (cons* (file-system
                         (mount-point "/")
                         (device (uuid
                                  %cuirass-root-uuid
                                  'ext4))
                         (type "ext4"))
                       (file-system
                         (mount-point "/gnu/store")
                         (device (uuid
                                  %cuirass-store-uuid
                                  'ext4))
                         (needed-for-boot? #t)
                         (type "ext4"))
                       (file-system
                        (mount-point "/var/cache/guix/publish")
                        (device (uuid "3b680f53-051d-472c-9a24-166420d55d4b"
                                      'ext4))
                        (needed-for-boot? #t)
                        (type "ext4"))
                       %base-file-systems)))
