(use-modules (gnu services) (gnu services base) (gnu system)
             (gnu system file-systems) (srfi srfi-1))

(define os (primitive-load "guix-system/config/nagi.scm"))
(define mounts
  (service-value (fold-services (operating-system-services os)
                                #:target-type file-system-service-type)))

(unless (and (any (lambda (fs)
                    (and (equal? (file-system-type fs) "cgroup2")
                         (equal? (file-system-mount-point fs) "/sys/fs/cgroup")))
                  mounts)
             (not (any (lambda (fs) (equal? (file-system-type fs) "cgroup")) mounts)))
  (error "nagi requires a unified cgroup hierarchy for Slurm"))
