(cons* (channel
        (name 'nonguix)
        (url "https://gitlab.com/nonguix/nonguix")
        ;; Enable signature verification:
        (introduction
         (make-channel-introduction
          "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
          (openpgp-fingerprint
           "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
       (channel
        (name 'guix-jp)
        (url "https://gitlab.com/guix-jp/channel")
        (branch "main"))
       ;; (channel
       ;;  (name 'guix-hpc)
       ;;  (url "https://gitlab.inria.fr/guix-hpc/guix-hpc.git"))
       ;; (channel
       ;;  (name 'guix-hpc-non-free)
       ;;  (url "https://gitlab.inria.fr/guix-hpc/guix-hpc-non-free.git"))
       (channel
        (name 'ccwl)
        (url "https://github.com/arunisaac/ccwl")
        (branch "main")
        (introduction
         (make-channel-introduction
          "01ec2e0c15a9f7db2b6374e1469a90df30109300"
          (openpgp-fingerprint
           "7F73 0343 F2F0 9F3C 77BF  79D3 2E25 EE8B 6180 2BB3"))))
       ;; (channel
       ;;  (name 'rustup)
       ;;  (url "https://codeberg.org/declantsien/guix-rustup")
       ;;  (introduction
       ;;   (make-channel-introduction
       ;;    "325d3e2859d482c16da21eb07f2c6ff9c6c72a80"
       ;;    (openpgp-fingerprint
       ;;     "F695 F39E C625 E081 33B5  759F 0FC6 8703 75EF E2F5"))))
       (channel
        (name 'roquix)
        (url "https://github.com/ROCKTAKEY/roquix")
        (introduction
         (make-channel-introduction
          "7b57670de5a7a87865f04e0a6e64f914555af1ef"
          (openpgp-fingerprint
           "03FB E296 FA1A 3BD4 96D2  54A3 9EE1 4034 3FB4 91CD"))))
       (channel
        (name 'rosenthal)
        (url "https://codeberg.org/hako/rosenthal.git")
        (branch "trunk")
        (introduction
         (make-channel-introduction
          "7677db76330121a901604dfbad19077893865f35"
          (openpgp-fingerprint
           "13E7 6CD6 E649 C28C 3385  4DF5 5E5A A665 6149 17F7"))))
       %default-channels)
