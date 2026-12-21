;; Pinned channels for the development environment and CI.
;;
;; This pins Guix and nonguix together so the dev shell and builds do not
;; depend on the channels currently installed in the user's profile.  Update
;; the commits with `guix describe -f channels' after a known-good `guix pull'.

(list (channel
       (name 'guix)
       (url "https://codeberg.org/guix/guix.git")
       (branch "master")
       (commit "9674c38836dc5a6aea834e2024a03390494b7661")
       (introduction
        (make-channel-introduction
         "9edb3f66fd807b096b48283debdcddccfea34bad"
         (openpgp-fingerprint
          "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA"))))
      (channel
       (name 'nonguix)
       (url "https://gitlab.com/nonguix/nonguix")
       (branch "master")
       (commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4")
       (introduction
        (make-channel-introduction
         "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
         (openpgp-fingerprint
          "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5")))))
