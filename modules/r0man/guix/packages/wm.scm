(define-module (r0man guix packages wm)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages window-management)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages zig-xyz)
  #:use-module (guix build-system gnu)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages))

(define-public gliver
  (let ((commit "aa652715a9f46a8a716c660f45523e419e5bb512")
        (revision "0"))
    (package
      (name "gliver")
      (version (git-version "0.0.6" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://codeberg.org/ebeem/gliver.git")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1lhkzfhf0z60pyd6pir0dxj9zpv7p4indz3zil93qlb9z8vp6wmn"))))
      (build-system gnu-build-system)
      (arguments
       (list
        #:make-flags #~(list (string-append "PREFIX=" #$output))
        #:phases
        #~(modify-phases %standard-phases
            (delete 'configure)
            (add-after 'install 'patch-session-launcher
              (lambda* (#:key inputs #:allow-other-keys)
                (substitute* (string-append #$output "/bin/gliver-run")
                  (("dbus-run-session --")
                   (string-append
                    (search-input-file inputs "/bin/dbus-run-session") " --"))
                  (("river -c gliver")
                   (string-append (search-input-file inputs "/bin/river")
                                  " -c " #$output "/bin/gliver")))
                (substitute* (string-append #$output "/share/wayland-sessions"
                                            "/gliver.desktop")
                  (("Exec=gliver-run")
                   (string-append "Exec=" #$output "/bin/gliver-run")))))
            (add-after 'install 'wrap-programs
              (lambda _
                (let ((load-path
                       (list (string-append #$output "/share/guile/site/3.0")
                             (string-append #$(this-package-input "guile-cairo")
                                            "/share/guile/site/3.0")))
                      (compiled-path
                       (list (string-append #$output "/lib/guile/3.0/site-ccache")
                             (string-append #$(this-package-input "guile-cairo")
                                            "/lib/guile/3.0/site-ccache"))))
                  (for-each
                   (lambda (program)
                     (wrap-program (string-append #$output "/bin/" program)
                       `("GUILE_LOAD_PATH" prefix ,load-path)
                       `("GUILE_LOAD_COMPILED_PATH" prefix ,compiled-path)))
                   '("gliver" "gliver-repl"))))))))
      (native-inputs (list pkg-config))
      (inputs (list bash-minimal
                    dbus
                    guile-3.0-latest
                    guile-cairo
                    librsvg
                    libxkbcommon
                    pango
                    river
                    wayland
                    wayland-protocols))
      (home-page "https://codeberg.org/ebeem/gliver")
      (synopsis "Guile Scheme Wayland window manager based on River")
      (description
       "Gliver is a keyboard-driven, manually tiling window manager for River
written in Guile Scheme.  It attempts to be highly customizable while relying
entirely on the keyboard for input.")
      (license license:gpl3+))))

(define-public stumpwm-next
  (let ((commit "20d839f2ddfdfd25a8460152bc5dc45a9354e773")
        (revision "0"))
    (package
      (inherit stumpwm)
      (name "stumpwm-next")
      (version (git-version "23.11" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/stumpwm/stumpwm")
               (commit commit)))
         (file-name (git-file-name "stumpwm" version))
         (sha256
          (base32 "0b8h33raf0ffl2zv678sxqpvq5xhy6sa88sdm7krnwcd15q8gb85"))))
      (arguments
       (list
        #:asd-systems `'("stumpwm")
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'create-asdf-configuration 'build-program
              (lambda* (#:key outputs #:allow-other-keys)
                (build-program
                 (string-append #$output "/bin/stumpwm")
                 outputs
                 #:entry-program '((stumpwm:stumpwm) 0))))
            (add-after 'build-program 'create-desktop-file
              (lambda* (#:key outputs #:allow-other-keys)
                (let* ((out #$output)
                       (xsessions (string-append out "/share/xsessions")))
                  (mkdir-p xsessions)
                  (call-with-output-file
                      (string-append xsessions "/stumpwm.desktop")
                    (lambda (file)
                      (format file
                              "[Desktop Entry]~@
                        Name=stumpwm~@
                        Comment=The Stump Window Manager~@
                        Exec=~a/bin/stumpwm~@
                        TryExec=~@*~a/bin/stumpwm~@
                        Icon=~@
                        Type=Application~%"
                              out))))))
            (add-after 'create-desktop-file 'install-manual
              (lambda* (#:key (make-flags '()) outputs #:allow-other-keys)
                (let* ((out  #$output)
                       (info (string-append out "/share/info")))
                  (invoke "./autogen.sh")
                  (invoke "sh" "./configure" "SHELL=sh")
                  (apply invoke "make" "stumpwm.info" make-flags)
                  (install-file "stumpwm.info" info))))))))))
