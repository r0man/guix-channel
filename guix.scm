;;; The development environment of this channel:
;;;
;;;   guix shell -D -f ./guix.scm -- make check
;;;
;;; Keep the leading `./': with a bare `guix.scm', `guix shell' reads the
;;; file as a manifest and the environment lacks guile.

(use-modules
 ((guix licenses) #:prefix license:)
 (gnu packages autotools)
 (gnu packages base)
 (gnu packages gettext)
 (gnu packages guile)
 (gnu packages linux)
 (gnu packages package-management)
 (gnu packages pkg-config)
 (gnu packages python)
 (gnu packages texinfo)
 (gnu packages version-control)
 (guix build-system copy)
 (guix build-system gnu)
 (guix gexp)
 (guix git-download)
 (guix packages)
 (guix utils)
 (srfi srfi-1))

;; The gc release that the Gas City records model, for the records test.
(add-to-load-path (string-append (dirname (current-filename)) "/modules"))
(use-modules ((r0man guix packages task-management) #:select (gascity)))

;; Package nonguix's channel modules as a regular Guix package so they
;; are available inside `guix shell --container --pure'.  Without this,
;; `(use-modules (nonguix build-system binary))' fails to resolve in
;; the dev shell — the nonguix channel is only on the load path when
;; consumed via `guix pull'.
(define-public guile-nonguix
  (let ((commit "c4541fdb0b472664dafe5d7b1ec2e51e4ef7b772")
        (revision "0"))
    (package
      (name "guile-nonguix")
      (version (git-version "0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://gitlab.com/nonguix/nonguix")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1v50pvwr65hn8h09sc0hg9lz2vwzywagmyvkjbxs6v68gwy1gi3f"))))
      (build-system copy-build-system)
      (arguments
       `(#:install-plan
         '(("nonguix"     "share/guile/site/3.0/nonguix")
           ("nongnu"      "share/guile/site/3.0/nongnu")
           ("nonguix.scm" "share/guile/site/3.0/nonguix.scm"))))
      ;; Put the modules on GUILE_LOAD_PATH in profiles that contain them.
      (native-search-paths (package-native-search-paths guile-3.0))
      (synopsis "nonguix channel modules as a Guix package")
      (description "Provides the @code{(nonguix …)} and @code{(nongnu …)}
Guile modules from the nonguix channel, packaged for use as a dev-shell
input where the channel mechanism isn't available — for example inside
@code{guix shell --container --pure}.")
      (home-page "https://gitlab.com/nonguix/nonguix")
      (license license:gpl3+))))

(define-public guile-r0man-channel
  (package
    (name "guile-r0man-channel")
    (version "0.1")
    (source
     (local-file
      (dirname (current-filename))
      #:recursive? #t
      #:select?
      (λ (file stat)
        (not (any (lambda (s) (string-contains file s))
                  (list ".git" ".dir-locals.el" "guix.scm"))))))
    (build-system gnu-build-system)
    (native-search-paths (package-native-search-paths guile-next))
    (native-inputs
     (list autoconf
           automake
           ;; coreutils, git and util-linux (unshare) are used by the tests.
           coreutils
           ;; The records test loads a maximal city into this gc.
           gascity
           git
           gnu-gettext
           guile-next
           guile-nonguix
           guix
           pkg-config
           ;; The tests parse every TOML document they render with tomllib.
           python
           texinfo
           util-linux))
    (inputs (list guile-next))
    (synopsis "r0man Guix channel")
    (description "Personal Guix channel by r0man.")
    (home-page "https://github.com/r0man/guix-channel")
    (license license:gpl3+)))

guile-r0man-channel
