(define-module (r0man guix packages rust-sources)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system cargo)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages))

;;;
;;; Cargo workspaces.  These packages are hidden, as they are not interesting
;;; to users.
;;;
;;; They have no Cargo inputs: with '--no-verify' and '--exclude-lockfile',
;;; 'cargo package' does not resolve dependencies.
;;;

(define-public rust-rune-0.0.1.21b8b99
  (hidden-package
   (package
     (name "rust-rune")
     (version "0.0.1")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
              (url "https://github.com/anomalyco/rune")
              (commit "21b8b993dd96148fcda3d74081eb30c9cf01a5e6")))
        (file-name (git-file-name "rust-rune" "0.0.1.21b8b99"))
        (sha256
         (base32 "0zfg0s6f721q71rh28b8pkrskg8vffs3dr4vr2312v2p3pyic069"))))
     (build-system cargo-build-system)
     (arguments
      (list
       #:skip-build? #t
       #:cargo-package-crates
       ''(;; Forks of crates from crates.io.
          "naga"
          "parley_engine"
          "rune-accesskit-atspi-common"
          "rune-accesskit-macos"
          "rune-accesskit-unix"
          "rune-accesskit-windows"
          "rune-tiny-skia-path"
          "sctk-adwaita"
          "wgpu-hal"
          "winit"
          ;; Rune itself.
          "procwatch"
          "rune-justify"
          "rune-motion"
          "rune-preview"
          "rune-staging"
          "rune-taffy"
          "rune-core"
          "rune-gpu"
          "rune-image"
          "rune-paint"
          "rune-spell"
          "rune-media"
          "rune-text"
          "rune-present"
          "rune-edit"
          "rune-render"
          "rune-transfer"
          "rune"
          "rune-headless"
          "rune-knobs"
          "rune-kit-core"
          "rune-kit"
          "rune-theme-opencode")
       #:cargo-package-flags
       ''("--no-metadata" "--no-verify" "--exclude-lockfile")
       #:phases
       #~(modify-phases %standard-phases
           (add-after 'unpack 'add-forks-to-workspace
             (lambda _
               (substitute* "Cargo.toml"
                 (("^members = \\[")
                  (string-append
                   "members = [\n"
                   (string-join
                    (map (lambda (directory)
                           (string-append "    \"" directory "\",\n"))
                         '("vendor/accesskit_atspi_common"
                           "vendor/accesskit_macos"
                           "vendor/accesskit_unix"
                           "vendor/accesskit_windows"
                           "vendor/naga"
                           "vendor/parley_engine"
                           "vendor/sctk-adwaita"
                           "vendor/tiny-skia-path"
                           "vendor/wgpu-hal"
                           "vendor/winit"))
                    ""))))
               ;; Cargo refuses to package files with these reserved names.
               (for-each delete-file
                         (find-files
                          "vendor"
                          "^(Cargo\\.toml\\.orig|\\.cargo_vcs_info\\.json)$"))))
           (add-after 'unpack 'add-versions-to-path-dependencies
             (lambda _
               ;; 'cargo package' requires them.  Other workspace members
               ;; inherit these dependencies from the top-level Cargo.toml.
               (substitute* '("Cargo.toml"
                              "crates/rune/Cargo.toml"
                              "crates/rune-text/Cargo.toml")
                 (("= \\{(.*)path = " _ before)
                  (string-append "= {" before "version = \"*\", path = ")))))
           (add-after 'unpack 'copy-shaders
             (lambda _
               ;; The build script of rune-paint reads the shaders of
               ;; rune-render, and expects a copy of them when packaged.
               (for-each
                (lambda (file)
                  (install-file (string-append "crates/rune-render/src/shaders/"
                                               file ".wgsl")
                                "crates/rune-paint/shaders"))
                '("backdrop_blur" "backdrop_composite" "clip" "layer_blur"
                  "outline" "shader")))))))
     (home-page "https://github.com/anomalyco/rune")
     (synopsis "GPU-rendered user interface framework for Rust")
     (description
      "This package provides Rune, a GPU-rendered user interface framework for
Rust, together with the forks of third-party crates it depends on.")
     (license (list license:expat     ;Rune and most of the forks
                    license:asl2.0    ;vendor/winit
                    license:bsd-3     ;vendor/tiny-skia-path
                    license:silofl1.1))))) ;Inter and IBM Plex Mono fonts

(define-public rust-transcribe-cpp-0.6.0.e5570b1
  (hidden-package
   (package
     (name "rust-transcribe-cpp")
     (version "0.6.0")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
              (url "https://github.com/anomalyco/transcribe.cpp")
              (commit "e5570b1e4584eacfb075d245366dc22a940e0f6e")))
        (file-name (git-file-name "rust-transcribe-cpp" "0.6.0.e5570b1"))
        (sha256
         (base32 "0ajlpngqipfgjqwawcqn16pidyhxk59y2n4k277v9pfqzhi6a985"))))
     (build-system cargo-build-system)
     (arguments
      (list
       #:skip-build? #t
       #:cargo-package-crates
       ''("transcribe-cpp-types" "transcribe-cpp-sys" "transcribe-cpp")
       #:cargo-package-flags
       ''("--no-metadata" "--no-verify" "--exclude-lockfile")))
     (home-page "https://github.com/anomalyco/transcribe.cpp")
     (synopsis "Rust bindings for the transcribe.cpp speech-to-text library")
     (description
      "This package provides Rust bindings for transcribe.cpp, a speech-to-text
library built on ggml, together with the library's sources.")
     ;; The sources bundle ggml, miniz and Silero VAD, all under the Expat
     ;; license.  The ggml package in Guix cannot replace the bundled copy: that
     ;; is a specific upstream revision with seven patches (see ggml/UPSTREAM),
     ;; one of which adds the GGML_VULKAN_SHADER_TYPES option Hex uses, and the
     ;; CMake build has no option for an external ggml.
     (license license:expat))))
