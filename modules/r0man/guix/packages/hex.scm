(define-module (r0man guix packages hex)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages image)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages video)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xorg)
  #:use-module (guix build-system cargo)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils))

(define %hex-commit "26e54a836bad1398b825bccd436b67eb573004b5")

(define-public hex
  (package
    (name "hex")
    (version "3.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/anomalyco/hex")
             (commit %hex-commit)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "034gbyjk5dxparja6ssm9x0a697qrsayl3976hjlabfmmbapvyzx"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:cargo-build-flags ''("--release" "--package" "hex@3.9.1")
      #:modules '((guix build cargo-build-system)
                  (guix build utils)
                  (srfi srfi-1))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'use-guix-vendored-dependencies
            (lambda _
              (substitute* "Cargo.toml"
                ;; Drop the entries of [patch.crates-io]: the forks they select
                ;; are the only versions of these crates among the inputs.
                (("^(naga|parley_engine|sctk-adwaita|wgpu-hal|winit) = .*")
                 "")
                (("^transcribe-cpp(-sys|-types)? = \\{ git = .*")
                 "")
                (("git = \"[^\"]*\", rev = \"[^\"]*\"")
                 "version = \"*\""))
              ;; This only sets options for Windows and CMAKE_ARGS, which is
              ;; set below.
              (delete-file ".cargo/config.toml")))
          (add-after 'unpack 'patch-shell
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* '("src/linux/paste.rs"
                             "src/personal_commands/process.rs"
                             "src/updater/legacy.rs") ;tests only
                (("/bin/sh")
                 (search-input-file inputs "/bin/sh")))))
          (add-before 'configure 'set-build-environment
            (lambda* (#:key inputs #:allow-other-keys)
              (setenv "OPENSSL_NO_VENDOR" "1")
              (setenv "BLA_VENDOR" "OpenBLAS")
              (setenv "CMAKE_ARGS"
                      (string-append
                       "-DGGML_VULKAN_SHADER_TYPES=f32,f16,q8_0,q5_0 "
                       "-DGGML_VULKAN_MUL_MAT_ID=OFF "
                       ;; Do not optimize for the CPU of the build machine.
                       "-DGGML_NATIVE=OFF"))
              (let ((paths (filter-map
                            (lambda (name)
                              (and=> (assoc-ref inputs name) identity))
                            '("cmake-minimal" "vulkan-headers" "vulkan-loader"
                              "spirv-headers" "shaderc" "openblas"
                              "alsa-lib" "openssl" "libxkbcommon" "wayland"
                              "fontconfig-minimal" "freetype" "libx11" "libxcb"
                              "libxcursor" "libxrandr" "libxi"))))
                (setenv "CMAKE_PREFIX_PATH"
                        (string-join paths ":")))))
          (replace 'check
            (lambda* (#:key tests? parallel-tests? #:allow-other-keys)
              (when tests?
                ;; Some tests expect a home directory that does not contain the
                ;; temporary directory.
                (let ((home (string-append (dirname (getcwd)) "/home")))
                  (mkdir-p home)
                  (setenv "HOME" home)
                  ;; Keep fontconfig's cache out of the home directories that
                  ;; tests create and compare.
                  (setenv "XDG_CACHE_HOME" (string-append home "/.cache")))
                ;; The tests measure text with system fonts; fontconfig is
                ;; loaded at run time.
                (setenv "LD_LIBRARY_PATH"
                        #$(file-append (this-package-input "fontconfig-minimal")
                                       "/lib"))
                ;; Render on the CPU with Mesa's lavapipe.
                (setenv "VK_DRIVER_FILES"
                        (car (find-files #$(this-package-native-input "mesa")
                                         "^lvp_icd\\..*\\.json$")))
                ;; Like upstream's CI: the tests expect a process each.
                (invoke "cargo" "nextest" "run" "--offline"
                        "--cargo-profile" "release" "--profile" "ci"
                        "--package" "hex@3.9.1" "--bin" "hex"
                        "--no-fail-fast"
                        "--test-threads"
                        (if parallel-tests?
                            (number->string (parallel-job-count))
                            "1")))))
          (add-after 'install 'install-data
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin/hex"))
                     (share (string-append out "/share"))
                     (apps (string-append share "/applications"))
                     (licenses (string-append share "/licenses/hex"))
                     (icons (string-append share "/icons")))
                (mkdir-p apps)
                (copy-file "packaging/anomaly.hex.desktop"
                           (string-append apps "/anomaly.hex.desktop"))
                (substitute* (string-append apps "/anomaly.hex.desktop")
                  (("@HEX_BIN@") bin))
                (mkdir-p icons)
                (copy-recursively "packaging/linux/icons/hicolor"
                                  (string-append icons "/hicolor"))
                (mkdir-p licenses)
                (install-file "THIRD_PARTY_NOTICES.md" licenses)
                (install-file "LICENSE" licenses)
                (let* ((alsa-dir (string-append share "/hex/alsa-plugins"))
                       (alsa-inputs '("pipewire" "alsa-plugins"))
                       (path (map (lambda (name)
                                    (string-append
                                     (assoc-ref inputs name) "/bin"))
                                  '("curl" "wl-clipboard" "wtype" "ffmpeg")))
                       (libs (map (lambda (name)
                                    (string-append
                                     (assoc-ref inputs name) "/lib"))
                                  '("vulkan-loader" "openblas" "alsa-lib"
                                    "wayland" "libxkbcommon"
                                    "fontconfig-minimal" "libxcb" "libx11"
                                    "libxcursor" "libxi"
                                    "libxrandr" "pipewire" "libva" "openssl"
                                    "freetype"))))
                  (mkdir-p alsa-dir)
                  (for-each
                   (lambda (name)
                     (let ((dir (string-append (assoc-ref inputs name)
                                               "/lib/alsa-lib")))
                       (when (file-exists? dir)
                         (for-each
                          (lambda (file)
                            (let ((target (string-append alsa-dir "/"
                                                         (basename file))))
                              (unless (file-exists? target)
                                (symlink file target))))
                          (find-files dir)))))
                   alsa-inputs)
                  (wrap-program bin
                    `("PATH" ":" prefix ,path)
                    `("LD_LIBRARY_PATH" ":" prefix ,libs)
                    `("ALSA_PLUGIN_DIR" ":" = (,alsa-dir))))))))))
    (native-inputs
     (list cargo-nextest cmake-minimal mesa pkg-config shaderc
           spirv-headers util-linux vulkan-headers))
    (inputs
     (append
      (list bash-minimal alsa-lib alsa-plugins curl ffmpeg fontconfig freetype
            libva libwebp libx11 libxcb libxcursor libxi libxkbcommon libxrandr
            openblas openssl pipewire vulkan-loader wayland wl-clipboard
            wtype)
      (cargo-inputs 'hex #:module '(r0man guix packages rust-crates))))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://anoma.ly/hex/")
    (synopsis "Local-first voice dictation")
    (description
     "Hex is local-first voice dictation for Linux.  Hold a shortcut, speak,
and Hex transcribes the speech on-device and pastes it into the focused
application.  Speech models are downloaded on first use and inference stays on
the machine, using Vulkan or the CPU.  Dictations can pass through output
steps such as word replacements, cleanups, user scripts, and an optional
OpenCode rewrite, with history kept locally for a configurable period.  This
package builds the desktop application and @command{hex} command-line
interface from source and wraps them with the required native libraries and
helper programs.")
    (license (list license:expat         ;Hex
                   license:isc           ;Lucide icons
                   license:silofl1.1)))) ;Inter and IBM Plex Mono fonts
