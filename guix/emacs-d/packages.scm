;;; The goonix packages of ~/.emacs.d's development shell that goonix does
;;; not already have: slint-lsp and eask-cli, from upstream's release
;;; binaries.  Used by ../../flake.scm.

(define-module (emacs-d packages)
  #:use-module (toolchains binary)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages xdisorg)
  #:export (slint-lsp
            eask-cli))

;; slint-lsp is the language server of slint-mode.  Upstream's binary is a
;; Rust program with C/C++ dependencies and no RUNPATH; here it is patched
;; to find them in the store.  (The Nix shell's own slint-lsp is nixpkgs'
;; package, not this binary; nothing in the Nix shell was found to need
;; its LD_LIBRARY_PATH, so no cause for that hook is asserted here.)
(define slint-lsp
  (binary-package
   #:name "slint-lsp"
   #:version "1.19.1"
   #:sources
   (lambda (system)
     (list
      (origin
        (method url-fetch)
        (uri "https://github.com/slint-ui/slint/releases/download/v1.19.1/slint-lsp-x86_64-unknown-linux-gnu.tar.gz")
        (sha256
         (base32 "1zvqxfhf0qfrinzlhk7i9f5g3b9ph0zdp53kp7sawgis09dam8d8")))))
   #:install
   #~(lambda (roots outputs)
       (let ((out (assoc-ref outputs "out")))
         ;; The archive unpacks to a single top directory slint-lsp/, with
         ;; the binary beside its licenses.
         (install-file (string-append (car roots) "/slint-lsp")
                       (string-append out "/bin"))))
   ;; The C/C++ libraries slint-lsp links against, besides GCC's runtime
   ;; and zlib (in %binary-libraries).
   #:libraries
   (append (list libxkbcommon eudev libinput mesa fontconfig freetype)
           (%binary-libraries))
   #:supported-systems '("x86_64-linux")
   #:home-page "https://slint.dev"
   #:synopsis "Language server for Slint, from upstream's binary"
   #:description "The Slint language server, as slint-ui publishes it for
x86_64 Linux, patched to find its libraries in the store."
   ;; Slint's language tooling is triple-licensed (royalty-free, GPL-3.0-only,
   ;; or commercial), at the user's choice; the GPL option is GPL-3.0-only,
   ;; not -or-later (licenses/LICENSE.md in the release).
   #:license license:gpl3))

;; eask-cli is the command line of the Eask package manager for Emacs.  Its
;; release binary is a statically linked Node.js pkg executable, so it
;; needs no libraries.
(define eask-cli
  (binary-package
   #:name "eask-cli"
   #:version "0.12.9"
   #:sources
   (lambda (system)
     (list
      (origin
        (method url-fetch)
        (uri "https://github.com/emacs-eask/cli/releases/download/0.12.9/eask_0.12.9_linux-x64.tar.gz")
        (sha256
         (base32 "0nkdmiii8biyyfjzz9pg7w2l4jwb2dkkh7inaxa807af0in38rk3")))))
   #:install
   #~(lambda (roots outputs)
       (let ((out (assoc-ref outputs "out")))
         (install-file (string-append (car roots) "/eask")
                       (string-append out "/bin"))))
   #:supported-systems '("x86_64-linux")
   #:home-page "https://emacs-eask.github.io"
   #:synopsis "Command line of the Eask package manager for Emacs"
   #:description "Eask's command line, a statically linked binary from the
project's release, for managing and testing Emacs packages."
   #:license license:gpl3+))
