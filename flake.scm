;; The goonix flake of this repository (~/.emacs.d), beside the Nix flake
;; (flake.nix).  The same development environment, from goonix:
;;
;;   Rust      nightly, with rust-analyzer, clippy, rustfmt and rust-src
;;             (rustic-mode)
;;   C, C++    Clang with its tools, for the native parts of Emacs
;;             packages (vterm, tree-sitter grammars)
;;   slint-lsp the language server of slint-mode
;;   eask      the Eask package manager's command line
;;   the rest  openssl, fontconfig, dbus, eudev, zlib, ncurses, libtool,
;;             pkg-config, python, git
;;
;;   guix shell .              the whole environment
;;
;; The .envrc in this tree is the Nix one (`use flake`); the goonix shell
;; is entered with `guix shell .` until goonix has its direnv function.
;; What goonix's toolchains give a Nix flake is in goonix-toolchains
;; (docs/rust.md, docs/cxx.md there).
;;
;; slint-lsp and eask-cli are in guix/emacs-d/packages.scm, from upstream's
;; release binaries, which goonix does not have.  Both are newer than the
;; Nix flake's lock, which is older.  Their binaries are patched to find
;; their libraries in the store, so nothing exports LD_LIBRARY_PATH.
;; (Whether the Nix shellHook's LD_LIBRARY_PATH is needed was measured: no
;; program of the shell was found to need it — each of slint-lsp, eask,
;; rustc, cargo, rust-analyzer, clippy-driver, rustfmt, clang and clangd
;; starts with it unset, with no library reported missing.)
;;
;; Deliberately not carried over from the Nix shell: the LD_LIBRARY_PATH
;; itself (see above).  nixfmt comes from goonix (gnu/packages/haskell-apps)
;; instead of Nix; Nix files edited outside this shell need nixfmt in the
;; home profile as well.
;;
;; The toolchains are a library input from a checkout beside this one, as in
;; the other project flakes: `guix flake lock` records its commit.  A
;; different place for it on one machine goes in flake.local.scm (not
;; committed).
(flake
 (format 1)
 (description "Development environment for ~/.emacs.d")
 (modules "guix")
 (inputs
  (toolchains (local "../goonix-toolchains")
              (commit "d3ba1ff867ab56025e88125577f01110e4e50f73")
              (as library)))
 (outputs
  (lambda (in)
    (use-modules (guix packages)
                 (emacs-d packages)
                 (toolchains cxx)
                 (toolchains rust)
                 (gnu packages autotools)
                 (gnu packages compression)
                 (gnu packages fontutils)
                 (gnu packages glib)
                 (gnu packages haskell-apps)
                 (gnu packages linux)
                 (gnu packages ncurses)
                 (gnu packages pkg-config)
                 (gnu packages python)
                 (gnu packages tls)
                 (gnu packages version-control))

    ;; Rust: the newest nightly in goonix-toolchains' data, for rustic-mode,
    ;; with the analyzer and the other tools the Nix flake's fenix complete
    ;; toolchain has.  The version is not named here, as the Nix flake's is
    ;; not pinned either.
    (define rust
      (rust-toolchain "nightly"
                      #:components '("rust-src" "rust-analyzer" "clippy" "rustfmt")))

    ;; C and C++: Clang with its tools, for the native parts of Emacs
    ;; packages (vterm, tree-sitter grammars), and as the `cc` rustc links
    ;; with.  The Nix shell's llvmPackages is Clang 21 at its pinned
    ;; nixpkgs; goonix's default is 22, the newest it has.  This is the only
    ;; C compiler in the shell, so nothing fights it over cc/c++
    ;; (docs/cxx.md).
    (define cxx (cxx-toolchain 'clang "22"))

    ;; slint-lsp and eask-cli, from guix/emacs-d/packages.scm.
    (define lsp-tools (list slint-lsp eask-cli))

    ;; The libraries the native parts of Emacs packages build against, and
    ;; the shell's general tools.
    (define libraries
      (list openssl fontconfig dbus eudev zlib ncurses libtool))
    (define tools (list pkg-config python git nixfmt))

    `((shells
       (default . ,(shell (packages (append (list rust cxx)
                                            lsp-tools
                                            libraries
                                            tools)))))))))
