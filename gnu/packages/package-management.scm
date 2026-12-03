;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2013-2026 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2015, 2017, 2020, 2021, 2022, 2023 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2017 Muriithi Frederick Muriuki <fredmanglis@gmail.com>
;;; Copyright © 2017, 2018 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2017 Roel Janssen <roel@gnu.org>
;;; Copyright © 2017–2022 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2018 Julien Lepiller <julien@lepiller.eu>
;;; Copyright © 2018, 2019 Rutger Helling <rhelling@mykolab.com>
;;; Copyright © 2018 Sou Bunnbu <iyzsong@member.fsf.org>
;;; Copyright © 2018, 2019 Eric Bavier <bavier@member.fsf.org>
;;; Copyright © 2019-2024 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2019 Jonathan Brielmaier <jonathan.brielmaier@web.de>
;;; Copyright © 2020 Mathieu Othacehe <m.othacehe@gmail.com>
;;; Copyright © 2020, 2023, 2024, 2026 Janneke Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2020 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;; Copyright © 2020 Jesse Gibbons <jgibbons2357+guix@gmail.com>
;;; Copyright © 2020 Martin Becze <mjbecze@riseup.net>
;;; Copyright © 2020 Vincent Legoll <vincent.legoll@gmail.com>
;;; Copyright © 2021 Ivan Gankevich <i.gankevich@spbu.ru>
;;; Copyright © 2021, 2022, 2023, 2025 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2021 John Kehayias <john.kehayias@protonmail.com>
;;; Copyright © 2022, 2023 Zhu Zihao <all_but_last@163.com>
;;; Copyright © 2023, 2025-2026 jgart <jgart@dismail.de>
;;; Copyright © 2023 Wojtek Kosior <koszko@koszko.org>
;;; Copyright © 2023 Mădălin Ionel Patrașcu <madalinionel.patrascu@mdc-berlin.de>
;;; Copyright © 2024 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2024 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2024 Zheng Junjie <873216071@qq.com>
;;; Copyright © 2025 aurtzy <aurtzy@gmail.com>
;;; Copyright © 2025 Tomás Ortín Fernández <quanrong@mailbox.org>
;;; Copyright © 2025-2026 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2026 Carlos Durán Domínguez <wurt@wurt.eu>
;;; Copyright © 2025 unwox <me@unwox.com>
;;; Copyright © 2026 Owen T. Heisler <writer@owenh.net>
;;; Copyright © 2026 Kevin Deldycke <kevin@deldycke.com>
;;;
;;; This file is part of GNU Guix.
;;;
;;; GNU Guix is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Guix is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Guix.  If not, see <http://www.gnu.org/licenses/>.

(define-module (gnu packages package-management)
  #:use-module (gnu artwork)
  #:use-module (gnu packages)
  #:use-module (gnu packages acl)
  #:use-module (gnu packages attr)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages backup)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bdw-gc)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages bootstrap)          ;for 'bootstrap-guile-origin'
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages busybox)
  #:use-module (gnu packages check)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages containers)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages cpio)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages crypto)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages debian)
  #:use-module (gnu packages dejagnu)
  #:use-module (gnu packages dbm)
  #:use-module (gnu packages docbook)
  #:use-module (gnu packages file)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages ghostscript)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages golang-build)
  #:use-module (gnu packages golang-check)
  #:use-module (gnu packages golang-vcs)
  #:use-module (gnu packages golang-xyz)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages guile-xyz)
  #:use-module (gnu packages hardware)
  #:use-module (gnu packages hurd)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu packages jupyter)
  #:use-module (gnu packages less)
  #:use-module (gnu packages libedit)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages lisp)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages logging)
  #:use-module (gnu packages lua)
  #:use-module (gnu packages man)
  #:use-module (gnu packages markup)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages nettle)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages node)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages patchutils)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages perl-check)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages polkit)
  #:use-module (gnu packages popt)
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages ruby-check)
  #:use-module (gnu packages ruby-xyz)
  #:use-module (gnu packages rust-apps)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages ssh)
  #:use-module (gnu packages tcl)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages time)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages vim)
  #:use-module (gnu packages virtualization)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (gnu packages version-control)
  #:autoload   (guix build-system channel) (channel-build-system)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system glib-or-gtk)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system go)
  #:use-module (guix build-system guile)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system ruby)
  #:use-module (guix build-system trivial)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:autoload   (guix describe) (current-channels)
  #:autoload   (guix channels) (channel?
                                guix-channel?
                                repository->guix-channel)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages selinux)
  #:use-module (gnu packages elf)
  #:use-module ((guix search-paths) #:select ($SSL_CERT_DIR $SSL_CERT_FILE $GUIX_EXTENSIONS_PATH))
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1))

;; NOTE: The commit IDs used here form a linked list threaded through the git
;; history. In a phenomenon known as boot-stripping, not only the head of this
;; list is used, but also a few older versions, when a guix from this package is
;; used to build something also depending on guix.
;;
;; Therefore, if, by accident, you set this package to a non-existent commit ID,
;; it is insufficient to simply correct it with the latest commit.
;; Instead, please push one commit that rolls back Guix to before the mistake,
;; and then another that points to the first one. That way, the faulty commit
;; won't appear on the linked list.
;;
;; If you are updating this package because it fails to build, you need to
;; actually update it *twice*, as the installer is pointing to the N-1 guix
;; package revision.
(define-public guix
  ;; Latest version of Guix, which may or may not correspond to a release.
  ;; Note: the 'update-guix-package.scm' script expects this definition to
  ;; start precisely like this.
  (let ((version "1.5.0")
        (commit "5ceffb60e55b86920fd720817dd24b0e1f900ac1")
        (revision 7))
    (package
      (name "guix")

      (version (if (zero? revision)
                   version
                   (string-append version "-"
                                  (number->string revision)
                                  "." (string-take commit 7))))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url "https://git.guix.gnu.org/guix.git")
                       (commit commit)))
                (sha256
                 (base32
                  "0nb0xhd2jlg613d3z3br6yl3xj75b4vlyw9y45pwg8zrq02kjajd"))
                (file-name (string-append "guix-" version "-checkout"))))
      (build-system gnu-build-system)
      (arguments
       (list
        ;; For reproducibility, see <https://issues.guix.gnu.org/74204>.
        #:parallel-build? #f
        #:configure-flags
        #~(list
           ;; Provide channel metadata for 'guix describe'.  Don't pass
           ;; '--with-channel-url' and '--with-channel-introduction' and
           ;; instead use the defaults.
           #$(string-append "--with-channel-commit=" commit)

           "--localstatedir=/var"
           "--sysconfdir=/etc"
           (string-append "--with-bash-completion-dir="
                          #$output "/etc/bash_completion.d")
           (string-append "--with-apparmor-profile-dir="
                          #$output "/etc/apparmor.d")

           ;; Set 'DOT_USER_PROGRAM' to the empty string so we don't keep a
           ;; reference to Graphviz, whose closure is pretty big (too big for
           ;; the Guix system installation image.)
           "ac_cv_path_DOT_USER_PROGRAM=dot"

           ;; When cross-compiling, 'git' is not in $PATH (because it's not a
           ;; native input).  Thus, always explicitly pass its file name.
           (string-append "ac_cv_path_GIT="
                          (search-input-file %build-inputs "/bin/git"))

           ;; To avoid problems with the length of shebangs, choose a
           ;; fixed-width and short directory name for tests.
           "ac_cv_guix_test_root=/tmp/guix-tests")
        #:parallel-tests? #f          ;work around <http://bugs.gnu.org/21097>

        #:modules `((guix build gnu-build-system)
                    (guix build utils)
                    (srfi srfi-1)
                    (ice-9 match)
                    (ice-9 popen)
                    (ice-9 rdelim))

        #:phases
        #~(modify-phases %standard-phases
            (replace 'bootstrap
              (lambda _
                ;; Make sure 'msgmerge' can modify the PO files.
                (for-each (lambda (po)
                            (chmod po #o666))
                          (find-files "." "\\.po$"))

                (patch-shebang "build-aux/git-version-gen")

                (call-with-output-file ".tarball-version"
                  (lambda (port)
                    (display #$version port)))

                ;; Install SysV init files to $(prefix)/etc rather than /etc.
                (substitute* "nix/local.mk"
                  (("^sysvinitservicedir = .*$")
                   (string-append "sysvinitservicedir = \
$(prefix)/etc/init.d\n")))

                ;; Install OpenRC init files to $(prefix)/etc rather than /etc.
                (substitute* "nix/local.mk"
                  (("^openrcservicedir = .*$")
                   (string-append "openrcservicedir = \
$(prefix)/etc/openrc\n")))

                (invoke "sh" "bootstrap")))
            #$@(if (target-riscv64?)
                   `((add-after 'unpack 'use-correct-guile-version-for-tests
                       (lambda _
                         (substitute* "tests/gexp.scm"
                           (("2\\.0") "3.0")))))
                   '())
            #$@(if (system-hurd?)
                   `((add-after 'unpack 'disable-tests/hurd
                       (lambda _
                         (substitute* "Makefile.am"
                           (("tests/derivations.scm") "")
                           (("tests/grafts.scm") "")
                           (("tests/graph.scm") "")
                           (("tests/lint.scm") "")
                           (("tests/nar.scm") "")
                           (("tests/offload.scm") "")
                           (("tests/pack.scm") "")
                           (("tests/packages.scm") "")
                           (("tests/processes.scm") "")
                           (("tests/publish.scm") "")
                           (("tests/import/pypi.scm") "")
                           (("tests/size.scm") "")
                           (("tests/store.scm") "")
                           (("tests/substitute.scm") "")
                           (("tests/syscalls.scm") "")
                           (("tests/union.scm") "")
                           (("tests/guix-build.sh") "")
                           (("tests/guix-build-branch.sh") "")
                           (("tests/guix-hash.sh") "")
                           (("tests/guix-locate.sh") "")
                           (("tests/guix-pack.sh") "")
                           (("tests/guix-pack-relocatable.sh") "")
                           (("tests/guix-package-aliases.sh") "")
                           (("tests/guix-package-net.sh") "")
                           (("tests/guix-home.sh") "")
                           (("tests/guix-archive.sh") "")
                           (("tests/guix-environment.sh") "")
                           (("tests/guix-package.sh") "")
                           (("tests/guix-refresh.sh") "")
                           (("tests/guix-shell.sh") "")
                           (("tests/guix-shell-export-manifest.sh") "")
                           (("tests/guix-system.sh") "")
                           (("tests/guix-graph.sh") "")
                           (("tests/guix-gc.sh") "")
                           (("tests/guix-daemon.sh") "")))))
                   '())
            #$@(if (%current-target-system)
                   #~((add-before 'build 'use-host-compressors
                        (lambda* (#:key inputs #:allow-other-keys)
                          (substitute* "guix/config.scm"
                            (("[^\"]*/(bin/(bzip2|gzip|xz))" _ bin)
                             (search-input-file inputs bin))))))
                   #~())
            (add-before 'build 'set-font-path
              (lambda* (#:key native-inputs inputs #:allow-other-keys)
                ;; Tell 'dot' where to look for fonts.
                (setenv "XDG_DATA_DIRS"
                        (dirname
                         (search-input-directory (or native-inputs inputs)
                                                 "share/fonts")))))
            (add-before 'check 'copy-bootstrap-guile
              (lambda* (#:key system target inputs #:allow-other-keys)
                ;; Copy the bootstrap guile tarball in the store
                ;; used by the test suite.
                (define* (intern file #:optional recursive? name)
                  ;; Note: don't use 'guix download' here because we need to
                  ;; set the 'recursive?' argument to keep permissions bits.
                  (define base
                    (strip-store-file-name file))

                  (define code
                    `(begin
                       (use-modules (guix))
                       (with-store store
                         (let* ((item (add-to-store store ,(or name base)
                                                    ,recursive?
                                                    "sha256" ,file))
                                (root (string-append "/tmp/gc-root-"
                                                     (basename item))))
                           ;; Register a root so that the GC tests
                           ;; don't delete those.
                           (symlink item root)
                           (add-indirect-root store root)))))

                  (invoke "./test-env" "guile" "-c"
                          (object->string code)))

                (unless target
                  (if (string=? system "x86_64-linux")
                      ;; On x86_64 a test needs the i686 Guile. Unfortunately,
                      ;; their tarballs can have the same input label.
                      (for-each
                       (match-lambda
                         ((label . file)
                          (and (string-prefix? "guile-" label)
                               (string-suffix? ".tar.xz" label)
                               (intern file))))
                       inputs)
                      (intern (assoc-ref inputs #$(basename
                                                   (bootstrap-guile-url-path
                                                    (%current-system))))))

                  ;; Copy the bootstrap executables.
                  (for-each (lambda (bin)
                              (let ((input (string-append "bootstrap-" bin)))
                                (intern (assoc-ref inputs input) #t bin)))
                            (list "bash" "mkdir" "tar" "xz")))))
            (add-after 'unpack 'disable-failing-tests
              ;; XXX FIXME: These tests fail within the build container.
              (lambda _
                (substitute* "tests/syscalls.scm"
                  (("^\\(test-(assert|equal) \"(clone|setns|pivot-root)\"" all)
                   (string-append "(test-skip 1)\n" all)))
                (substitute* "tests/containers.scm"
                  (("^\\(test-(assert|equal)" all)
                   (string-append "(test-skip 1)\n" all)))
                (when (file-exists? "tests/guix-environment-container.sh")
                  (substitute* "tests/guix-environment-container.sh"
                    (("guix environment --version")
                     "exit 77\n")))))
            #$@(if (target-arm32?)
                   #~((add-after
                          'disable-failing-tests
                          'disable-failing-tests-on-arm32
                        ;; XXX FIXME: These tests fail on armhf architecture,
                        ;; see <https://codeberg.org/guix/guix/issues/5078>.
                        (lambda _
                          (substitute* "tests/syscalls.scm"
                            (("^\\(test-equal \"safe-clone and unshare succeeds\"" all)
                             (string-append "(test-skip 1)\n" all))
                            (("^\\(test-equal \"clone and unshare triggers EINVAL\"" all)
                             (string-append "(test-skip 1)\n" all))))))
                   #~())
            (add-before 'check 'set-SHELL
              (lambda _
                ;; 'guix environment' tests rely on 'SHELL' having a
                ;; correct value, so set it.
                (setenv "SHELL" (which "sh"))))
            (add-after 'install 'wrap-program
              (lambda* (#:key inputs native-inputs target #:allow-other-keys)
                (define (search-input-directories dir)
                  (filter directory-exists?
                          (map (match-lambda
                                 ((name . directory)
                                  (string-append directory "/" dir)))
                               inputs)))
                ;; Make sure the 'guix' command finds GnuTLS,
                ;; Guile-JSON, and Guile-Git automatically.
                (let* ((effective
                        (read-line
                         (open-pipe*
                          OPEN_READ
                          (search-input-file (or native-inputs inputs)
                                             "bin/guile")
                          "-c" "(display (effective-version))")))
                       (path (search-input-directories
                              (string-append "share/guile/site/" effective)))
                       (gopath (search-input-directories
                                (string-append "lib/guile/" effective
                                               "/site-ccache")))
                       (locpath (search-input-directory inputs "lib/locale")))

                  ;; Modify 'guix' directly instead of using
                  ;; 'wrap-program'.  This avoids the indirection
                  ;; through Bash, which in turn avoids getting Bash's
                  ;; own locale warnings.
                  (substitute* (string-append #$output "/bin/guix")
                    (("!#")
                     (string-append
                      "!#\n\n"
                      (object->string
                       `(set! %load-path (append ',path %load-path)))
                      "\n"
                      (object->string
                       `(set! %load-compiled-path
                              (append ',gopath %load-compiled-path)))
                      "\n"
                      (object->string
                       `(let ((path (getenv "GUIX_LOCPATH")))
                          (setenv "GUIX_LOCPATH"
                                  (if path
                                      (string-append path ":" ,locpath)
                                      ,locpath))))
                      "\n\n"))))))

            ;; The 'guix' executable has 'OUT/libexec/guix/guile' as
            ;; its shebang; that should remain unchanged, thus remove
            ;; the 'patch-shebangs' phase, which would otherwise
            ;; change it to 'GUILE/bin/guile'.
            (delete 'patch-shebangs))))
      (native-inputs
       (append (if (target-hurd?)
                   '()
                   (list guile-avahi))
               (list (libc-utf8-locales-for-target (%current-system))
                     pkg-config
                     ;; Guile libraries are needed here for cross-compilation.
                     guile-3.0-latest           ;for faster builds
                     guile-gnutls
                     guile-gcrypt
                     guile-json-4
                     guile-lib
                     guile-sqlite3
                     guile-zlib
                     guile-lzlib
                     guile-zstd
                     guile-ssh
                     guile-git
                     guile-semver
                     ;; XXX: Keep the development inputs here even though
                     ;; they're unnecessary, just so that 'guix environment
                     ;; guix' always contains them.
                     autoconf
                     automake
                     gettext-minimal
                     texinfo
                     graphviz-minimal
                     font-ghostscript   ;fonts for 'dot'
                     help2man
                     po4a-minimal)))
      (inputs
       (append (list bash-minimal
                     bzip2
                     gzip
                     sqlite
                     libgcrypt
                     zlib
                     guile-3.0-latest
                     ;; Some of the tests use "unshare" when it is available.
                     util-linux
                     ;; Tests also rely on these bootstrap executables.
                     (bootstrap-executable "bash" (%current-system) "bootstrap-bash")
                     (bootstrap-executable "mkdir" (%current-system) "bootstrap-mkdir")
                     (bootstrap-executable "tar" (%current-system) "bootstrap-tar")
                     (bootstrap-executable "xz" (%current-system) "bootstrap-xz")
                     disarchive         ;for 'guix perform-download'
                     guile-bzip2        ;for Disarchive
                     guile-lzma         ;for Disarchive
                     git-minimal        ;for 'guix perform-download'
                     (libc-utf8-locales-for-target))
               (if (target-linux?)
                   (list slirp4netns)
                   '())
               ;; Many tests rely on the 'guile-bootstrap' package.
               (cons*
                (bootstrap-guile-origin (%current-system))
                ;; On x86_64 a test needs the i686 Guile.
                (if (and (not (%current-target-system))
                         (string=? (%current-system) "x86_64-linux"))
                    (list (bootstrap-guile-origin "i686-linux"))
                    '()))
               (if (%current-target-system)
                   (list xz)
                   '())))
      (propagated-inputs
       (append (if (target-hurd?)
                   '()
                   ;; Avahi requires "glib" which doesn't cross-compile yet.
                   (list guile-avahi))
               (list guile-gnutls
                     guile-gcrypt
                     guile-json-4
                     guile-lib
                     guile-semver
                     guile-sqlite3
                     guile-ssh
                     guile-git
                     guile-zlib
                     guile-lzlib
                     guile-zstd)))
      (native-search-paths
       (list (search-path-specification
               (variable "GUIX_EXTENSIONS_PATH")
               (files '("share/guix/extensions/1.5"
                        "share/guix/extensions"))) ;deprecated
             ;; (guix git) and (guix build download) honor this variable whose
             ;; name comes from OpenSSL.
             $SSL_CERT_DIR))
      (home-page "https://www.gnu.org/software/guix/")
      (synopsis "Functional package manager for installed software packages and versions")
      (description
       "GNU Guix is a functional package manager for the GNU system, and is
also a distribution thereof.  It includes a virtual machine image.  Besides
the usual package management features, it also supports transactional
upgrades and roll-backs, per-user profiles, and much more.  It is based on
the Nix package manager.")
      (license license:gpl3+))))

(define* (channel-source->package source #:key commit)
  "Return a package for the given channel SOURCE, a lowerable object."
  (package
    (inherit guix)
    (version (string-append (package-version guix) "."
                            (if commit (string-take commit 7) "")))
    (build-system channel-build-system)
    (arguments `(#:source ,source
                 #:commit ,commit))
    (inputs '())
    (native-inputs '())
    (propagated-inputs '())))

(export channel-source->package)

(define-public guix-daemon
  ;; This package is for internal consumption: it allows us to quickly build
  ;; the 'guix-daemon' program and use that in (guix self), used by 'guix
  ;; pull'.
  (package
    (inherit guix)
    (properties `((hidden? . #t)))
    (name "guix-daemon")

    ;; Use a minimum set of dependencies.
    (native-inputs
     (modify-inputs native-inputs
       (delete "po4a" "graphviz" "font-ghostscript" "help2man")))
    (inputs
     (modify-inputs inputs
       (delete (basename (bootstrap-guile-url-path (%current-system)))
               (basename (bootstrap-guile-url-path "i686-linux"))
               "util-linux")
       (prepend guile-gnutls guile-git guile-json-4 guile-gcrypt)))

    (propagated-inputs '())

    (arguments
     (substitute-keyword-arguments arguments
       ((#:configure-flags flags '())
        ;; Pretend we have those libraries; we don't actually need them.
        #~(append #$flags
                 '("guix_cv_have_recent_guile_sqlite3=yes"
                   "guix_cv_have_recent_guile_ssh=yes")))
       ((#:tests? #f #f)
        #f)
       ((#:phases phases '%standard-phases)
        #~(modify-phases #$phases
           (delete 'set-font-path)
           (replace 'build
             (lambda _
               (invoke "make" "nix/libstore/schema.sql.hh")
               (invoke "make" "-j" (number->string
                                    (parallel-job-count))
                       "guix-daemon")))
           (delete 'copy-bootstrap-guile)
           (replace 'install
             (lambda* (#:key outputs #:allow-other-keys)
               (invoke "make" "install-binPROGRAMS")))
           (delete 'wrap-program)))))))

(define-public guix-minimal
  ;; A version of Guix which is built with the minimal set of dependencies, as
  ;; outlined in the README "Requirements" section.  Intended as a CI job, so
  ;; marked as hidden.
  (hidden-package
   (package
     (inherit guix)
     (name "guix-minimal")
     (native-inputs
      (modify-inputs native-inputs
        (delete "guile-ssh")))
     (propagated-inputs
      (modify-inputs propagated-inputs
        (delete "guile-ssh"))))))

(define-public (guix-for-channels channels)
  "Return a package corresponding to CHANNELS."
  (package
    (inherit guix)
    (source (find guix-channel? channels))
    (build-system channel-build-system)
    (arguments
     `(#:channels ,(remove guix-channel? channels)))
    (inputs '())
    (native-inputs '())
    (propagated-inputs '())))

(define-public current-guix-package
  ;; This parameter allows callers to override the package that 'current-guix'
  ;; returns.  This is useful when 'current-guix' cannot compute it by itself,
  ;; for instance because it's not running from a source code checkout.
  ;;
  ;; The default value is obtained by creating a package from the 'guix'
  ;; channel returned by 'current-channels' or, if that's the empty list, that
  ;; returned by 'repository->guix-channel' for the current directory (which
  ;; assumes that we're running from a Git checkout).  Delay computation so
  ;; that the relevant modules can be loaded lazily.
  (make-parameter
   (delay (match (or (find guix-channel? (current-channels))
                     (repository->guix-channel
                      (current-source-directory)))
            ((? channel? source)
             (package
               (inherit guix)
               (source source)
               (build-system channel-build-system)
               (arguments
                ;; This is safe to disable authentication here because the
                ;; commits are either already authenticated or they are user
                ;; owned and uncommited changes are ran anyway
                ;; (./pre-inst-env)
                (ensure-keyword-arguments arguments
                                          '(#:authenticate? #f)))
               (inputs '())
               (native-inputs '())
               (propagated-inputs '())))
            (#f #f)))))

(define-public current-guix
  (lambda ()
    "Return a package representing the currently-used Guix.  It can be
overridden by setting the 'current-guix-package' parameter."
    (match (current-guix-package)
      ((? promise? package) (force package))
      (package package))))

(define-public guix-icons
  (package
    (name "guix-icons")
    (version "0.1")
    (source %artwork-repository)
    (build-system trivial-build-system)
    (native-inputs
     (list imagemagick))
    (arguments
     `(#:modules ((guix build utils)
                  (gnu build svg))

       ;; There's no point in cross-compiling: a native build gives the same
       ;; result, independently of the system type.
       #:target #f

       #:builder
       ,(with-extensions (list guile-rsvg guile-cairo)
          #~(begin
              (use-modules (guix build utils)
                           (gnu build svg))
              (let* ((logo (string-append #$source "/logo/Guix.svg"))
                     (logo-white
                      (string-append #$source
                                     "/logo/Guix-horizontal-white.svg"))
                     (theme "hicolor")
                     (category "apps")
                     (sizes '(16 24 32 48 64 72 96 128 256 512 1024))
                     (icons
                      (string-append #$output "/share/icons/" theme))
                     (scalable-dir
                      (string-append icons "/scalable/" category)))
                (setenv "XDG_CACHE_HOME" (getcwd))

                ;; Create the scalable icon files.
                (mkdir-p scalable-dir)
                (copy-file logo
                           (string-append scalable-dir "/guix-icon.svg"))
                (copy-file logo-white
                           (string-append scalable-dir
                                          "/guix-white-icon.svg"))

                ;; Create the fixed dimensions icon files.
                (for-each
                 (lambda (size)
                   (let* ((dimension
                           (format #f "~ax~a" size size))
                          (file
                           (string-append icons "/" dimension "/" category
                                          "/guix-icon.png")))
                     (mkdir-p (dirname file))
                     (svg->png logo file
                               #:width size
                               #:height size)))
                 sizes))))))
    (home-page "https://www.gnu.org/software/guix/")
    (synopsis "GNU Guix icons")
    (description "This package contains GNU Guix icons organized according to
the Icon Theme Specification.  They can be used by applications querying the
GTK icon cache for instance.")
    (license license:cc-by-sa4.0)))

(define-public guix-backgrounds
  (package
    (name "guix-backgrounds")
    (version "0.1")
    (source %artwork-repository)
    (build-system copy-build-system)
    (arguments
     (list #:install-plan
           #~'(("backgrounds" "share/backgrounds/guix" #:exclude ("README")))))
    (home-page "https://www.gnu.org/software/guix/")
    (synopsis "Background images for GNU Guix")
    (description "The SVG files in this directory are intended to be used as
backgrounds for different components of the GNU system like login managers and
desktop environments.  The backgrounds are available in different aspect ratios
which are indicated in the file name.")
    (license (list license:public-domain license:cc-by-sa4.0))))

(define-public guix-contain
  (package
    (name "guix-contain")
    (version "0.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/guix-extensions/contain")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mc21i77in8bmc2nc8nj5snl9ds5f8wcz9ff79skl918mf5n4jjm"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:scheme-file-regexp
      #~(lambda (file stat)
          (and ((file-name-predicate #$default-scheme-file-regexp)
                file stat)
               (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                     file stat))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'build 'move-to-extension-directory
            (lambda _
              (with-directory-excursion #$output
                (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                (rename-file (string-append "share/guile/site/"
                                            (target-guile-effective-version)
                                            "/guix/extensions/contain.scm")
                             "share/guix/extensions/1.5/guix/extensions/contain.scm")))))))
    (native-inputs (list guix))
    (inputs (list (lookup-package-input guix "guile")))
    (home-page "https://codeberg.org/guix-extensions/contain")
    (synopsis "Restrain commands into Guix containers")
    (description
     "This extension provides the @command{guix contain} command,
which allows you restrain a command inside a Guix container that includes all
the packages available in your user and home profiles.  The container will have
the necessary permissions and resources so GUI applications can display and
access the network.")
    (license license:gpl3+)))

(define-public guix-diff-channels
  (let ((commit "849c88bc08c2d225ce1ef0540b4096827ece31a1")
        (revision "0"))
    (package
      (name "guix-diff-channels")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://codeberg.org/guix-extensions/diff-channels")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0jky6qjdi6kg8i8ffr310xvaqj1yqfv2i22jkzfqyznwj6ddzfa5"))))
      (build-system guile-build-system)
      (arguments
       (list
        #:scheme-file-regexp
        #~(lambda (file stat)
            (and ((file-name-predicate #$default-scheme-file-regexp)
                  file stat)
                 (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                       file stat))))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'build 'move-to-extension-directory
              (lambda _
                (with-directory-excursion #$output
                  (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                  (rename-file (string-append "share/guile/site/"
                                              (target-guile-effective-version)
                                              "/guix/extensions/diff-channels.scm")
                               "share/guix/extensions/1.5/guix/extensions/diff-channels.scm")))))))
      (native-inputs (list guix bash-minimal))
      (inputs (list (lookup-package-input guix "guile")))
      (home-page "https://codeberg.org/guix-extensions/diff-channels")
      (synopsis "Package differences between revisions")
      (description
       "This extension provides the @command{guix diff-channels} command,
which allows you to lists the new/updated packages between two sets of
channels.")
      (license license:gpl3+))))

(define-public guix-diff-drv
  (package
    (name "guix-diff-drv")
    (version "0.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/guix-extensions/diff-drv")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sjfgfxmky0nxygbimhf7qxnlb58zrl16mfi800xj39vjbmn7f12"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:scheme-file-regexp
      #~(lambda (file stat)
          (and ((file-name-predicate #$default-scheme-file-regexp)
                file stat)
               (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                     file stat))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'build 'move-to-extension-directory
            (lambda _
              (with-directory-excursion #$output
                (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                (rename-file (string-append "share/guile/site/"
                                            (target-guile-effective-version)
                                            "/guix/extensions/diff-drv.scm")
                             "share/guix/extensions/1.5/guix/extensions/diff-drv.scm")))))))
    (native-inputs (list guix))
    (inputs (list (lookup-package-input guix "guile")))
    (home-page "https://codeberg.org/guix-extensions/diff-drv")
    (synopsis "Diff ATerm derivation ('.drv') files")
    (description "This extension provides the @command{guix diff-drv} command,
which allows you to compare two ATerm derivations.")
    (license license:eupl1.2)))

(define-public guix-modules
  (package
    (name "guix-modules")
    (version "0.4.0")
    (home-page "https://codeberg.org/guix-science/guix-modules")
    (source (origin
              (method git-fetch)
              (uri (git-reference (url home-page)
                                  (commit (string-append "v" version))))
              (file-name (string-append "guix-modules-" version "-checkout"))
              (sha256
               (base32
                "1zmbd04y69gcak43rnizk8vjgpxhv5m67k3z4fk9cyiymcs872ky"))))
    (build-system guile-build-system)
    (arguments
     '(#:phases (modify-phases %standard-phases
                  (add-after 'build 'move-to-extension-directory
                    (lambda* (#:key outputs #:allow-other-keys)
                      (let* ((out (assoc-ref outputs "out"))
                             (target (string-append
                                      out
                                      "/share/guix/extensions/module.scm")))
                        (mkdir-p (dirname target))
                        (rename-file (car (find-files out "module.scm"))
                                     target)))))))
    (native-inputs (list (lookup-package-input guix "guile") guix))
    (synopsis "Generate environment modules from Guix packages")
    (description
     "Guix-Modules is an extension of Guix that provides a new @command{guix
module} command.  The @command{guix module create} sub-command creates
@dfn{environment modules}, allowing you to manipulate software environments
with the @command{module} command commonly found on @acronym{HPC,
high-performance computing} clusters.")
    (license license:gpl3+)))

(define-public guix-explorer
  (let let
      ((commit "f821e3ee5d2118719b68574ce87c5bb6fc92acb2")
       (revision "0"))
    (package
      (name "guix-explorer")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://codeberg.org/guix-extensions/explorer")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "18nsciqfvi6i3kgah3jp702hx8kwy9cvd7z76wiy7rcvli0dv1xk"))))
      (build-system guile-build-system)
      (arguments
       (list
        #:scheme-file-regexp
        #~(lambda (file stat)
            (and ((file-name-predicate #$default-scheme-file-regexp)
                  file stat)
                 (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                       file stat))))
        #:phases
        #~(modify-phases %standard-phases
            ;; During the compilation of the '.go' files the static content
            ;; will be recorded to be in the build directory.  Here we hard
            ;; code it to be in the installation so it can be found at
            ;; runtime.
            (add-before 'build 'hard-code-static-content
              (lambda _
                (substitute* "guix/extensions/explore.scm"
                  (("\\(dirname \\(current-filename\\)\\)")
                   (string-append "\""
                                  #$output "/share/guix/extensions/1.5/guix/extensions" "\"")))))
            (add-after 'build 'move-to-extension-directory
              (lambda _
                (let ((extension-dir (string-append #$output
                                                    "/share/guix/extensions/1.5/guix/extensions")))
                  (mkdir-p extension-dir)
                  (rename-file (string-append #$output "/share/guile/site/"
                                              (target-guile-effective-version)
                                              "/guix/extensions/explore.scm")
                               (string-append extension-dir "/explore.scm"))
                  (for-each (lambda (file)
                              (install-file (string-append "guix/extensions/"
                                                           file) extension-dir))
                            '("code.css" "d3.v6.js" "graph.js" "style.css"))))))))
      (native-inputs (list guix))
      (inputs (list (lookup-package-input guix "guile")))
      (home-page "https://codeberg.org/guix-extensions/explorer")
      (synopsis "Interactively explore your Guix System configuration")
      (description
       "This extension provides the @command{guix explore} command, which
allows you to navigate the services of your Guix System configuration and the
connections among them.")
      (license license:gpl3+))))

(define-public guix-list
  (let ((commit "2095ea1a578fdf219fd21b57f8d8ad1f8a1168c0")
        (revision "0"))
    (package
      (name "guix-list")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://codeberg.org/guix-extensions/list")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1a8lpk3yfj895lld5gdwvgsvwvq74zgdrx511208dafr3ajyvy07"))))
      (build-system guile-build-system)
      (arguments
       (list
        #:scheme-file-regexp
        #~(lambda (file stat)
            (and ((file-name-predicate #$default-scheme-file-regexp)
                  file stat)
                 (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                       file stat))))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'build 'move-to-extension-directory
              (lambda _
                (with-directory-excursion #$output
                  (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                  (rename-file (string-append "share/guile/site/"
                                              (target-guile-effective-version)
                                              "/guix/extensions/list.scm")
                               "share/guix/extensions/1.5/guix/extensions/list.scm")))))))
      (native-inputs (list guix bash-minimal))
      (inputs (list (lookup-package-input guix "guile")))
      (home-page "https://codeberg.org/guix-extensions/list")
      (synopsis "Package differences between revisions")
      (description
       "This extension provides the @command{guix list} command, which allows
you to list the new/updated packages between two sets of channels.")
      (license license:gpl3+))))

(define-public guix-pin
  (let ((commit "327fbd349e97b71452ba91fdae5680c5af860107")
        (revision "0"))
    (package
      (name "guix-pin")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://codeberg.org/guix-extensions/pin")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1i9926qzjvd3aslyk84b8r2sdbfqlm8mw0hkfd558bmkhamhyrs2"))))
      (build-system guile-build-system)
      (arguments
       (list
        #:scheme-file-regexp
        #~(lambda (file stat)
            (and ((file-name-predicate #$default-scheme-file-regexp)
                  file stat)
                 (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                       file stat))))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'build 'move-to-extension-directory
              (lambda _
                (with-directory-excursion #$output
                  (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                  (rename-file (string-append "share/guile/site/"
                                              (target-guile-effective-version)
                                              "/guix/extensions/pin.scm")
                               "share/guix/extensions/1.5/guix/extensions/pin.scm")))))))
      (native-inputs (list guix bash-minimal))
      (inputs (list (lookup-package-input guix "guile")))
      (home-page "https://codeberg.org/guix-extensions/pin")
      (synopsis "Pinpoint channels file to a specific commit")
      (description
       "This extension provides the @command{guix pin} command, which allows
you to pinpoint a channels file to a specific commit.")
      (license license:gpl3+))))

(define-public guix-package-version-history
  (let ((commit "e5dc46b7f1b944cde8cd964ac060510003cf45ee")
        (revision "0"))
    (package
      (name "guix-package-version-history")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url
                 "https://codeberg.org/guix-extensions/package-version-history.git")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0mqmk4fdrlhvv0ajx07180li53lam8pjrr8hryw2jzmh53df4j3s"))))
      (build-system guile-build-system)
      (arguments
       (list
        #:scheme-file-regexp
        #~(lambda (file stat)
            (and ((file-name-predicate #$default-scheme-file-regexp)
                  file stat)
                 (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                       file stat))))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'build 'move-to-extension-directory
              (lambda _
                (with-directory-excursion #$output
                  (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                  (rename-file (string-append "share/guile/site/"
                                              (target-guile-effective-version)
                                              "/guix/extensions/package-version-history.scm")
                               "share/guix/extensions/1.5/guix/extensions/package-version-history.scm")))))))
      (native-inputs (list guix))
      (inputs (list (lookup-package-input guix "guile")))
      (home-page
       "https://codeberg.org/guix-extensions/package-version-history")
      (synopsis "Find commits providing a given package version")
      (description
       "This extension provides the @command{guix package-version-history}
command, which allows you to finds the commits providing a given package
version, or several package versions at once.")
      (license license:gpl3+))))

(define-public guix-removal-reporter
  (package
    (name "guix-removal-reporter")
    (version "0.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/guix-extensions/removal-reporter")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "040zx63sxpw6bf1h7i8w66n10n64l91g3lndbwkss1rvd7x7wcny"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:scheme-file-regexp
      #~(lambda (file stat)
          (and ((file-name-predicate #$default-scheme-file-regexp)
                file stat)
               (not ((file-name-predicate "^(guix|channels|manifest)\\.scm$")
                     file stat))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'build 'move-to-extension-directory
            (lambda _
              (with-directory-excursion #$output
                (mkdir-p "share/guix/extensions/1.5/guix/extensions")
                (rename-file (string-append "share/guile/site/"
                                            (target-guile-effective-version)
                                            "/guix/extensions/removals.scm")
                             "share/guix/extensions/1.5/guix/extensions/removals.scm")))))))
    (native-inputs (list guix))
    (inputs (list (lookup-package-input guix "guile")))
    (propagated-inputs (list guile-forgejo))
    (home-page "https://codeberg.org/guix-extensions/removal-reporter")
    (synopsis "Never miss an upcoming deprecation")
    (description
     "This extension provides the @command{guix removals} command, which
allows you to detect packages affected by future removals from Guix proper.")
    (license license:gpl3+)))

(define-public toys
  (package
    (name "toys")
    (version "0.1.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://git.sr.ht/~whereiseveryone/toys")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1lk5dd5ilicil580qxp8blprzall1nlwg10qqn2i28d53mja4c6h"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-load-paths-in-entry-point
            (lambda _
              (define load-path
                (cons (string-append #$output
                                     "/share/guile/site/"
                                     (target-guile-effective-version))
                      (parse-path (getenv "GUILE_LOAD_PATH"))))
              (define load-compiled-path
                (cons (string-append #$output
                                     "/lib/guile/"
                                     (target-guile-effective-version)
                                     "/site-ccache")
                      (parse-path (getenv "GUILE_LOAD_COMPILED_PATH"))))
              (define search-paths-header
                `(begin
                   (set! %load-path
                         (append (list ,@load-path) %load-path))
                   (set! %load-compiled-path
                         (append (list ,@load-compiled-path)
                                 %load-compiled-path))))
              (substitute* "guix/extensions/toys.scm"
                ((";;@load-paths@")
                 (with-output-to-string (lambda () (write search-paths-header)))))))
          (add-after 'set-load-paths-in-entry-point 'register-guix-extension
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((ext-path (string-append #$output "/share/guix/extensions")))
                (mkdir-p ext-path)
                (copy-recursively "guix/extensions" ext-path))))
          (add-after 'register-guix-extension 'clean-up
            (lambda* _
              (delete-file "channels.scm")
              (delete-file-recursively "guix"))))))
    (native-inputs (list guile-3.0-latest))
    (inputs
     (list guile-json-4
           guile-readline
           guile-sqlite3
           guix))
    (home-page "https://toys.whereis.social/")
    (synopsis "Search engine for Guix channels")
    (description "Toys is a search engine for collecting and displaying Guix
channel data found across the internet.  Toys provides a command-line
interface for interacting with the application.")
    (license license:gpl3+)))

(define-public guix-xsearch
  (package
    (name "guix-xsearch")
    (version "2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/Baleine/guix-xsearch.git")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0id4g9slkciirmr442ygyb2044h3fhr5vavsy024g470qr6nz4vs"))))
    (build-system guile-build-system)
    (arguments
     (list
      #:source-directory "src"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-load-paths-in-entry-point
            (lambda _
              (define load-path
                (cons (string-append #$output
                                     "/share/guile/site/"
                                     (target-guile-effective-version))
                      (parse-path (getenv "GUILE_LOAD_PATH"))))
              (define load-compiled-path
                (cons (string-append #$output
                                     "/lib/guile/"
                                     (target-guile-effective-version)
                                     "/site-ccache")
                      (parse-path (getenv "GUILE_LOAD_COMPILED_PATH"))))
              (define search-paths-header
                `(begin
                   (set! %load-path
                         (append (list ,@load-path) %load-path))
                   (set! %load-compiled-path
                         (append (list ,@load-compiled-path) %load-compiled-path))))

              (substitute* "src/guix/extensions/xsearch.scm"
                ((";;@load-paths@")
                 (with-output-to-string (lambda () (write search-paths-header)))))))
          (add-after 'build 'add-extension-to-search-path
            (lambda _
              (with-directory-excursion #$output
                (mkdir-p "share/guix/extensions")
                (symlink
                 (string-append
                  #$output
                  "/share/guile/site/3.0/guix/extensions/xsearch.scm")
                 "share/guix/extensions/xsearch.scm")))))))
    ;; Avoid setting guix as propagated so that we use the user’s profile.
    (native-inputs (list guile-3.0
                         guile-xapian
                         guix))
    (home-page "https://codeberg.org/Baleine/guix-xsearch")
    (synopsis "Extension for Guix to provide faster search using Xapian")
    (description
     "The Guix Xsearch extension is a new implementation of Guix search sped up
by using a Xapian cache.")
    (license (list license:gpl3+ license:cc0))))

(define-public guix-extension-collection
  (package
    (name "guix-extension-collection")
    (version (package-version guix))
    (source
     #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:builder
      #~(mkdir #$output)))
    (propagated-inputs (list guix-compose
                             guix-contain
                             guix-diff-channels
                             guix-diff-drv
                             guix-explorer
                             guix-list
                             guix-modules
                             guix-package-version-history
                             guix-pin
                             guix-removal-reporter
                             guix-xsearch
                             toys))
    (home-page "https://codeberg.org/guix-extensions")
    (synopsis "Collection of extensions for Guix")
    (description
     "This meta-package bundles community-provided packages that extend Guix
with new @command{guix} commands you may find useful.")
    (license license:gpl3+)))

(define-public meta-package-manager
  (package
    (name "meta-package-manager")
    (version "7.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/kdeldycke/meta-package-manager")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kpqxygf4jkmyqyiqa457dnd46dv2b04w2d67hrp34cyh3slzy9z"))))
    (build-system pyproject-build-system)
    ;; Upstream uses uv-build which is not yet available in Guix.
    (arguments
     (list #:build-backend "setuptools.build_meta"))
    ;; python-pyyaml and python-tomlkit: tests/test_docs.py loads
    ;; docs/docs_update.py, which imports them.
    (native-inputs
     (list python-pytest
           python-pyyaml
           python-setuptools
           python-tomlkit))
    (propagated-inputs
     (list python-boltons
           python-click-extra
           python-extra-platforms
           python-packageurl
           python-tomli-w
           python-xmltodict))
    (home-page "https://kdeldycke.github.io/meta-package-manager/")
    (synopsis "Package managers abstraction and unification tool")
    (description
     "Meta Package Manager (mpm) is a @acronym{Command Line Interface, CLI}
that wraps multiple GNU/Linux package managers behind a unified interface.
It can list, search, install, upgrade, and remove packages across all detected
managers simultaneously.  Output formats include tables, JSON, and CSV.")
    (license license:gpl2+)))


;;;
;;; Other tools.
;;;

(define-public nix
  (package
    (name "nix")
    (version "2.32.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/NixOS/nix")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jdxj8d0gax5mycc05lw0igzvn43c21y8nkfsfbahhgxsgfnhgmy"))))
    (build-system meson-build-system)
    (arguments
     (list
      ;; Only run functional tests.
      #:configure-flags #~(list "-Dunit-tests=false")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'skip-failing-tests
            (lambda _
              (substitute* "tests/functional/meson.build"
                (("subdir\\('git-hashing'\\)")
                 "")
                (((string-append "'(" (string-join
                                       '("chroot-store"
                                         "debugger"
                                         "formatter"
                                         "lang"
                                         "nix-profile"
                                         "shell")
                                        "|") ")\\.sh',"))
                 ""))
              (substitute* "tests/functional/flakes/meson.build"
                (((string-append "'(" (string-join
                                       '("commit-lock-file-summary"
                                         "config"
                                         "dubious-query"
                                         "edit"
                                         "non-flake-inputs"
                                         "shebang")
                                        "|") ")\\.sh',"))
                 "")))))))
    (native-inputs
     (list bison
           cmake-minimal
           flex
           googletest
           jq
           man-db
           perl
           perl-dbd-sqlite
           pkg-config
           rapidcheck
           util-linux)) ; for unshare
    (inputs
     (append (list boost
                   brotli
                   bzip2
                   curl
                   editline
                   libarchive
                   blake3
                   libgc
                   libgit2
                   libseccomp
                   libsodium
                   lowdown
                   nlohmann-json
                   openssl
                   sqlite
                   toml11
                   xz
                   zlib)
             (if (or (target-x86-64?)
                     (target-x86-32?))
                 (list libcpuid)
                 '())))
    (home-page "https://nixos.org/")
    (synopsis "The Nix package manager")
    (description
     "Nix is a purely functional package manager.  This means that it treats
packages like values in purely functional programming languages such as
Haskell—they are built by functions that don't have side-effects, and they
never change after they have been built.  Nix stores packages in the Nix
store, usually the directory /nix/store, where each package has its own unique
sub-directory.")
    (license license:lgpl2.1+)))

(define-public stow
  (package
    (name "stow")
    (version "2.4.1")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://gnu/stow/stow-"
                                  version ".tar.gz"))
              (sha256
               (base32
                "02vqi0mwvs3z3bgyn2411bgnjxlw2qip56kax2zh6wr0zisiwrra"))))
    (build-system gnu-build-system)
    (inputs
     (list perl))
    (native-inputs
     (list perl perl-test-simple perl-test-output perl-capture-tiny
           perl-io-stringy))
    (home-page "https://www.gnu.org/software/stow/")
    (synopsis "Managing installed software packages")
    (description
     "GNU Stow is a symlink manager.  It generates symlinks to directories
of data and makes them appear to be merged into the same directory.  It is
typically used for managing software packages installed from source, by
letting you install them apart in distinct directories and then create
symlinks to the files in a common directory such as /usr/local.")
    (license license:gpl3+)))

(define-public xstow
  (package
    (name "xstow")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/majorkingleo/xstow")
             (commit version)
             (recursive? #t)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rnxb28mipfvg7g5lbjcsa2352yxvipgkc2mjyh70drr3jv7xkvk"))))
    (build-system gnu-build-system)
    (native-inputs (list autoconf automake))
    (synopsis "Replacement of GNU Stow written in C++")
    (description
     "XStow is a replacement of GNU Stow written in C++.  It supports all
features of Stow with some extensions.")
    (home-page "https://xstow.sourceforge.net/")
    (license license:gpl2)))

(define-public rpm
  (package
    (name "rpm")
    (version "4.20.1")
    (source (origin
              (method url-fetch)
              (uri (string-append "http://ftp.rpm.org/releases/rpm-"
                                  (version-major+minor version) ".x/rpm-"
                                  version ".tar.bz2"))
              (sha256
               (base32
                "0kqjc4k679h4s47gx4wxi049yvy9hpjcijvinqx56r43cc97wr2j"))))
    (outputs '("out" "debug"))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f                       ;tests require FHS environment
      #:configure-flags
      #~(list
         ;; TODO: Add rpm-sequoia
         "-DWITH_SEQUOIA=OFF"
         #$@(if (this-package-native-input "rpmpgp_legacy")
                #~("-DWITH_LEGACY_OPENPGP=ON")
                #~()))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'unpack-rpmpgp_legacy
            (lambda _
              (copy-recursively
               #$(this-package-native-input "rpmpgp_legacy")
               "rpmio/rpmpgp_legacy")))
          (add-after 'unpack 'fix-install
            (lambda _
              (let ((site
                     (string-append
                      #$output
                      "/lib/python"
                      #$(version-major+minor
                         (package-version
                          (this-package-native-input "python")))
                      "/site-packages")))
                (substitute* "python/CMakeLists.txt"
                  (("\\$[{]Python3_SITEARCH[}]")
                   site)))
              (substitute* "plugins/CMakeLists.txt"
                (("\\$[{]dbus-1_DATADIR[}]")
                 (string-append #$output "/share")))))
          (add-after 'install 'install-macros-file
            (lambda _
              (define macros (string-append #$output "/etc/rpm/macros"))
              (mkdir-p (dirname macros))
              (call-with-output-file macros
                (lambda (p)
                  (format p "\
%_var			/var
%_localstatedir		/var~%"))))))))
    (native-inputs
     (list pkg-config
           python
           gettext-minimal
           (origin
             (method git-fetch)
             (uri (git-reference
                    (url "https://github.com/rpm-software-management/rpmpgp_legacy")
                    (commit "1.1")))
             (file-name "rpmpgp_legacy")
             (sha256
              (base32 "0z29bdjfd5p0ygn2g9w3xjc4fx4ba8rcikk28acjl7xwfgfsa4pd")))))
    (inputs
     (list bzip2
           readline
           file
           libarchive
           libgcrypt
           dbus
           lua
           sqlite
           xz
           zlib
           elfutils
           acl
           audit
           libselinux
           libcap
           `(,zstd "lib")))
    (propagated-inputs
     ;; popt is listed in the 'Requires' of rpm.pc.
     (list popt))
    (home-page "https://rpm.org/")
    (synopsis "The RPM Package Manager")
    (description
     "The RPM Package Manager (RPM) is a command-line driven package
management system capable of installing, uninstalling, verifying, querying,
and updating computer software packages.  Each software package consists of an
archive of files along with information about the package like its version, a
description.  There is also a library permitting developers to manage such
transactions from C or Python.")

    ;; The whole is GPLv2+; librpm itself is dual-licensed LGPLv2+ | GPLv2+.
    (license license:gpl2+)))

(define-public bffe
  (let ((commit "acf2b80c4925ae26fbc52c6a1d0c33b7e6fae307")
        (revision "24"))
    (package
      (name "bffe")
      (version (git-version "0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://codeberg.org/guix/bffe.git")
                      (commit commit)))
                (sha256
                 (base32
                  "0ahp0gj4qkw4l07q7x0fjpsxlrh0ig3dvcb9pqhyx53yr73gdzv2"))
                (file-name (string-append name "-" version "-checkout"))))
      (build-system gnu-build-system)
      (native-inputs
       (list pkg-config
             autoconf
             automake

             ;; Guile libraries are needed here for cross-compilation.
             guile-3.0-latest
             guile-gnutls
             guile-json-4
             guix
             guix-data-service
             guix-build-coordinator
             guile-fibers
             guile-knots
             guile-safsaf
             guile-pfds
             guile-prometheus
             guile-lib))
      (propagated-inputs
       (list guile-gnutls
             guile-json-4
             guix
             guix-data-service
             guix-build-coordinator
             guile-fibers
             guile-knots
             guile-safsaf
             guile-pfds
             guile-prometheus
             guile-lib))
      (home-page "https://codeberg.org/guix/bffe.git")
      (synopsis "Build Farm Front-end for Guix")
      (description
       "The BFFE of Build Farm Front-end is an experimental frontend for Guix
build farms.  It works together with the Guix Data Service and Guix Build
Coordinator to submit builds and monitor the activity.

It functions as a Guile library, with the @code{run-bffe-service} procedure in
the @code{(bffe)} module as the entry point.")
      (license license:gpl3+))))

(define-public hatch
  (package
    (name "hatch")
    (version "1.16.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hatch" version))
       (sha256
        (base32 "1ca8yipmgld1g9w3hxkbkgp6p7m7yi69c6045728kghlw0gi8f8m"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1398 passed, 145 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; XXX: The most of the tests in these files failed while
              ;; setting up local project or trying to access Network; check
              ;; if the rests of the tests may be preserved.
              "--ignore=tests/backend/builders/test_wheel.py"
              "--ignore=tests/backend/builders/test_custom.py"
              "--ignore=tests/backend/builders/test_sdist.py"
              "--ignore=tests/backend/metadata/test_spec.py"
              "--ignore=tests/backend/metadata/test_core.py"
              "--ignore=tests/cli/env/test_show.py"
              "--ignore=tests/env/plugin/test_interface.py"
              "--ignore=tests/cli/build/test_build.py"
              "--ignore=tests/cli/version/test_version.py"
              "--ignore=tests/cli/project/test_metadata.py"
              "--ignore=tests/workspaces/test_config.py"
              "--ignore=tests/cli/clean/test_clean.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list git-minimal/pinned
           nss-certs-for-test
           python-editables
           python-filelock
           python-flit-core
           python-hatch-vcs
           python-pytest
           python-pytest-mock
           python-pytest-xdist
           python-trustme))
    (inputs
     (list python-backports-zstd
           python-click
           python-hatchling
           python-httpx
           python-hyperlink
           python-keyring
           python-packaging
           python-pexpect
           python-platformdirs
           python-pyproject-hooks
           python-rich
           python-shellingham
           python-tomli-w
           python-tomlkit
           python-userpath
           python-virtualenv
           (@ (gnu packages build-tools) uv)))
    (home-page "https://hatch.pypa.io/latest/")
    (synopsis "Python project management")
    (description "Hatch is a modern, extensible Python project manager.

Features

@itemize
@item Standardized build system with reproducible builds by default
@item Robust environment management with support for custom scripts
@item Configurable Python distribution management
@item Easy publishing to PyPI or other indexes
@item Version management
@item Configurable project generation with sane defaults
@item Responsive CLI, ~2-3x faster than equivalent tools
@end itemize")
    (license license:expat)))

(define-public pipx
  (package
    (name "pipx")
    (version "1.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pypa/pipx")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14gldyr5cvqh3hw137sqjsbgkb8i53r9wm1bnvxhdijh6z7gdzg3"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 186 passed, 122 deselected
      #:test-flags
      #~(list "--net-pypiserver"
              #$@(map (lambda (file) (string-append "--ignore=tests/"
                                                    file))
                      ;; Tests try finding current Python version, install
                      ;; additional packages, or compare strict version
                      ;; constrains.
                      (list "test_backends_install.py"
                            "test_environment.py"
                            "test_inject.py"
                            "test_install.py"
                            "test_install_all.py"
                            "test_interpreter.py"
                            "test_list.py"
                            "test_pin.py"
                            "test_pipx_metadata_file.py"
                            "test_reinstall.py"
                            "test_reinstall_all.py"
                            "test_run.py"
                            "test_runpip.py"
                            "test_shared_libs.py"
                            "test_standalone_interpreter.py"
                            "test_uninject.py"
                            "test_uninstall.py"
                            "test_uninstall_all.py"
                            "test_unpin.py"
                            "test_upgrade.py"
                            "test_upgrade_all.py"
                            "test_upgrade_shared.py")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-hatch-vcs
           python-hatchling
           python-pytest
           python-pytest-mock))
    (inputs
     (list python-argcomplete
           python-colorama
           python-filelock
           python-packaging
           python-platformdirs
           python-userpath
           ;; [optional]
           (@ (gnu packages build-tools) uv)))
    (home-page "https://pipx.pypa.io")
    (synopsis "Install and run Python applications in isolated environments")
    (description
     "@code{pipx} is a tool to help you install and run end-user applications
written in Python.  It's roughly similar to JavaScript's @code{npx}, and
Trisquel's @code{apt}.")
    (license license:expat)))

(define-public poetry
  (package
    (name "poetry")
    (version "2.3.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "poetry" version))
       (sha256
        (base32 "1bz3ilj0smxllm8x83jki4mlsh4v1jcadjnpg463csb56qnmg4xj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1295 passed, 9 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Network access is required.
              "--ignore=tests/console/commands/test_add.py"
              "--ignore=tests/console/commands/test_search.py"
              "--ignore=tests/console/commands/test_show.py"
              "--ignore=tests/installation/test_chef.py"
              "--ignore=tests/installation/test_chooser.py"
              "--ignore=tests/installation/test_executor.py"
              "--ignore=tests/installation/test_installer.py"
              "--ignore=tests/packages/test_direct_origin.py"
              "--ignore=tests/publishing/test_uploader.py"
              "--ignore=tests/puzzle/test_solver.py"
              "--ignore=tests/repositories/test_legacy_repository.py"
              "--ignore=tests/repositories/test_pypi_repository.py"
              "--ignore=tests/repositories/test_repository_pool.py"
              "--ignore=tests/utils/test_authenticator.py"
              "--ignore=tests/utils/test_dependency_specification.py"
              "--ignore=tests/utils/test_helpers.py"
              ;; XXX: Various incompatibility faileurs.
              "--ignore=tests/console/commands/env/test_activate.py"
              "--ignore=tests/console/commands/python/test_python_list.py"
              "--ignore=tests/console/commands/test_publish.py"
              "--ignore=tests/console/test_application_command_not_found.py"
              "--ignore=tests/inspection/test_info.py"
              "--ignore=tests/inspection/test_lazy_wheel.py"
              "--ignore=tests/puzzle/test_provider.py"
              "--ignore=tests/utils/env/python/test_manager.py"
              "--ignore=tests/utils/env/test_env.py"
              "--ignore=tests/utils/test_isolated_build.py"
              "--ignore=tests/vcs/git/test_backend.py"
              "-k" (string-join
                    (list "not test_builder_setup_generation_runs_with_pip_editable"
                          "test_check_invalid"
                          "test_create_poetry_fails_on_invalid_configuration"
                          "test_installer_with_pypi_repository"
                          "test_shell"
                          ;; RuntimeError: No lockfile found. Unable to read
                          ;; locked packages
                          "test_not_fresh_lock"
                          ;; assert False is True
                          "test_env_system_packages_are_relative_to_lib"
                          ;; poetry.inspection.info.PackageInfoError: Unable
                          ;; to determine package info for path
                          "test_info_setup_complex_calls_script")
                    " and not "))))
    (native-inputs
     (list nss-certs-for-test
           python-deepdiff
           python-pytest
           python-pytest-mock
           python-pytest-randomly
           python-pytest-xdist
           python-responses))
    (propagated-inputs
     (list python-cachecontrol
           python-cleo
           python-dulwich
           python-fastjsonschema
           python-findpython
           python-installer
           python-keyring
           python-packaging
           python-pbs-installer
           python-pendulum
           python-pkginfo
           python-platformdirs
           python-poetry-core
           python-pypa-build
           python-pyproject-hooks
           python-requests
           python-requests-toolbelt
           python-shellingham
           python-tomli
           python-tomlkit
           python-trove-classifiers
           python-virtualenv
           python-xattr))
    (home-page "https://python-poetry.org")
    (synopsis "Python dependency management and packaging made easy")
    (description
     "Poetry is a tool for dependency management and packaging in Python.  It
allows you to declare the libraries your project depends on and it will
manage (install/update) them for you.")
    (license license:expat)))

(define-public conda-bootstrap
  (package
    (name "conda-bootstrap")
    (version "25.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/conda/conda")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s8xxc8rfayfq6p3iwgp9v3hbanp30ciw7cznppn1qk1l9fy7nxj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1616 passed, 169 skipped, 12 xfailed, 673 warnings
      #:test-flags
      #~(list "-m" "not integration"
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Tests try to search for system level packages and fail with
              ;; error: The following packages are missing from the target
              ;; environment: patch, ca-certificates, zlib ...
              "--ignore=tests/cli/test_subcommands.py"
              ;; ModuleNotFoundError: No module named 'conda_libmamba_solver'
              "--ignore=tests/test_solvers.py"
              ;; Network access is required.
              "--ignore=tests/trust/test_signature_verification.py"
              "-k" (string-join
                    ;; XXX: Issues salad: network access, can't detect Conda
                    ;; environment, assertion failed; review if they may be
                    ;; fixed.
                    ;;
                    ;; test_info_all: Fails due to parallel test interference.
                    ;; test_notices_appear_once_when_running_decorated_commands
                    ;; creates and deletes an environment named "notices_test".
                    ;; When test_info_all runs in parallel, it invokes
                    ;; "conda info --envs" (sees notices_test), then the other
                    ;; test deletes it, then test_info_all invokes
                    ;; "conda info --all" (doesn't see notices_test).  The
                    ;; assertion that these outputs match fails.
                    (list "not test_PrefixData_return_value_contract"
                          "test_info_all"
                          "test__get_python_info"
                          "test_auto_update_conda"
                          "test_build_version_shows_as_changed "
                          "test_cannot_rename_base_env_by_name"
                          "test_cannot_rename_base_env_by_path"
                          "test_conda_doctor_happy_path"
                          "test_conda_doctor_happy_path_verbose"
                          "test_conda_pip_interop_dependency_satisfied_by_pip"
                          "test_create_env_json"
                          "test_denylist_channels"
                          "test_dont_update_packages_with_version_constraints"
                          "test_environment"
                          "test_exit_codes"
                          "test_explicit_missing_cache_entries"
                          "test_explicit_packages"
                          "test_export_explicit_format_validation_errors"
                          "test_export_ignore_channels_flag"
                          "test_export_no_builds_format"
                          "test_export_override_channels_and_ignore_channels_"
                          "test_export_package_alphabetical_ordering"
                          "test_export_pip_dependencies_handling"
                          "test_export_preserves_channels_from_installed_"
                          "test_export_regular_format_consistency"
                          "test_export_with_pip_dependencies_integration"
                          "test_extrapolate"
                          "test_fields_all"
                          "test_fields_invalid"
                          "test_file_locking_not_supported"
                          "test_file_locking_supported"
                          "test_frozen_env_cep22"
                          "test_get_packages_behavior_with_interoperability"
                          "test_get_python_info"
                          "test_health_check_ran"
                          "test_info_envs_frozen"
                          "test_install_1"
                          "test_install_from_extracted_package"
                          "test_installer_installs_explicit"
                          "test_is_active_prefix"
                          "test_list_all_known_prefixes_with_none_values_error"
                          "test_list_argument_variations"
                          "test_list_json"
                          "test_list_package"
                          "test_list_revisions"
                          "test_load_entrypoints_importerror"
                          "test_multiline_run_command"
                          "test_post_solve_action_raises_exception"
                          "test_post_solve_invoked"
                          "test_post_transaction_raises_exception"
                          "test_pre_solve_invoked"
                          "test_pre_transaction_raises_exception"
                          "test_print_unexpected_error_message_upload_2"
                          "test_protected_dirs_error_for_rename"
                          "test_remove_all"
                          "test_remove_all_keep_env"
                          "test_run_readonly_env"
                          "test_run_returns_int"
                          "test_run_returns_zero_errorlevel"
                          "test_solve_1"
                          "test_transaction_hooks_invoked"
                          "test_update"
                          "test_validate_subdir_config"
                          "test_validate_subdir_config_invalid_subdir")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'correct-python-executable-name
            (lambda _
              (let ((python #$(this-package-input "python-wrapper")))
                (substitute* "conda/core/initialize.py"
                  (("python_exe = join")
                   (format #f "python_exe = \"~a/bin/python\" #"
                           python))))))
          (add-after 'unpack 'do-not-use-python-root-as-prefix
            ;; XXX: Proper wrap CONDA_EXE, CONDA_ENVS_PATH, CONDA_PKGS_DIRS.
            (lambda _
              (let ((python #$(this-package-input "python-wrapper")))
                (substitute* "tests/core/test_initialize.py"
                  (("\"\"\"\\) % conda_prefix")
                   (format #f "\"\"\") % ~s" python))
                  (("CONDA_PYTHON_EXE \"%s\"' % join\\(conda_prefix")
                   (format #f "CONDA_PYTHON_EXE \"%s\"' % join(~s"
                           python))
                  (("conda_prefix = abspath\\(sys.prefix\\)")
                   (format #f "conda_prefix = abspath(~s)" #$output)))
                (substitute* "conda/base/context.py"
                  (("os.chdir\\(sys.prefix\\)")
                   (format #f "os.chdir(~s)" #$output))
                  (("sys.prefix, '.condarc'")
                   (format #f "~s, '.condarc'" #$output))
                  (("return abspath\\(sys.prefix\\)")
                   (format #f "return abspath(~s)" #$output))
                  (("os.path.join\\(sys.prefix, bin_dir, exe\\)")
                   (format #f "\"~a/bin/conda\"" #$output))
                  (("'CONDA_EXE', sys.executable")
                   (format #f "'CONDA_EXE', \"~a/bin/conda\"" #$output))))))
          (add-after 'create-entrypoints 'init
            ;; This writes a whole bunch of shell initialization files to the
            ;; prefix directory.  Many features of conda can only be used
            ;; after running "conda init".
            (lambda _
              (setenv "HOME" "/tmp")
              (invoke (string-append #$output "/bin/conda") "init")))
          (add-after 'unpack 'set-default-solver-to-classic
            (lambda _
              (substitute* "conda/base/constants.py"
                (("DEFAULT_SOLVER: Final = \"libmamba\"")
                 "DEFAULT_SOLVER: Final = \"classic\""))))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "CONDA_CLASSIC_SOLVER" "classic")
              (setenv "CONDA_DEFAULT_SOLVER" "classic")
              ;(setenv "CONDA_SOLVER" "classic")
              (setenv "CONDA_TEST_SOLVERS" "classic")
              (setenv "HOME" "/tmp")
              ;; Prevent tests from writing package cache to the output
              ;; directory, which would cause non-reproducible builds.
              (setenv "CONDA_PKGS_DIRS" "/tmp/conda-pkgs")))
          (add-after 'wrap 'wrap-executable
            ;; Conda normally resolves envs_dirs and pkgs_dirs relative
            ;; to sys.prefix, which on Guix points into the read-only
            ;; store.  Redirect these to the user's home directory so
            ;; conda can create environments and cache packages.  Use
            ;; suffix (not prefix) so that user-supplied values (e.g.
            ;; from "guix shell") take priority.
            (lambda _
              (wrap-program (string-append #$output "/bin/conda")
                `("CONDA_EXE" prefix
                  (,(string-append #$output "/bin/conda")))
                `("CONDA_ENVS_PATH" suffix
                  (,(string-append "$HOME/.conda/envs")))
                `("CONDA_PKGS_DIRS" suffix
                  (,(string-append "$HOME/.conda/pkgs")))))))))
    (native-inputs
     (list nss-certs-for-test
           patchelf
           python-hatch-vcs
           python-anaconda-client
           python-flaky
           python-flask
           python-hatchling
           python-importlib-resources
           python-pexpect
           python-pytest
           python-pytest-mock
           python-pytest-rerunfailures
           python-pytest-split
           python-pytest-timeout
           python-pytest-xdist
           python-pytest-xprocess
           python-responses
           python-werkzeug))
    (inputs
     (list python-archspec
           python-boltons
           python-boto3
           python-charset-normalizer
           python-conda-package-handling
           python-conda-content-trust
           python-distro
           python-frozendict
           python-jsonpatch
           python-menuinst
           python-packaging
           python-platformdirs
           python-pluggy
           python-pycosat
           python-requests
           python-ruamel.yaml
           python-setuptools
           python-tqdm
           python-truststore
           python-wrapper            ; for the tests test_init_all, test_initialize_dev_bash, test_initialize_dev_cmd_exe
           python-zstandard))
    (home-page "https://github.com/conda/conda")
    (synopsis "Cross-platform, OS-agnostic, system-level binary package manager")
    (description
     "Conda is a cross-platform, Python-agnostic binary package manager.  It
is the package manager used by Anaconda installations, but it may be used for
other systems as well.  Conda makes environments first-class citizens, making
it easy to create independent environments even for C libraries.  Conda is
written entirely in Python.")
    (license license:bsd-3)))

(define-public libsolv
  (package
    (name "libsolv")
    (version "0.7.35")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/openSUSE/libsolv")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gfzh9qzb7z4z7kr8fj0gafky0zvnrr6j6rb9fhmvcxvss6h4w8c"))
       (patches
        (search-patches "libsolv-conda-variant-priorization.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DENABLE_CONDA=ON"
              "-DWITH_LIBXML2=ON"
              "-DENABLE_LZMA_COMPRESSION=ON"
              "-DENABLE_BZIP2_COMPRESSION=ON"
              "-DENABLE_ZSTD_COMPRESSION=ON"
              (string-append "-DZSTD_INCLUDE_DIRS="
                             (assoc-ref %build-inputs "zstd")
                             "/include")
              (string-append "-DZSTD_LIBRARY="
                             (assoc-ref %build-inputs "zstd")
                             "/lib/libzstd.so"))))
    (native-inputs
     (list pkg-config))
    (inputs
     (list libxml2
           xz
           bzip2
           `(,zstd "lib")))
    (home-page "https://github.com/openSUSE/libsolv")
    (synopsis "Library for solving package dependencies")
    (description
     "Libsolv is a library for solving package dependencies using a SAT solver.
It is used by the RPM package manager and the Mamba/Conda package managers.")
    (license license:bsd-3)))

(define-public libmamba
  (package
    (name "libmamba")
    (version "2.3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mamba-org/mamba")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10zvhm9mx4jcvkfqnzp1h1va48zfhz8wbpan1imq3b08493h53nz"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DBUILD_LIBMAMBA=ON"
              "-DBUILD_SHARED=ON"
              "-DBUILD_LIBMAMBA_TESTS=ON"
              "-DBUILD_LIBMAMBAPY=OFF"
              "-DBUILD_MICROMAMBA=OFF"
              "-DBUILD_MAMBA_PACKAGE=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'add-find-zstd
            (lambda* (#:key inputs #:allow-other-keys)
              (mkdir-p "cmake/modules")
              ;; We build zstd from Makefile rather than cmake.
              ;; That means zstd doesn't install their zstdConfig.cmake.
              ;; Hence, we have to create our own cmake file in mamba to have
              ;; cmake find zstd.
              (with-output-to-file "cmake/modules/Findzstd.cmake"
                (lambda ()
                  (display "
find_path(ZSTD_INCLUDE_DIR zstd.h)
find_library(ZSTD_LIBRARY NAMES zstd)

if(ZSTD_INCLUDE_DIR AND ZSTD_LIBRARY)
  set(zstd_FOUND TRUE)
  if(NOT TARGET zstd::libzstd_shared)
    add_library(zstd::libzstd_shared UNKNOWN IMPORTED)
    set_target_properties(zstd::libzstd_shared PROPERTIES
      IMPORTED_LOCATION \"${ZSTD_LIBRARY}\"
      INTERFACE_INCLUDE_DIRECTORIES \"${ZSTD_INCLUDE_DIR}\")
  endif()
endif()
")))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                ;; Create fake root prefix and home for tests
                (let ((fake-root (string-append (getcwd) "/fake-mamba-root"))
                      (fake-home (string-append (getcwd) "/fake-home")))
                  (mkdir-p (string-append fake-root "/pkgs"))
                  (mkdir-p (string-append fake-root "/envs"))
                  (mkdir-p (string-append fake-root "/conda-meta"))
                  (mkdir-p fake-home)
                  (setenv "MAMBA_ROOT_PREFIX" fake-root)
                  (setenv "HOME" fake-home))
                (invoke "./libmamba/tests/test_libmamba"
                        "~which" ; expects /bin, /usr/bin
                        "~user_home_dir" ; getpwuid fails in build container
                        "~SubdirIndexLoader" ; downloads from conda.anaconda.org
                        "~Create problem graph" ; downloads from conda.anaconda.org
                        "~Test create_conda_forge utility" ; downloads from conda.anaconda.org
                        "~Install highest priority package" ; timestamp is 0 in build env
                        "~Use CA certificate from the root prefix" ; no CA certs in build env
                        "~remote_yaml_file")))))))  ; downloads from raw.githubusercontent.com
    (native-inputs
     (list catch2-3.5 cli11 pkg-config python))
    (inputs
     (list curl
           libarchive
           libsolv
           openssl
           simdjson
           `(,zstd "lib")))
    (propagated-inputs
     (list fmt-12
           libexpected
           nlohmann-json
           reproc
           spdlog
           yaml-cpp))
    (home-page "https://github.com/mamba-org/mamba")
    (synopsis "Fast cross-platform package manager library")
    (description
     "Libmamba is a C++ library that provides fast package management
functionality.  It uses libsolv for dependency resolution and is the
foundation for the Mamba package manager.")
    (license license:bsd-3)))

(define-public lix
  (package
    (name "lix")
    (version "2.95.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.lix.systems/lix-project/lix")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0clsq6l9v79nyggb12bz44zzpl6dh4haiv3q4kkik0hwlyr62j5c"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (for-each delete-file-recursively
                      '("bench"
                        "maintainers"
                        "subprojects/aws_sdk"
                        "subprojects/lix-clang-tidy"
                        "subprojects/nix-eval-jobs"
                        "releng"))))))
    (build-system meson-build-system)
    (arguments
     (list
      #:modules '(((ice-9 match) #:select (match-lambda))
                  ((ice-9 regex) #:select (match:substring))
                  ((srfi srfi-2) #:select (and-let*))
                  (guix build utils)
                  (guix build meson-build-system))
      #:configure-flags
      ;; TODO: enable docs.
      #~(list "-Denable-docs=false"
              "--wrap-mode=nodownload"  ;for cargo dependencies
              (string-append
               "-Dc_link_args=-Wl,-rpath="
               (string-join
                (map (lambda (file)
                       (dirname (search-input-file
                                 %build-inputs
                                 (string-append "lib/"
                                                file))))
                     (list "libbrotlidec.so"
                           "libcurl.so"
                           "libeditline.so"
                           "libarchive.so"
                           "libcpuid.so"
                           "libseccomp.so"
                           "liblowdown.so"
                           "libcrypto.so"
                           "libsqlite3.so"))
                ":")))
      #:test-options
      #~(list "--suite=check")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'configure 'set-cc-to-clang
            (lambda* (#:key inputs #:allow-other-keys)
              (setenv "CC" (search-input-file inputs "bin/clang"))
              (setenv "CXX" (search-input-file inputs "bin/clang++"))))
          (add-before 'configure 'prepare-cargo-deps
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((vendor-dir (in-vicinity (getcwd) "vendor"))
                    (crate-regex (make-regexp "rust-(.*)\\.tar\\.gz")))
                (for-each
                 (match-lambda
                   ((label . file)
                    (and-let* ((crate-match (regexp-exec crate-regex label))
                               (crate-name (match:substring crate-match 1))
                               ((not (string-null? crate-name)))
                               (target-dir (in-vicinity vendor-dir crate-name)))
                      (mkdir-p target-dir)
                      (invoke "tar" "xzf" file "-C" target-dir
                              "--strip-components=1"))))
                 inputs)
                (setenv "MESON_PACKAGE_CACHE_DIR" vendor-dir))))
          ;; Phase 'check' (unit tests): 6 test suites pass, 0 fail.
          ;; 49 individual tests skipped, ABI differences.
          (add-before 'check 'check-filter
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "GTEST_FILTER"
                        (string-join
                         (list "-CommonProtoTest.*"
                               "ServeProtoTest.*"
                               "WorkerProtoTest.*"
                               "StorePathTest.*"
                               "DerivationTest.*"
                               "PathTree.*"
                               "*_RapidCheck.*") ":")))))
          ;; Phase 'check-install' (integration tests): 61 tests pass,
          ;; 9 skip (git/network/sandbox requirements), 0 fail.
          ;; The functional2 suite (1122 pytest-xdist tests)
          ;; requires network.
          (add-after 'unpack 'skip-tests-for-check-install
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (substitute* "meson.build"
                  (("subdir\\('tests/functional2'\\)")
                   "# subdir('tests/functional2')"))
                (let ((failing-tests
                       (string-join (list "'(repair-chroot"
                                          "build-remote-input-addressed"
                                          "build-remote-content-addressed-fixed"
                                          "pre-hook"
                                          "post-hook"
                                          "repl"
                                          "supplementary-groups"
                                          "shell"
                                          "mtls-substituter-ssl-client-cert)")
                                    "|")))
                  (substitute* "tests/functional/meson.build"
                    (((string-append failing-tests "\\.sh'")
                      all)
                     (string-append "# " all)))))))
          (add-after 'install 'prepare-check-install
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (let* ((bin (string-append #$output "/bin:"))
                       (libexe (string-append #$output "/libexe/lix:"))
                       (path (string-append bin libexe
                                            (getenv "PATH")))
                       (test-dir (string-append (getcwd)
                                                "/check-install-tests")))
                  (mkdir-p test-dir)
                  (setenv "DESTDIR" test-dir)
                  (setenv "PATH" path)))))
          (add-after 'prepare-check-install 'check-install
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (let ((orig-nix (getenv "NIX_STORE")))
                  (setenv "NIX_STORE" "/nix/store")
                  (invoke "meson"
                          "test"
                          "--suite=installcheck"
                          "--print-errorlogs")
                  (setenv "NIX_STORE" orig-nix))))))))
    (native-inputs
     (append
      (list capnproto-clang
            clang
            cmake-minimal
            coreutils-minimal ;For tests.
            jq
            lld
            llvm
            pkg-config
            rust
            `(,rust "cargo")
            xz) ;For tests.
      (cargo-inputs 'lix)))
    (inputs
     (list ;aws-sdk-cpp ;TODO: aws-sdk with openssl
           boost
           brotli
           busybox
           curl
           editline
           googletest
           libarchive
           libcpuid
           libseccomp
           lowdown
           ncurses
           nlohmann-json
           openssl
           pegtl
           python
           rapidcheck
           rust-cbindgen
           sqlite
           toml11))
    (propagated-inputs
     (list python-frontmatter
           python-pycapnp))
    (home-page "https://lix.systems")
    (synopsis "Nix compatible package manager")
    (description
     "The Lix package provides an independent reimplementation of the Nix package
management system, which is compatible with the original one.")
    (license license:gpl2)))

(define-public python-gyp
  ;; Google does not release versions.
  (let ((commit "1615ec326858f8c2bd8f30b3a86ea71830409ce4")
        (revision "2"))
    (package
      (name "python-gyp")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://chromium.googlesource.com/external/gyp")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "02rnmw7k2r33x5nbb5xb8kk170hk0s1wmwfqpsx4cij1wbi4bqhk"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        #:test-flags
        #~(list "--ignore-glob=test/win/**/*.py")
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'remove-six-requirements
              (lambda _
                (substitute* "pylib/gyp/generator/ninja.py"
                  (("six\\.ensure_binary\\(outputs\\[0\\]\\)")
                   "outputs[0].encode('utf-8')")
                  (("import six")
                   ""))
                (substitute* '("pylib/gyp/common.py"
                               "pylib/gyp/msvs_emulation.py"
                               "test/lib/TestGyp.py")
                  (("from six\\.moves import collections_abc")
                   "import collections")
                  (("collections_abc")
                   "collections.abc"))))
            (add-after 'unpack 'python-3.12-compatibility
              (lambda _
                (substitute* "pylib/gyp/input_test.py"
                  (("assertEquals") "assertEqual"))))
            (add-before 'check 'configure-tests
              (lambda _
                (setenv "PYTHONPATH"
                        (string-append (getcwd) "/test/lib:"
                                       (getenv "GUIX_PYTHONPATH"))))))))
      (native-inputs (list python-pytest python-setuptools))
      (home-page "https://gyp.gsrc.io/")
      (synopsis "GYP is a Meta-Build system")
      (description
       "GYP builds build systems for large, cross platform applications.
It can be used to generate XCode projects, Visual Studio projects, Ninja build
files, and Makefiles.")
      (license license:bsd-3))))

(define-public python-libmambapy
  (package
    (inherit libmamba)
    (name "python-libmambapy")
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "tests/")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              (chdir "libmambapy")))
          (add-before 'build 'set-cmake-prefix-path
            (lambda* (#:key inputs #:allow-other-keys)
              (setenv "CMAKE_PREFIX_PATH"
                      (string-append (assoc-ref inputs "libmamba")
                                     ":" (or (getenv "CMAKE_PREFIX_PATH") ""))))))))
    (native-inputs
     (list cmake-minimal
           ninja
           pkg-config
           pybind11-2
           python-scikit-build
           python-pytest
           python-setuptools))
    (inputs
     (list libmamba))
    (home-page "https://github.com/mamba-org/mamba")
    (synopsis "Python bindings for libmamba")
    (description
     "Libmambapy provides Python bindings for the libmamba library,
enabling fast package management functionality in Python applications.")
    (license license:bsd-3)))

(define-public python-conda-libmamba-solver
  (package
    (name "python-conda-libmamba-solver")
    (version "25.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/conda/conda-libmamba-solver")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vzynzpkhi90bydg2azvi95siq3f1csda2sv9yffhxpcv51v12dp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Most tests require network access to fetch conda channels/packages.
      #:test-flags
      #~(list "--ignore=tests/test_channels.py"       ; network: fetch channels
              "--ignore=tests/test_downstream.py"     ; network: conda-build
              "--ignore=tests/test_index.py"          ; network: channel index
              "--ignore=tests/test_performance.py"    ; commercial codspeed service
              "--ignore=tests/test_repoquery.py"      ; network: repo queries
              "--ignore=tests/test_shards.py"         ; network: shard fetching
              "--ignore=tests/test_shards_subset.py"  ; network: shard ops
              "--ignore=tests/test_solver.py"         ; network: solver
              "--ignore=tests/test_solver_differences.py"  ; network: solver
              "--ignore=tests/test_workarounds.py")   ; network: workarounds
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (propagated-inputs
     (list python-boltons
           python-libmambapy
           python-msgpack
           python-requests
           python-zstandard))
    (native-inputs
     (list conda-bootstrap  ; For sanity-check (imports conda)
           ;python-conda-index
           python-hatchling
           python-hatch-vcs
           python-pytest
           python-pytest-xprocess))
    ;; We avoid propagating conda-bootstrap's dependencies in conda-bootstrap.
    ;; This means we have to repeat conda-bootstrap's dependencies here.
    (inputs
     (package-inputs conda-bootstrap))
    (home-page "https://github.com/conda/conda-libmamba-solver")
    (synopsis "Fast Mamba solver for Conda")
    (description
     "The conda-libmamba-solver package provides a fast solver backend for
Conda based on the libmamba library.  It significantly speeds up dependency
resolution compared to the classic solver.")
    (license license:bsd-3)))

(define-public conda
  (package
    (inherit conda-bootstrap)
    (name "conda")
    (version "25.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/conda/conda")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s8xxc8rfayfq6p3iwgp9v3hbanp30ciw7cznppn1qk1l9fy7nxj"))
       (patches
        (search-patches "conda-fix-plugin-settings-test.patch"
                        "conda-fix-cross-platform-export-tests.patch"))))
    (arguments
     (substitute-keyword-arguments arguments
       ((#:phases phases)
        #~(modify-phases #$phases
            ;; Remove the patch that forces classic solver - we have libmamba
            (delete 'set-default-solver-to-classic)
            ;; Replace pre-check to not force classic solver
            (replace 'pre-check
              (lambda _
                (setenv "HOME" "/tmp")
                ;; Prevent tests from writing package cache to the output
                ;; directory, which would cause non-reproducible builds.
                (setenv "CONDA_PKGS_DIRS" "/tmp/conda-pkgs")))))))
    (propagated-inputs
     (modify-inputs propagated-inputs
       (prepend python-conda-libmamba-solver)))))

(define-public conan
  (package
    (name "conan")
    (version "2.24.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/conan-io/conan")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i5azy26nd9klf9k23dz9mq2h1nlfzmrnq02983q5ql7gnn5gzwf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1500 passed, 11 skipped
      #:test-flags
      #~(list "-m" "not slow and not docker_runner and not artifactory_ready"
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; XXX: Run only unittests, maybe try to include integration and
              ;; functional as well when all failing tests are stabilized.
              "--ignore=test/functional/"
              "--ignore=test/integration/"
              "--ignore=test/performance/"
              ;; One test errors with assertion not equal.
              (string-append "--deselect=test/unittests/tools/env/"
                             "test_env_files.py::test_env_files_sh[None]"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-paths
            (lambda* (#:key inputs #:allow-other-keys)
              ;; It seems that PATH is manipulated, as printenv is not found
              ;; during tests.  Patch in its exact location.
              (substitute* "conan/tools/env/environment.py"
                (("printenv")
                 (search-input-file inputs "bin/printenv")))))
          (add-after 'unpack 'use-current-cmake-for-tests
            (lambda _
              (substitute* (find-files "test" "\\.py$")
                (("@pytest.mark.tool\\(\"cmake\", \".*\")")
                 "@pytest.mark.tool(\"cmake\")"))))
          (add-before 'check 'configure-tests
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "CONFIG_SHELL" (which "sh"))
                (setenv "PATH" (string-append (getenv "PATH") ":"
                                              #$output "/bin"))))))))
    (native-inputs
     (list autoconf-wrapper
           automake
           cmake-minimal
           git-minimal/pinned
           libtool
           meson
           ninja
           pkg-config
           python-bottle
           python-mock
           python-parameterized
           python-pytest-8
           python-pytest-xdist
           python-setuptools
           python-webtest
           which))
    (inputs
     (list coreutils ;for printenv
           python-colorama
           python-dateutil
           python-distro
           python-fasteners
           python-jinja2
           python-patch-ng
           python-pyyaml
           python-requests
           python-urllib3
           ;; [server]
           python-bottle
           python-pluginbase
           python-pyjwt))
    (home-page "https://conan.io")
    (synopsis "Decentralized C/C++ package manager")
    (description "Conan is a package manager for C and C++ developers that
boasts the following features:
@itemize
@item
It is fully decentralized.  Users can host their packages on their own private
servers.
@item
It can create, upload and download binaries for any configuration and
platform, including cross-compiled ones.
@item
It integrates with any build system, including CMake, Makefiles, Meson, etc.
@item
It is extensible; its Python-based recipes, together with extensions points
allow for great power and flexibility.
@end itemize")
    (license license:expat)))

(define-public gwl
  (package
    (name "gwl")
    (version "0.5.1")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://gnu/gwl/gwl-" version ".tar.gz"))
              (sha256
               (base32
                "08h76ib7hmqyj354aazxqyz0galhywz4093f8hc4py7hbg0rcm27"))))
    (build-system gnu-build-system)
    (arguments
     `(#:parallel-build? #false ; for reproducibility
       #:make-flags
       '("GUILE_AUTO_COMPILE=0" "GWL_SKIP_INTEGRATION_TESTS=1")
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'disable-test
           (lambda _
             ;; This test loads a workflow, which requires a working Guix installation.
             (substitute* "tests/cache.scm"
               (("\\(test-assert \"workflows with same file name have different cache prefixes\"" m)
                (string-append "#;" m))))))))
    (native-inputs
     (list autoconf automake pkg-config texinfo graphviz))
    (inputs
     (let ((p (package-input-rewriting
               `((,guile-3.0 . ,guile-3.0-latest))
               #:deep? #false)))
       (list guix
             guile-3.0-latest
             (p guile-commonmark)
             (p guile-config)
             (p guile-drmaa)
             (p guile-gcrypt)
             (p guile-pfds)
             (p guile-syntax-highlight)
             (p guile-wisp))))
    (home-page "https://workflows.guix.info")
    (synopsis "Workflow management extension for GNU Guix")
    (description "The @dfn{Guix Workflow Language} (GWL) provides an
extension to GNU Guix's declarative language for package management to
automate the execution of programs in scientific workflows.  The GWL
can use process engines to integrate with various computing
environments.")
    ;; The Scheme modules in guix/ and gnu/ are licensed GPL3+,
    ;; the web interface modules in gwl/ are licensed AGPL3+,
    ;; and the fonts included in this package are licensed OFL1.1.
    (license (list license:gpl3+ license:agpl3+ license:silofl1.1))))

(define-public gwl/next
  (let ((commit "343a454a427ae049cc0ac5fc5d6de94ebe5d65d2")
        (revision "0"))
    (package
      (inherit gwl)
      (name "gwl-next")
      (version (git-version "0.5.1" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://git.savannah.gnu.org/git/gwl.git")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "153bgcjqw6jp0yl0vj0k67k9c8lw82vac6b0cnacrjrcb24lcpdq")))))))

(define-public guix-build-coordinator
  (let ((commit "e37ae163f135cae1c8d3672a3bebbf4800050553")
        (revision "146"))
    (package
      (name "guix-build-coordinator")
      (version (git-version "0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://codeberg.org/guix/build-coordinator.git")
                      (commit commit)))
                (sha256
                 (base32
                  "1jka7v3cm81lyp3rkqka9an4p31j5mr7p2sjjfi5x7wmzf1r3ky0"))
                (file-name (string-append name "-" version "-checkout"))))
      (build-system gnu-build-system)
      (arguments
       (list
        #:modules `(((guix build guile-build-system)
                     #:select (target-guile-effective-version))
                    ,@%default-gnu-modules)
        #:imported-modules `((guix build guile-build-system)
                             ,@%default-gnu-imported-modules)
        #:phases
        #~(modify-phases %standard-phases
            (add-before 'bootstrap 'set-VERSION
              (lambda _
                (call-with-output-file "VERSION"
                  (lambda (port)
                    (simple-format port "~A~%" #$version)))))
            (add-before 'build 'set-GUILE_AUTO_COMPILE
              (lambda _
                ;; To avoid warnings relating to 'guild'.
                (setenv "GUILE_AUTO_COMPILE" "0")))
            (add-after 'install 'wrap-executable
              (lambda* (#:key inputs outputs target #:allow-other-keys)
                (let* ((out (assoc-ref outputs "out"))
                       (bin (string-append out "/bin"))
                       (guile (assoc-ref inputs "guile"))
                       (version (target-guile-effective-version))
                       (scm (string-append out "/share/guile/site/" version))
                       (go  (string-append out "/lib/guile/" version "/site-ccache")))
                  (for-each
                   (lambda (file)
                     (simple-format (current-error-port) "wrapping: ~A\n" file)
                     (let ((guile-inputs (list
                                          "guile-json"
                                          "guile-gcrypt"
                                          "guix"
                                          "guile-prometheus"
                                          "guile-lib"
                                          "guile-lzlib"
                                          "guile-zlib"
                                          "guile-sqlite3"
                                          "guile-gnutls"
                                          #$@(if (target-hurd?)
                                                 '()
                                                 '("guile-fibers"
                                                   "guile-knots")))))
                       (wrap-program file
                         `("PATH" ":" prefix
                           (,bin
                            ;; Support building without sqitch as an input, as it
                            ;; can't be cross-compiled yet
                            ,@(or (and=> (assoc-ref inputs "sqitch")
                                         list)
                                  '())))
                         `("GUIX_LOCPATH" ":" prefix
                           (,(string-append (assoc-ref inputs "glibc-utf8-locales")
                                            "/lib/locale")))
                         `("GUILE_LOAD_PATH" ":" prefix
                           (,scm ,(string-join
                                   (map (lambda (input)
                                          (simple-format
                                           #f "~A/share/guile/site/~A"
                                           (assoc-ref inputs input)
                                           version))
                                        guile-inputs)
                                   ":")))
                         `("GUILE_LOAD_COMPILED_PATH" ":" prefix
                           (,go ,(string-join
                                  (map (lambda (input)
                                         (simple-format
                                          #f "~A/lib/guile/~A/site-ccache"
                                          (assoc-ref inputs input)
                                          version))
                                       guile-inputs)
                                  ":"))))))
                   (find-files bin)))))
            (delete 'strip))))             ; As the .go files aren't compatible
      (native-inputs
       (list pkg-config
             autoconf
             automake
             guile-gnutls

             ;; Guile libraries are needed here for cross-compilation.
             guile-json-4
             guile-gcrypt
             guix
             guile-prometheus
             guile-fibers
             guile-knots
             guile-lib
             guile-3.0-latest))
      (inputs
       (list guile-3.0-latest
             sqlite-next
             bash-minimal
             (libc-utf8-locales-for-target)
             sqitch))
      (propagated-inputs
       (list guile-prometheus
             guile-gcrypt
             guile-json-4
             guile-lib
             guile-lzlib
             guile-zlib
             guile-sqlite3
             guix
             guile-gnutls
             guile-fibers
             guile-knots))
      (home-page "https://codeberg.org/guix/build-coordinator")
      (synopsis "Tool to help build derivations")
      (description
       "The Guix Build Coordinator helps with performing lots of builds across
potentially many machines, and with doing something with the results and
outputs of those builds.")
      (license license:gpl3+))))

(define-public guix-build-coordinator/agent-only
  (package
    (inherit guix-build-coordinator)
    (name "guix-build-coordinator-agent-only")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            (add-after 'install 'strip-non-agent-files
              (lambda _
                (delete-file-recursively
                 (string-append #$output "/share/guix-build-coordinator"))
                (delete-file
                 (string-append #$output "/bin/guix-build-coordinator"))))))))
    (native-inputs
     (list pkg-config
           autoconf
           automake
           guile-gnutls

           ;; Guile libraries are needed here for cross-compilation.
           guile-json-4
           guile-gcrypt
           guix
           guile-prometheus
           guile-lib
           guile-3.0-latest))
    (inputs
     (list guile-3.0-latest
           guix
           guile-prometheus
           guile-gcrypt
           guile-json-4
           guile-lib
           guile-lzlib
           guile-zlib
           guile-gnutls
           bash-minimal
           (libc-utf8-locales-for-target)))
    (propagated-inputs
     '())
    (description
     "The Guix Build Coordinator helps with performing lots of builds across
potentially many machines, and with doing something with the results and
outputs of those builds.

This package just includes the agent component.")))

;; XXX: Maybe move to jupyter module.
(define-public guix-jupyter
  (package
    (name "guix-jupyter")
    (version "0.3.1")
    (home-page "https://codeberg.org/guix-science/guix-jupyter")
    (source (origin
              (method git-fetch)
              (uri (git-reference (url home-page)
                                  (commit (string-append "v" version))))
              (sha256
               (base32
                "1yvrmaj4qcb9vn2nfjz1q0cil830hvmxpp8cgi76aylbnv36aask"))
              (file-name (string-append "guix-jupyter-" version "-checkout"))))
    (build-system gnu-build-system)
    (arguments
     `(#:modules ((srfi srfi-26)
                  (ice-9 match)
                  (ice-9 popen)
                  (ice-9 rdelim)
                  (guix build utils)
                  (guix build gnu-build-system))

       #:phases
       (modify-phases %standard-phases
         (add-after 'install 'sed-kernel-json
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let* ((out   (assoc-ref outputs "out"))
                    (guix  (assoc-ref inputs  "guix"))
                    (guile (assoc-ref inputs  "guile"))
                    (json  (assoc-ref inputs  "guile-json"))
                    (git   (assoc-ref inputs  "guile-git"))
                    (bs    (assoc-ref inputs  "guile-bytestructures"))
                    (s-zmq (assoc-ref inputs  "guile-simple-zmq"))
                    (gcrypt (assoc-ref inputs  "guile-gcrypt"))
                    (deps  (list out s-zmq guix json git bs gcrypt))
                    (effective
                     (read-line
                      (open-pipe* OPEN_READ
                                  (string-append guile "/bin/guile")
                                  "-c" "(display (effective-version))")))
                    (path (map (cut string-append "-L\", \"" <>
                                    "/share/guile/site/"
                                    effective)
                               deps))
                    (gopath (map (cut string-append "-C\", \"" <>
                                      "/lib/guile/" effective
                                      "/site-ccache")
                                 deps))
                    (kernel-dir (string-append out "/share/jupyter/kernels/guix/")))
               (substitute* (string-append kernel-dir "kernel.json")
                 (("-s")
                  (string-join
                   (list (string-join path "\",\n\t\t\"")
                         (string-join gopath "\",\n\t\t\"")
                         "-s")
                   "\",\n\t\t\""))
                 (("guix-jupyter-kernel.scm")
                  (string-append out "/share/guile/site/" effective
                                 "/guix-jupyter-kernel.scm")))))))))
    (native-inputs
     (list autoconf
           automake
           pkg-config
           ;; For testing.
           jupyter
           python-ipython
           python-ipykernel))
    (inputs
     (list guix (lookup-package-native-input guix "guile")))
    (propagated-inputs
     (list guile-json-4 guile-simple-zmq guile-gcrypt))
    (synopsis "Guix kernel for Jupyter")
    (description
     "Guix-Jupyter is a Jupyter kernel.  It allows you to annotate notebooks
with information about their software dependencies, such that code is executed
in the right software environment.  Guix-Jupyter spawns the actual kernels
such as @code{python-ipykernel} on behalf of the notebook user and runs them
in an isolated environment, in separate namespaces.")
    (license license:gpl3+)))

(define-public nar-herder
  (let ((commit "b51eb4a9978ab27286a515e288b021fed86a7cbf")
        (revision "60"))
    (package
      (name "nar-herder")
      (version (git-version "0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://codeberg.org/guix/nar-herder.git")
                      (commit commit)))
                (sha256
                 (base32
                  "1wk7fk5zq4gwgl86kzk8pf8s81j9vs8bf5nj6gin4zky8ck299zs"))
                (file-name (string-append name "-" version "-checkout"))))
      (build-system gnu-build-system)
      (arguments
       (list
        #:modules `(((guix build guile-build-system)
                     #:select (target-guile-effective-version))
                    ,@%default-gnu-modules)
        #:imported-modules `((guix build guile-build-system)
                             ,@%default-gnu-imported-modules)
        #:phases
        #~(modify-phases %standard-phases
            (add-before 'build 'set-GUILE_AUTO_COMPILE
              (lambda _
                ;; To avoid warnings relating to 'guild'.
                (setenv "GUILE_AUTO_COMPILE" "0")))
            (add-after 'install 'wrap-executable
              (lambda* (#:key inputs outputs target #:allow-other-keys)
                (let* ((out (assoc-ref outputs "out"))
                       (bin (string-append out "/bin"))
                       (guile (assoc-ref inputs "guile"))
                       (version (target-guile-effective-version))
                       (scm (string-append out "/share/guile/site/" version))
                       (go  (string-append out "/lib/guile/" version "/site-ccache")))
                  (for-each
                   (lambda (file)
                     (simple-format (current-error-port) "wrapping: ~A\n" file)
                     (let ((guile-inputs (list
                                          "guile-json"
                                          "guile-gcrypt"
                                          "guix"
                                          "guile-lib"
                                          "guile-lzlib"
                                          "guile-zstd"
                                          "guile-prometheus"
                                          "guile-sqlite3"
                                          "guile-gnutls"
                                          "guile-fibers"
                                          "guile-knots"
                                          "guile-safsaf"
                                          "guile-webutils"
                                          "guile-irregex")))
                       (wrap-program file
                         `("GUILE_LOAD_PATH" ":" prefix
                           (,scm ,(string-join
                                   (map (lambda (input)
                                          (string-append
                                           (assoc-ref inputs input)
                                           "/share/guile/site/"
                                           version))
                                        guile-inputs)
                                   ":")))
                         `("GUILE_LOAD_COMPILED_PATH" ":" prefix
                           (,go ,(string-join
                                  (map (lambda (input)
                                         (string-append
                                          (assoc-ref inputs input)
                                          "/lib/guile/" version "/site-ccache"))
                                       guile-inputs)
                                  ":"))))))
                   (find-files bin)))))
            (delete 'strip))))           ; As the .go files aren't compatible
      (native-inputs
       (list pkg-config
             autoconf
             automake
             guile-gnutls

             ;; Guile libraries are needed here for cross-compilation.
             guile-3.0-latest
             guile-aws
             guile-json-4
             guile-gcrypt
             guix
             guile-fibers
             guile-knots
             guile-prometheus
             guile-safsaf
             guile-lib
             guile-lzlib
             guile-zstd
             guile-sqlite3))
      (inputs
       (list bash-minimal
             guile-3.0-latest))
      (propagated-inputs
       (list guile-aws
             guile-json-4
             guile-gcrypt
             guix
             guile-fibers
             guile-knots
             guile-prometheus
             guile-safsaf
             guile-lib
             guile-lzlib
             guile-zstd
             guile-sqlite3
             guile-gnutls))
      (home-page "https://codeberg.org/guix/nar-herder")
      (synopsis "Utility for managing and serving nars")
      (description
       "The Nar Herder is a utility for managing a collection of
nars (normalized archives, in the context of Guix) along with the
corresponding narinfo files which contain some signed metadata.

It can assist in serving a collection of nars, moving them between machines,
or mirroring an existing collection of nars.")
      (license license:agpl3+))))

(define-public gcab
  (package
    (name "gcab")
    (version "1.6")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://gnome/sources/gcab/"
                                  version "/gcab-" version ".tar.xz"))
              (sha256
               (base32
                "02sngv40zwadajsiav1paahyfgkccbh9s7r5ks82chbwawarc31g"))))
    (build-system meson-build-system)
    (native-inputs
     (list `(,glib "bin")               ; for glib-mkenums
           gobject-introspection
           intltool
           pkg-config
           vala))
    (inputs
     (list glib zlib))
    (arguments
     `(#:configure-flags
       ;; XXX This ‘documentation’ is for developers, and fails informatively:
       ;; Error in gtkdoc helper script: 'gtkdoc-mkhtml' failed with status 5
       (list "-Ddocs=false")))
    (home-page "https://wiki.gnome.org/msitools") ; no dedicated home page
    (synopsis "Microsoft Cabinet file manipulation library")
    (description
     "The libgcab library provides GObject functions to read, write, and modify
Microsoft cabinet (.@dfn{CAB}) files.")
    (license (list license:gpl2+        ; tests/testsuite.at
                   license:lgpl2.1+)))) ; the rest

(define-public msitools
  (package
    (name "msitools")
    (version "0.106")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://gnome/sources/msitools/" version
                           "/msitools-" version ".tar.xz"))
       (sha256
        (base32 "16v5b8pgm7g5f35ff4lr10m4j9a18x4yc44g3d7z3040rxwl5lqy"))))
    (build-system meson-build-system)
    (native-inputs (list bison
                         `(,glib "bin")
                         gobject-introspection
                         perl
                         pkg-config
                         vala))
    (inputs (list gcab glib libgsf libxml2
                  `(,util-linux "lib")))
    (home-page "https://wiki.gnome.org/msitools")
    (synopsis "Windows Installer file manipulation tool")
    (description
     "msitools is a collection of command-line tools to inspect, extract, build,
and sign Windows@tie{}Installer (.@dfn{MSI}) files.  It aims to be a solution
for packaging and deployment of cross-compiled Windows applications.")
    (license license:lgpl2.1+)))

(define-public libostree
  (package
    (name "libostree")
    (version "2025.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/ostreedev/ostree/releases/download/v"
             (version-major+minor version) "/libostree-" version ".tar.xz"))
       (sha256
        (base32 "0lc3y710wknwmx40ssi5h7ndmf30niz7x0grd4lf96nn9ws15hzj"))))
    (build-system gnu-build-system)
    (arguments
     '(#:phases
       (modify-phases %standard-phases
         (add-before 'check 'pre-check
           (lambda _
             ;; Don't try to use the non-existing '/var/tmp' as test
             ;; directory.
             (setenv "TEST_TMPDIR" (getenv "TMPDIR")))))
       ;; XXX: fails with:
       ;;     tap-driver.sh: missing test plan
       ;;     tap-driver.sh: internal error getting exit status
       ;;     tap-driver.sh: fatal: I/O or internal error
       #:tests? #f))
    (native-inputs
     (list attr ; for tests
           bison
           (list glib "bin") ; for 'glib-mkenums'
           gobject-introspection
           pkg-config
           libxslt))
    (inputs
     (list avahi
           docbook-xml
           docbook-xsl
           e2fsprogs
           fuse
           glib
           gpgme
           libarchive
           libsoup-minimal
           util-linux))
    (home-page "https://ostreedev.github.io/ostree/")
    (synopsis "Operating system and container binary deployment and upgrades")
    (description
     "@code{libostree} is both a shared library and suite of command line
tools that combines a \"git-like\" model for committing and downloading
bootable file system trees, along with a layer for deploying them and managing
the boot loader configuration.")
    (license license:lgpl2.0+)))

(define-public flatpak
  (package
    (name "flatpak")
    (version "1.18.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/flatpak/flatpak/releases/download/"
                           version "/flatpak-" version ".tar.xz"))
       (sha256
        (base32 "13dcqsjdq3qc8ci74pc04mn3f2vjavjkzhwfrckcdlj81jhag6dq"))
       (patches
        (search-patches "flatpak-fix-fonts-icons.patch"
                        "flatpak-fix-icon-validation.patch"
                        "flatpak-unset-gdk-pixbuf-for-sandbox.patch"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         "-Dsystem_helper=disabled"
         "-Dwayland_security_context=enabled"
         "-Dlocalstatedir=/var"
         (string-append "-Dsystem_bubblewrap="
                        (assoc-ref %build-inputs "bubblewrap")
                        "/bin/bwrap")
         (string-append "-Dsystem_dbus_proxy="
                        (assoc-ref %build-inputs "xdg-dbus-proxy")
                        "/bin/xdg-dbus-proxy"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-failing-tests
            (lambda _
              (substitute* "tests/meson.build"
                ;; The following tests fail with error message related to fusermount3
                ;; failing an unmount operation ("No such file or directory").
                ((".*http-utils.*") "")
                ((".*summaries.*") "")
                ((".*prune.*") ""))))
          (add-after 'unpack 'fix-tests
            (lambda* (#:key inputs #:allow-other-keys)
              (copy-recursively
               (search-input-directory inputs "lib/locale")
               "/tmp/locale")
              (for-each make-file-writable (find-files "/tmp"))
              (substitute* "tests/make-test-runtime.sh"
                (("cp `which.*") "echo guix\n")
                (("cp -r /usr/lib/locale/C\\.\\*")
                 (string-append "mkdir ${DIR}/usr/lib/locale/en_US; \
cp -r /tmp/locale/*/en_US.*")))
              (substitute* "tests/libtest.sh"
                (("/bin/kill") (which "kill"))
                (("/usr/bin/python3") (which "python3")))))
          (add-after 'unpack 'p11-kit-fix
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((p11-path (search-input-file inputs "/bin/p11-kit")))
                (substitute* "session-helper/flatpak-session-helper.c"
                  (("\"p11-kit\",")
                   (string-append "\"" p11-path "\","))
                  (("if \\(g_find_program_in_path \\(\"p11-kit\"\\)\\)")
                   (string-append "if (g_find_program_in_path (\""
                                  p11-path "\"))"))))))
          (add-after 'unpack 'fix-icon-validation
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (store (dirname out)))
                (substitute* "icon-validator/validate-icon.c"
                  (("@storeDir@") store)))))
          (add-before 'check 'pre-check
            (lambda _
              ;; Set $HOME to writable location for testcommon tests.
              (setenv "HOME" "/tmp")))
          (add-after 'install 'wrap-flatpak
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((flatpak (string-append #$output "/bin/flatpak"))
                    (glib-networking (assoc-ref inputs "glib-networking")))
                (wrap-program flatpak
                  ;; Prevent error:
                  ;; "No GSettings schemas are installed on the system"
                  `("GSETTINGS_SCHEMA_DIR" =
                    (,(string-append
                       #$(this-package-input "gsettings-desktop-schemas")
                       "/share/glib-2.0/schemas")))
                  ;; Allow GIO to find TLS backend.
                  `("GIO_EXTRA_MODULES" prefix
                    (,(string-append glib-networking "/lib/gio/modules"))))))))))
    (native-inputs
     (list bison
           dbus ; for dbus-daemon
           gettext-minimal
           `(,glib "bin") ; for glib-mkenums + gdbus-codegen
           gtk-doc/stable
           (libc-utf8-locales-for-target)
           gobject-introspection
           libcap
           pkg-config
           python
           python-pyparsing
           socat
           wayland ; wayland-scanner
           wayland-protocols
           which))
    (inputs
     (list appstream
           appstream-glib
           bash-minimal
           bubblewrap
           curl
           fuse
           gsettings-desktop-schemas
           gdk-pixbuf
           libcap
           libsoup
           libxml2
           p11-kit
           polkit
           util-linux
           wayland
           xdg-dbus-proxy
           zstd))
    (propagated-inputs (list glib-networking
                             gnupg
                             gsettings-desktop-schemas
                             ;; Required for flatpak-validate-icon SVG validation.
                             (librsvg-for-system)
                             ;; The following are listed in Requires or
                             ;; Requires.private of `flatpak.pc'.
                             curl
                             dconf
                             gpgme
                             json-glib
                             libarchive
                             libostree
                             libseccomp
                             libxau))
    (native-search-paths
     (list ;; Flatpak creates desktop files on its own.
           ;; If those desktop files contain DBusActivatable=true, the application
           ;; will be invoked by using dbus activation.  But dbus activation
           ;; doesn't use $PATH but rather does execve while the working directory
           ;; is "/".  That means, if the Exec entry contains just "flatpak",
           ;; that won't be ever found.
           ;; When flatpak creates desktop files, it uses a path from
           ;; $FLATPAK_BINARY if set.
           ;; See <https://codeberg.org/guix/guix/issues/438>.
           (search-path-specification
            (variable "FLATPAK_BINARY")
            (separator #f)
            (files '("bin/flatpak"))
            (file-type 'regular))))
    (home-page "https://flatpak.org")
    (synopsis "System for building, distributing, and running sandboxed desktop
applications")
    (description "Flatpak is a system for building, distributing, and running
sandboxed desktop applications on GNU/Linux.")
    (license license:lgpl2.1+)))

(define-public fpm
  (package
    (name "fpm")
    (version "1.16.0")
    (source (origin
              (method git-fetch)        ;for tests
              (uri (git-reference
                    (url "https://github.com/jordansissel/fpm")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0h4yw57y0p0x335767y058lbv46f6xjf3jvv49vxw5vfzzhqbl3c"))))
    (build-system ruby-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (add-after 'extract-gemspec 'patch-paths
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute* '("lib/fpm/util.rb"
                                  "spec/fpm/util_spec.rb"
                                  "spec/fpm/package/rpm_spec.rb")
                     (("\"/bin/sh\"")
                      (string-append "\"" (search-input-file inputs "bin/sh")
                                     "\"")))))
               (add-after 'extract-gemspec 'relax-requirements
                 (lambda _
                   (substitute* "fpm.gemspec"
                     (("\"clamp\", \"~> 1.0.0\"")
                      "\"clamp\", \">= 1.0.0\""))))
               (add-after 'extract-gemspec 'disable-problematic-tests
                 ;; Disable some tests which are failing (see:
                 ;; https://github.com/jordansissel/fpm/issues/2000).
                 (lambda _
                   ;; There are 4 'NoMethodError' test failures in the
                   ;; command_spec suite, for unknown reasons.
                   (delete-file "spec/fpm/command_spec.rb")
                   (substitute* "spec/fpm/package_spec.rb"
                     (("@oldtmp = ENV\\[\"TMP\"]" all)
                      "skip('fails with guix')"))
                   (substitute* "spec/fpm/package/cpan_spec.rb"
                     ;; This test is marked as expected to fail (pending) when
                     ;; TRAVIS_OS_NAME is set, but passes with Guix; skip it.
                     (("it \"should unpack tarball containing" all)
                      (string-append "x" all)))
                   (substitute* "spec/fpm/package/gem_spec.rb"
                     ;; This test fails for unknown reason; perhaps a patched
                     ;; shebang.
                     (("it 'should not change the shebang'" all)
                      (string-append "x" all)))))
               (replace 'check
                 (lambda* (#:key tests? #:allow-other-keys)
                   (when tests?
                     ;; Set TRAVIS_OS_NAME to skip tests known to cause
                     ;; problems in minimal environments.
                     (setenv "TRAVIS_OS_NAME" "GNU Guix")
                     (invoke "rspec")))))))
    (native-inputs
     (list dpkg
           libarchive
           node-lts
           perl-app-cpanminus
           python
           python-setuptools
           ruby-rspec
           squashfs-tools
           zstd))
    (inputs
     (list bash-minimal
           ruby-arr-pm
           ruby-backports
           ruby-cabin
           ruby-clamp
           ruby-pleaserun
           ruby-rexml
           ruby-stud))
    (home-page "https://github.com/jordansissel/fpm/")
    (synopsis "Package building and mangling tool")
    (description "@command{fpm} is a command to convert directories, RPMs,
Python eggs, Ruby gems, and more to RPMs, debs, Solaris packages and more.")
    (license license:expat)))

(define-public akku
  (package
    (name "akku")
    (version "1.1.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.com/akkuscm/akku.git")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256 (base32 "1pi18aamg1fd6f9ynfl7zx92052xzf0zwmhi2pwcwjs1kbah19f5"))))
    (build-system gnu-build-system)
    (arguments
     '(#:phases (modify-phases %standard-phases
                  (replace 'bootstrap
                    (lambda* (#:key outputs #:allow-other-keys)
                      (for-each patch-shebang
                                '("bootstrap"
                                  ".akku/env"))
                      (let* ((home "/tmp")
                             (datadir (string-append home "/.local/share/akku/")))
                        (mkdir-p datadir)
                        (invoke "touch" (string-append datadir "index.db"))
                        (setenv "HOME" home))
                      (invoke "./bootstrap")))
                  (add-after 'install 'wrap-executables
                    (lambda* (#:key outputs inputs #:allow-other-keys)
                      (let ((out (assoc-ref outputs "out"))
                            (curl (assoc-ref inputs "curl")))
                        (wrap-program (string-append out "/bin/akku")
                          `("LD_LIBRARY_PATH" ":" prefix
                            (,(string-append curl "/lib"))))))))))
    (native-inputs
     (list which autoconf automake pkg-config))
    (inputs
     (list bash-minimal guile-3.0 curl))
    (home-page "https://akkuscm.org/")
    (synopsis "Language package manager for Scheme")
    (description
     "Akku.scm is a project-based language package manager for R6RS and R7RS Scheme.
It is mainly meant for programmers who develop portable programs or libraries in Scheme,
but could potentially work for end-users of those programs.  It also has a translator
from R7RS, which allows most R7RS code to run on R6RS implementations.")
    (license license:gpl3+)))

(define-public asdf-vm
  (package
    (name "asdf-vm")
    (version "0.20.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/asdf-vm/asdf")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xkrsrdijxxi79m0kimm38lhjybyzn6ng3jdgvra21jm4wk4gbda"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/asdf-vm/asdf/cmd/asdf"
      #:unpack-path "github.com/asdf-vm/asdf"
      #:embed-files
      #~(list "bash_autocomplete"
              "powershell_autocomplete.ps1"
              "zsh_autocomplete")
      #:test-subdirs ;Test only those subdirs that don't include integration tests
      #~(list "../../internal/cli/set"
              "../../internal/completions"
              "../../internal/config"
              "../../internal/data"
              "../../internal/exec"
              "../../internal/execute"
              "../../internal/hook"
              "../../internal/paths"
              "../../internal/toolversions")))
    (native-inputs
     (list go-github-com-go-git-go-git-v5
           go-github-com-mgechev-revive
           go-github-com-otiai10-copy
           go-github-com-rogpeppe-go-internal
           go-github-com-stretchr-testify
           go-github-com-urfave-cli-v3
           go-golang-org-x-sys
           go-gopkg-in-ini-v1
           go-honnef-co-go-tools
           go-mvdan-cc-gofumpt))
    (home-page "https://asdf-vm.com")
    (synopsis "Multi language extendible version manager")
    (description
     "ASDF is a version manager for programming language runtimes and tools.
Versions can be defined and managed on a per-project basis.  It features a
plugin system that allows it to be extended to support further languages.  It
currently supports a many popular runtimes, such as Ruby, Node.js, Elixir, and
Erlang.")
    (license license:expat)))

(define-public modules
  (package
    (name "modules")
    (version "4.8.0")
    (source
      (origin
        (method url-fetch)
        (uri (string-append "mirror://sourceforge/modules/Modules/modules-"
                            version "/modules-" version ".tar.bz2"))
        (sha256 (base32 "1amz8qdqbvfdc8jv0j4720vywbz2gi7l3sr1lh37ilfbxy9lq9g9"))))
    (build-system gnu-build-system)
    (arguments
      `(#:configure-flags
        (list (string-append "--with-bin-search-path="
                             (assoc-ref %build-inputs "tcl") "/bin" ":"
                             (assoc-ref %build-inputs "procps") "/bin" ":"
                             (assoc-ref %build-inputs "less") "/bin" ":"
                             (assoc-ref %build-inputs "coreutils") "/bin")
              (string-append "--with-tcl=" (assoc-ref %build-inputs "tcl") "/lib")
              "--disable-compat-version")
        #:test-target "test"
        #:phases
        (modify-phases %standard-phases
          (add-before 'configure 'patch-add-modules
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((coreutils (assoc-ref inputs "coreutils")))
                (substitute* "script/add.modules.in"
                  (("/bin/(cat|cp|rm)" _ command)
                   (string-append coreutils "/bin/" command))
                  (("/bin/echo")
                   "echo")))))
          (add-before 'configure 'patch-scripts-for-python-3
            (lambda _
              ;; Patch the script for python-3.
              (substitute* "script/createmodule.py.in"
                (("pathkeys.sort\\(\\)") "pathkeys = sorted(pathkeys)")
                (("print\\(\"\\\\t\"\\*") "print(\"\\t\"*int")
                (("@PYTHON@") (which "python3")))))
          (add-before 'check 'patch-/bin/sh-and-nixbld-groups-in-tests
            (lambda _
              (use-modules (srfi srfi-1))
              (let* ((groups-file (string-append (getcwd) "/nixbld-groups"))
                     (groups-file-z (string-append groups-file "-z"))
                     (nixbld-groups
                       (fold
                         (lambda (id prev)
                           (catch #t
                             (lambda () (cons (group:name (getgrnam id)) prev))
                             (lambda _ prev)))
                         '()
                         (vector->list (getgroups)))))
                ;; Simulate "id -G -n" command output.
                (call-with-output-file groups-file
                  (lambda (port)
                    (display (string-join nixbld-groups " ") port)
                    (display #\newline port)))
                ;; Simulate "id -G -n -z" command output.
                (call-with-output-file groups-file-z
                  (lambda (port)
                    (for-each
                      (lambda (group-name)
                        (display group-name port)
                        (display #\null port))
                      nixbld-groups)))
                ;; Generate "modulecmd-test.tcl" before running "make test".
                (invoke "make" "modulecmd-test.tcl")
                ;; Substitute shell.
                (substitute*
                  '("modulecmd-test.tcl"
                    "modulecmd.tcl"
                    "testsuite/modules.70-maint/380-edit.exp"
                    "compat/init/filter")
                  (("/bin/sh") (which "sh")))
                ;; Skip tests that use supplementary groups.
                (for-each
                  delete-file
                  '("testsuite/modules.20-locate/112-hide-user-group.exp"
                    "testsuite/modules.20-locate/117-forbid-user-group.exp"
                    "testsuite/modules.20-locate/119-hide-cascading.exp"
                    "testsuite/modules.50-cmds/140-system.exp"
                    "testsuite/modules.50-cmds/287-info-usergroups.exp"
                    "testsuite/modules.50-cmds/440-module-tag.exp"
                    "testsuite/modules.70-maint/220-config.exp"))
                (for-each
                  (lambda (file)
                    (substitute* file
                      (("/bin/sh") (which "bash"))
                      ;; For some reason "kvm" group cannot be resolved for
                      ;; "nixbld" user. We replace "id ..." commands with
                      ;; "cat ..." that simulates them.
                      (("exec id -G -n -z") (string-append "exec cat " groups-file-z))
                      (("exec id -G -n") (string-append "exec cat " groups-file))))
                  '("testsuite/modules.00-init/005-init_ts.exp"
                    "testsuite/install.00-init/005-init_ts.exp"
                    "modulecmd-test.tcl"))))))))
    (native-inputs
      (list dejagnu autoconf which))
    (inputs
      (list tcl less procps coreutils python-3))
    (home-page "https://modules.sourceforge.net/")
    (synopsis "Shell environment variables and aliases management")
    (description "Modules simplify shell initialization and let users
modify their environment during the session with modulefiles.  Modules are
used on high-performance clusters to dynamically add and remove paths
to specific versions of applications.")
    (license license:gpl2+)))

(define-public gnome-packagekit
  (package
    (name "gnome-packagekit")
    (version "43.0")
    (source (origin
              (method url-fetch)
              (uri
               (string-append "mirror://gnome/sources/" name "/"
                              (version-major version) "/"
                              name "-" version ".tar.xz"))
              (sha256
               (base32
                "15giqmk8w375kkyzmwzfc9xnyafqzp86ncbh5zmb48x9aak5b96d"))))
    (build-system meson-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-Dsystemd=false")
           #:phases
           #~(modify-phases %standard-phases
               (add-before 'check 'start-xorg-server
                 (lambda _
                    (system "Xvfb :1 &")
                    (setenv "DISPLAY" ":1")))
               (add-before 'install 'setenv
                 (lambda _
                   ;; Prevent gtk-update-icon-cache, glib-compile-schemas,
                   ;; update-desktop-database (since we are doing it ourselves with
                   ;; glib-or-gtk phases).
                   (setenv "DESTDIR" "/"))))
           #:glib-or-gtk? #t))
    (native-inputs
     (list gettext-minimal pkg-config (list glib "bin") xorg-server-for-tests))
    (inputs
     (list glib gtk+ packagekit))
    (synopsis "GNOME frontend for PackageKit")
    (description "This package provides a PackageKit frontend for GNOME.
PackageKit is a common unified interface for package managers.")
    (home-page "https://gitlab.gnome.org/GNOME/gnome-packagekit")
    (license license:gpl2+)))
