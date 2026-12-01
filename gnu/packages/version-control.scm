;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2013 Nikita Karetnikov <nikita@karetnikov.org>
;;; Copyright © 2013 Cyril Roelandt <tipecaml@gmail.com>
;;; Copyright © 2013-2022, 2024-2026 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2013, 2014 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2015, 2016 Mathieu Lirzin <mthl@gnu.org>
;;; Copyright © 2014, 2015, 2016 Mark H Weaver <mhw@netris.org>
;;; Copyright © 2014, 2016, 2019, 2021 Eric Bavier <bavier@posteo.net>
;;; Copyright © 2015-2026 Flashner <efraim@flashner.co.il>
;;; Copyright © 2015, 2018, 2020, 2021, 2022 Kyle Meyer <kyle@kyleam.com>
;;; Copyright © 2015, 2017, 2018, 2020 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2016, 2017 Leo Famulari <leo@famulari.name>
;;; Copyright © 2016, 2017, 2018 Nikita <nikita@n0.is>
;;; Copyright © 2017–2022 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2017 Vasile Dumitrascu <va511e@yahoo.com>
;;; Copyright © 2017 Clément Lassieur <clement@lassieur.org>
;;; Copyright © 2017, 2020 EuAndreh <eu@euandre.org>
;;; Copyright © 2017, 2018, 2020, 2022 Marius Bakke <marius@gnu.org>
;;; Copyright © 2017 Stefan Reichör <stefan@xsteve.at>
;;; Copyright © 2017, 2020, 2024 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2018 Sou Bunnbu <iyzsong@member.fsf.org>
;;; Copyright © 2018 Christopher Baines <mail@cbaines.net>
;;; Copyright © 2018 Timothy Sample <samplet@ngyro.com>
;;; Copyright © 2018, 2025 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2019 Jovany Leandro G.C <bit4bit@riseup.net>
;;; Copyright © 2019 Kei Kebreau <kkebreau@posteo.net>
;;; Copyright © 2019, 2020 Alex Griffin <a@ajgrf.com>
;;; Copyright © 2020 Roel Janssen <roel@gnu.org>
;;; Copyright © 2020, 2021 Brice Waegeneire <brice@waegenei.re>
;;; Copyright © 2020 John D. Boy <jboy@bius.moe>
;;; Copyright © 2020, 2023, 2024 Janneke Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2020, 2021, 2022, 2023 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2020 Tanguy Le Carrour <tanguy@bioneland.org>
;;; Copyright © 2020, 2021, 2022 Michael Rohleder <mike@rohleder.de>
;;; Copyright © 2021 Greg Hogan <code@greghogan.com>
;;; Copyright © 2021-2024, 2026 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2021 Chris Marusich <cmmarusich@gmail.com>
;;; Copyright © 2021 Léo Le Bouter <lle-bout@zaclys.net>
;;; Copyright © 2021 LibreMiami <packaging-guix@libremiami.org>
;;; Copyright © 2021 Xinglu Chen <public@yoctocell.xyz>
;;; Copyright © 2021 François J. <francois-oss@avalenn.eu>
;;; Copyright © 2021 Julien Lepiller <julien@lepiller.eu>
;;; Copyright © 2021 Guillaume Le Vaillant <glv@posteo.net>
;;; Copyright © 2021, 2024 jgart <jgart@dismail.de>
;;; Copyright © 2021 Foo Chuan Wei <chuanwei.foo@hotmail.com>
;;; Copyright © 2022 Jai Vetrivelan <jaivetrivelan@gmail.com>
;;; Copyright © 2022 Maxime Devos <maximedevos@telenet.be>
;;; Copyright © 2022 Dhruvin Gandhi <contact@dhruvin.dev>
;;; Copyright © 2015, 2022 David Thompson <davet@gnu.org>
;;; Copyright © 2023, 2025 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2023 Bruno Victal <mirai@makinata.eu>
;;; Copyright © 2023 Kjartan Oli Agustsson <kjartanoli@disroot.org>
;;; Copyright © 2023 Steve George <steve@futurile.net>
;;; Copyright © 2023 Josselin Poiret <dev@jpoiret.xyz>
;;; Copyright © 2024 Hilton Chain <hako@ultrarare.space>
;;; Copyright © 2023, 2024, 2026 Zheng Junjie <z572@z572.online>
;;; Copyright © 2023 Ryan Desfosses <rdesfo@sdf.org>
;;; Copyright © 2024 Suhail Singh <suhail@bayesians.ca>
;;; Copyright © 2024 Simon Tournier <zimon.toutoune@gmail.com>
;;; Copyright © 2024 Javier Olaechea <pirata@gmail.com>
;;; Copyright © 2024-2026 Ashish SHUKLA <ashish.is@lostca.se>
;;; Copyright © 2024 Wilko Meyer <w@wmeyer.eu>
;;; Copyright © 2024 Herman Rimm <herman@rimm.ee>
;;; Copyright © 2024, 2026 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2025 Artyom V. Poptsov <poptsov.artyom@gmail.com>
;;; Copyright © 2025 Dariqq <dariqq@posteo.net>
;;; Copyright © 2025 Tomas Volf <~@wolfsden.cz>
;;; Copyright © 2025 Matthew Elwin <elwin@northwestern.edu>
;;; Copyright © 2025 Roman Scherer <roman@burningswell.com>
;;; Copyright © 2026 Anderson Torres <anderson.torres.8519@gmail.com>
;;; Copyright © 2026 Ingar <ingar@onionmail.info>
;;; Copyright © 2026 Nguyễn Gia Phong <cnx@loang.net>
;;; Copyright © 2026 Luca Kredel <luca.kredel@web.de>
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

(define-module (gnu packages version-control)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix utils)
  #:use-module (guix packages)
  #:use-module (guix deprecation)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix fossil-download)
  #:use-module (guix git-download)
  #:use-module (guix hg-download)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system emacs)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system go)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system perl)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system qt)
  #:use-module (guix build-system trivial)
  #:use-module (gnu packages apr)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages bootloaders)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages check)
  #:use-module (gnu packages crypto)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages docbook)
  #:use-module (gnu packages file)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gawk)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages golang-build)
  #:use-module (gnu packages golang-check)
  #:use-module (gnu packages golang-compression)
  #:use-module (gnu packages golang-crypto)
  #:use-module (gnu packages golang-vcs)
  #:use-module (gnu packages golang-web)
  #:use-module (gnu packages golang-xyz)
  #:use-module (gnu packages groff)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages guile-xyz)
  #:use-module (gnu packages image)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu packages less)
  #:use-module (gnu packages libbsd)
  #:use-module (gnu packages libevent)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages mail)
  #:use-module (gnu packages man)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages ssh)
  #:use-module (gnu packages web)
  #:use-module (gnu packages patchutils)
  #:use-module (gnu packages pcre)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages perl-check)
  #:use-module (gnu packages php)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages prometheus)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages rsync)
  #:use-module (gnu packages ruby-xyz)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages text-editors)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages sdl)
  #:use-module (gnu packages ssh)
  #:use-module (gnu packages swig)
  #:use-module (gnu packages sync)
  #:use-module (gnu packages tcl)
  #:use-module (gnu packages textutils)
  #:use-module (gnu packages time)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages tor)
  #:use-module (gnu packages)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (make-gitolite))

(define-public breezy
  (package
    (name "breezy")
    (version "3.3.22")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/breezy-team/breezy")
              (commit (string-append "brz-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05xrwn8i8djrd2n9bwcas0y3sy51im8klw1w8ykvg3qhcnl4qlcg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:modules
      '(((guix build cargo-build-system) #:prefix cargo:)
        (guix build pyproject-build-system)
        (guix build utils))
      #:imported-modules
      `(,@%cargo-build-system-modules
        ,@%pyproject-build-system-modules)
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'prepare-cargo-build-system
            (lambda args
              (for-each
               (lambda (phase)
                 (format #t "Running cargo phase: ~a~%" phase)
                 (apply (assoc-ref cargo:%standard-phases phase)
                        #:cargo-target #$(cargo-triplet)
                        args))
               '(unpack-rust-crates
                 configure
                 check-for-pregenerated-files
                 patch-cargo-checksums))))
          (add-after 'unpack 'patch-test-shebangs
            (lambda _
              (substitute* (append (find-files "breezy/bzr/tests")
                                   (find-files "breezy/tests"))
                (("#!/bin/sh")
                 (format #f "#!~a" (which "sh"))))))
          (add-after 'build 'build-man
            (lambda _
              (invoke "python3" "tools/generate_docs.py" "man")))
          (add-after 'install 'install-man
            (lambda _
              (let ((man1 (string-append #$output "/share/man/man1")))
                (install-file "brz.1" man1)
                (install-file "breezy/git/git-remote-bzr.1" man1))))
          (add-after 'install 'install-completion
              (lambda* (#:key outputs #:allow-other-keys)
                (let* ((bash (string-append #$output
                                            "/share/bash-completion/completions")))
                  (install-file "contrib/bash/brz" bash))))
          (add-after 'install-man 'bzr-compat
            (lambda _
              (let ((bin  (string-append #$output "/bin"))
                    (man1 (string-append #$output "/share/man/man1")))
                (symlink (in-vicinity bin "brz")
                         (in-vicinity bin "bzr"))
                (call-with-output-file (string-append man1 "/bzr.1")
                  (lambda (port)
                    (format port ".so man1/brz.1"))))))
          ;; tests: passed 33237 tests, 4393 tests skipped
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "BZR_EDITOR" "nano")
                (invoke "brz" "selftest" "--verbose" "--parallel=fork"
                        ;; This test hangs
                        "-x" "breezy.tests.blackbox.test_serve"
                        ;; No GnuPG key results for pattern: bazaar@example.com
                        "-x" "breezy.tests.test_gpg"
                        ;; compgen: command not found
                        "-x" "bash_completion"
                        ;; No such file or directory: '/etc/mtab'
                        "-x" "breezy.tests.blackbox.test_diff.TestExternalDiff.test_external_diff"
                        ;; Value "/etc/ssl/certs/ca-certificates.crt" is not valid for "ssl.ca_certs"
                        "-x" "breezy.tests.test_https_urllib.CaCertsConfigTests.test_default_exists"
                        ;; Unknown Failure
                        "-x" "breezy.tests.test_plugins.TestLoadPluginAt.test_compiled_loaded"
                        "-x" "breezy.tests.test_plugins.TestPlugins.test_plugin_get_path_pyc_only"
                        "-x" "breezy.tests.test_selftest.TestActuallyStartBzrSubprocess.test_start_and_stop_bzr_subprocess_send_signal"
                        ;; AttributeError: module 'paramiko' has no attribute 'DSSKey'
                        "-x" "breezy.tests.test_transport.TestSSHConnections.test_bzr_connect_to_bzr_ssh"
                        ;; Network access is required
                        "-x" "breezy.git.tests.test_server.TestPlainFetch.test_fetch_from_native_git"
                        "-x" "breezy.git.tests.test_server.TestPlainFetch.test_fetch_from_non_git"
                        "-x" "breezy.git.tests.test_server.TestPlainFetch.test_fetch_nothin")))))))
    (native-inputs
     (append
      (list gettext-minimal
            python-cython
            python-setuptools
            python-setuptools-gettext
            python-setuptools-rust
            python-tomli
            rust
            `(,rust "cargo")
            ;; tests
            nano
            python-testtools
            python-packaging
            python-subunit)
      (or (and=> (%current-target-system)
                 (compose list make-rust-sysroot))
          '())))
    (inputs (cons* python-catalogus
                   python-configobj
                   python-dulwich
                   python-fastbencode
                   python-merge3
                   python-patiencediff
                   python-pyyaml
                   python-urllib3
                   python-vcsgraph
                   ;; [optional]
                   python-fastimport
                   python-gpg
                   python-launchpadlib
                   python-paramiko
                   python-pygithub
                   python-subunit

                   (cargo-inputs 'breezy)))
    (home-page "https://www.breezy-vcs.org/")
    (synopsis "Decentralized revision control system")
    (description
     "Breezy (@command{brz}) is a decentralized revision control system.  By
default, Breezy provides support for both the
@uref{https://bazaar.canonical.com/, Bazaar} and @uref{https://www.git-scm.com,
Git} file formats.  Breezy is backwards compatible with Bazaar's disk format
and protocols.  One of the key differences with Bazaar is that Breezy runs on
Python 3.3 and later, rather than on Python 2.")
    (license license:gpl2+)))

(define-public python-vcsgraph
  (package
    (name "python-vcsgraph")
    (version "0.3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/breezy-team/vcsgraph")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15hxlvvz2s21rpgk6nvlhzv9lb8glicjfsgx5vvcaqrh2y0qdr05"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules (append %cargo-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
      #:test-flags #~(list "--pyargs" "vcsgraph")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'prepare-cargo-build-system
            (lambda args
              (for-each (lambda (phase)
                          (format #t "Running cargo phase: ~a~%" phase)
                          (apply (assoc-ref cargo:%standard-phases phase)
                                 #:cargo-target #$(cargo-triplet)
                                 args))
                        '(prepare-rust-crates
                          unpack-rust-crates
                          configure
                          check-for-pregenerated-files
                          patch-cargo-checksums))))
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "vcsgraph"))))))
    (native-inputs
     (append (list python-pytest
                   python-setuptools
                   python-setuptools-rust
                   rust
                   (list rust "cargo"))
             (or (and=> (%current-target-system)
                        (compose list make-rust-sysroot))
                 '())))
    (inputs (cargo-inputs 'python-vcsgraph))
    (home-page "https://github.com/breezy-team/vcsgraph")
    (synopsis "Graph algorithms for version control systems")
    (description
     "This package provides a Python library providing graph algorithms
optimized for version control systems.")
    (license license:gpl2+)))

(define-public gagit
  (package
    (name "gagit")
    (version "5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://anongit.gentoo.org/git/proj/gagit.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hyz655wnh7kxs1b4hm0hwyn90vdpzc73b9hcrxsg703xybsp1as"))))
    (build-system meson-build-system)
    (native-inputs (list git-minimal/pinned))
    (home-page "https://codeberg.org/gentoo/gagit")
    (synopsis "AGit workflow tool")
    (description
     "GAGit is yet another AGit workflow tool, with the following goals.
@itemize
@item Automatically figure out the correct remote and target branch,
accounting for different setups.
@item Use the editor to provide the initial pull request description,
respecting the pull request template.
@item Set upstream for the branch to make PR updates easy.
@end itemize")
    (license license:gpl2+)))

(define git-cross-configure-flags
  #~(list "ac_cv_fread_reads_directories=yes"
          "ac_cv_snprintf_returns_bogus=no"
          "ac_cv_iconv_omits_bom=no"))

;; The size of the closure of 'git-minimal' is two thirds that of 'git'.
;; Its test suite runs slightly faster and most importantly it doesn't
;; depend on packages that are expensive to build such as Subversion.
(define-public git-minimal/pinned
  (package
    (name "git-minimal")
    (version "2.55.0")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://kernel.org/software/scm/git/git-"
                                  version ".tar.xz"))
              (sha256
               (base32
                "0mska0bwrshipx02l3wj4w3nhvrfj7k9b1k8sh3y0a47vh2dnzs5"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:modules `((srfi srfi-1)
                  (srfi srfi-26)
                  (ice-9 format)
                  (ice-9 textual-ports)
                  ((guix build gnu-build-system) #:prefix gnu:)
                  ,@%default-gnu-modules)
      ;; Make sure the full bash does not end up in the final closure.
      #:disallowed-references (list (this-package-native-input "bash")
                                    (this-package-native-input "perl"))
      #:test-target "test"
      #:configure-flags
      #~(cons "--with-gitconfig=/etc/gitconfig"
          #$(if (%current-target-system) git-cross-configure-flags #~(list)))
      #:make-flags
      #~(list "V=1"                     ;more verbose compilation
              "NO_RUST=1"               ;enabled by default since 2.55
              (string-append "SHELL_PATH="
                             #+(this-package-native-input "bash-minimal")
                             "/bin/sh")

              ;; Tests require a bash with completion support.
              (string-append "TEST_SHELL_PATH="
                             #+(this-package-native-input "bash")
                             "/bin/bash")

              ;; By default 'make install' creates hard links for
              ;; things in 'libexec/git-core', which leads to huge
              ;; nars; see <https://bugs.gnu.org/21949>.
              "NO_INSTALL_HARDLINKS=indeed")
      #:phases
      #~(modify-phases %standard-phases
          #$@(if (%current-target-system)
                 ;; The git build system assumes build == host
                 #~((add-after 'unpack  'use-host-uname_S
                      (lambda _
                        (substitute* "config.mak.uname"
                          (("uname_S := .*" all)
                           (if #$(target-hurd?)
                               "uname_S := GNU\n"
                               all))))))
                 ;; We do not have a full bash when cross-compiling.
                 #~((add-after 'unpack 'modify-PATH
                      (lambda* (#:key inputs #:allow-other-keys)
                        (let ((path (string-split (getenv "PATH") #\:))
                              (bash-full #$(this-package-native-input "bash")))
                          ;; Drop the test bash from PATH so that (which "sh")
                          ;; and similar does the right thing.
                          (setenv "PATH"
                                  (string-join
                                   (remove (cut string-prefix? bash-full <>)
                                           path)
                                   ":")))))))
          #$@(if (system-hurd?)
                 #~((add-after 'unpack 'delete-tests/hurd
                      (lambda _
                        (delete-file "t/t0052-simple-ipc.sh")
                        (delete-file "t/t5562-http-backend-content-length.sh")
                        (delete-file "t/t9902-completion.sh"))))
                 #~())
          ;; Add cross curl-config script to PATH when cross-compiling.
          #$@(if (%current-target-system)
                 #~((add-before 'configure 'add-cross-curl-config
                      (lambda* (#:key inputs #:allow-other-keys)
                        (setenv "PATH"
                                (string-append
                                 (dirname (search-input-file
                                           inputs "bin/curl-config"))
                                 ":" (getenv "PATH"))))))
                 #~())
          (add-after 'unpack 'patch-commands
            (lambda* (#:key inputs #:allow-other-keys)
              (define (prepend-string-to-file text file)
                "Prepend TEXT to FILE."
                (let ((content (call-with-input-file file
                                 (cut get-string-all <>))))
                  (call-with-output-file file
                    (lambda (port)
                      (display text port)
                      (display content port)))))

              (define PATH-variable-definition
                (format #f "PATH=~{~a~^:~}${PATH:+:}$PATH~%~%"
                        (map (compose dirname (cut search-input-file inputs <>))
                             '("bin/basename"
                               "bin/sed"))))

              ;; Ensure that coreutils (for basename) and sed are on PATH
              ;; for any script that sources the 'git-sh-setup.sh' file.
              (prepend-string-to-file PATH-variable-definition
                                      "git-sh-setup.sh")

              ;; Avoid depending on util-linux; it's only used to detect
              ;; whether the system is MinGW, which we can detect at build
              ;; time.
              (substitute* "git-sh-setup.sh"
                (("\\$\\(uname -s)")
                 (if #$(target-mingw?)
                     "MINGW"
                     "GNU")))           ;matched against '*'

              ;; git-submodule sources 'git-sh-setup.sh', but not before
              ;; invoking the basename and sed commands... patch them to their
              ;; absolute location.
              (substitute* "git-submodule.sh"
                (("\\$\\(basename")
                 (string-append "$(" (search-input-file inputs "bin/basename")))
                (("sed -e")
                 (string-append (search-input-file inputs "bin/sed") " -e")))

              ;; git-send-email invokes the editor via 'sh'; patch it.
              (substitute* "git-send-email.perl"
                (("'sh'")
                 (format #f "'~a'" (search-input-file inputs "bin/sh"))))))
          (add-after 'configure 'patch-makefiles
            (lambda _
              (substitute* "Makefile"
                (("/usr/bin/perl") (which "perl")))))
          (add-after 'configure 'add-PM.stamp
            (lambda _
              ;; Add the "PM.stamp" to avoid "no rule to make target".
              (call-with-output-file "perl/PM.stamp" (const #t))))
          (add-before 'check 'patch-tests
            (lambda _
              (let ((store-directory (%store-directory)))
                ;; These files contain some funny bytes that Guile is unable
                ;; to decode for shebang patching. Just delete them.
                (for-each delete-file '("t/t4201-shortlog.sh"
                                        "t/t7813-grep-icase-iso.sh"))
                ;; Many tests contain inline shell scripts (hooks etc).
                (substitute* (find-files "t" "\\.sh$")
                  (("#!/bin/sh") (string-append "#!" (which "sh"))))
                ;; Un-do shebang patching here to prevent checksum mismatch.
                (substitute* '("t/t4034/perl/pre" "t/t4034/perl/post")
                  (("^#!.*/bin/perl") "#!/usr/bin/perl"))
                (substitute* "t/t5003-archive-zip.sh"
                  (("cp /bin/sh") (string-append "cp " (which "sh"))))
                (substitute* "t/t6030-bisect-porcelain.sh"
                  (("\"/bin/sh\"") (string-append "\"" (which "sh") "\"")))
                ;; FIXME: This test runs `git commit` with a bogus EDITOR
                ;; and empty commit message, but does not fail the way it's
                ;; expected to. The test passes when invoked interactively.
                (substitute* "t/t7508-status.sh"
                  (("\tcommit_template_commented") "\ttrue"))
                ;; More checksum mismatches due to odd shebangs.
                (substitute* "t/t9100-git-svn-basic.sh"
                  (((string-append "\"#!" store-directory ".*/bin/sh"))
                   "\"#!/bin/sh") )
                (substitute* "t/t9300-fast-import.sh"
                  (((string-append "\t#!" store-directory ".*/bin/sh"))
                   "\t#!/bin/sh")
                  (((string-append "'#!" store-directory ".*/bin/sh"))
                   "'#!/bin/sh"))
                ;; FIXME: Some hooks fail with "basename: command not found".
                ;; See 't/trash directory.t9164.../svn-hook.log'.
                (delete-file "t/t9164-git-svn-dcommit-concurrent.sh")

                ;; XXX: These tests fail intermittently for unknown reasons:
                ;; <https://bugs.gnu.org/29546>.
                (for-each delete-file
                          '("t/t9128-git-svn-cmd-branch.sh"
                            "t/t9167-git-svn-cmd-branch-subproject.sh"
                            "t/t9141-git-svn-multiple-branches.sh"))

                #$@(if (version>=? (package-version this-package)
                                   "2.48.0")
                       ;; Purge the purged tests in meson.build
                       #~((substitute
                           "t/meson.build"
                           (list (cons "^(.+')(t[^']+[.]sh)('.*)$"
                                       (lambda (line matches)
                                         (let* ((match-offset (vector-ref (car matches) 3))
                                                (test-file (string-append "t/"
                                                                          (substring line
                                                                                     (car match-offset)
                                                                                     (cdr match-offset)))))
                                           (if (file-exists? test-file)
                                               line
                                               "")))))))
                       #~()))))
          (add-after 'install 'install-shell-completion
            (lambda _
              (let ((bash (string-append #$output "/etc/bash_completion.d")))
                ;; TODO: Install the tcsh completions in the right place.
                (for-each mkdir-p (list bash))
                (copy-file "contrib/completion/git-completion.bash"
                           (string-append bash "/git"))
                (copy-file "contrib/completion/git-prompt.sh"
                           (string-append #$output "/bin/git-prompt")))))
          (add-after 'install 'remove-unusable-perl-commands
            (lambda _
              (let ((bin     (string-append #$output "/bin"))
                    (libexec (string-append #$output "/libexec")))
                (for-each (lambda (file)
                            (delete-file (string-append libexec
                                                        "/git-core/" file)))
                          '("git-svn" "git-cvsimport" "git-archimport"
                            "git-cvsserver" "git-request-pull"

                            ;; git-add--interactive was removed in Git 2.40 but
                            ;; this phase is inherited by older versions.
                            #$@(if (version>=? (package-version this-package)
                                               "2.40.1")
                                   #~()
                                   #~("git-add--interactive"))

                            "git-cvsexportcommit"
                            "git-instaweb" "git-send-email"))
                (delete-file (string-append bin "/git-cvsserver"))

                ;; These templates typically depend on Perl.  Remove them.
                (delete-file-recursively
                 (string-append #$output "/share/git-core/templates/hooks"))

                ;; Gitweb depends on Perl as well.
                (delete-file-recursively
                 (string-append #$output "/share/gitweb")))))
          (add-after 'install 'restore-sample-hooks-shebang
            (lambda _
              (let* ((dir (string-append #$output
                                         "/share/git-core/templates/hooks")))
                (for-each (lambda (file)
                            (format #t "restoring shebang on `~a'~%" file)
                            (substitute* file
                              (("^#!.*/bin/sh") "#!/bin/sh")))
                          (find-files dir ".*"))))))))
    (native-inputs
     ;; Add bash-minimal explicitly to ensure it comes before bash-for-tests,
     ;; see <https://bugs.gnu.org/39513>.
     (list bash-minimal
           bash
           gettext-minimal
           perl))
    (inputs
     (list bash-minimal
           coreutils-minimal
           curl-minimal                 ;for HTTP(S) access
           expat                        ;for 'git push' over HTTP(S)
           openssl
           perl
           sed
           zlib))
    (native-search-paths
     ;; For HTTPS access, Git needs a single-file certificate bundle, specified
     ;; with $GIT_SSL_CAINFO.
     (list (search-path-specification
            (variable "GIT_SSL_CAINFO")
            (file-type 'regular)
            (separator #f)              ;single entry
            (files '("etc/ssl/certs/ca-certificates.crt")))
           (search-path-specification
            (variable "GIT_EXEC_PATH")
            (separator #f)              ;single entry
            (files '("libexec/git-core")))))
    (synopsis "Distributed version control system")
    (description
     "Git is a free distributed version control system designed to handle
everything from small to very large projects with speed and efficiency.")
    (properties '((hidden? . #t)        ;pinned variant for Graphene/GTK+
                  (lint-hidden-cpe-vendors . ("jenkins"))
                  (upstream-name . "git")))
    (license license:gpl2)
    (home-page "https://git-scm.com/")))

(define-public git-minimal
  (package
    (inherit git-minimal/pinned)
    (properties (alist-delete 'hidden?
                              (package-properties git-minimal/pinned)))))

(define-public git
  (package/inherit git-minimal
    (name "git")
    (outputs '("out"                    ;the core
               "send-email"             ;for git-send-email
               "svn"                    ;git-svn
               "credential-netrc"       ;git-credential-netrc
               "credential-libsecret"   ;git-credential-libsecret
               "subtree"                ;git-subtree
               "gui"))                  ;gitk, git gui
    (arguments
     (substitute-keyword-arguments arguments
       ((#:disallowed-references disallowed-refs ''())
        (list (this-package-native-input "bash")))
       ((#:make-flags flags #~'())
        #~(cons "USE_LIBPCRE2=yes" #$flags))
       ((#:configure-flags flags #~'())
        ;; The explicit --with-tcltk forces the build system to hardcode the
        ;; absolute file name to 'wish'.
        #~(cons (string-append "--with-tcltk="
                               (search-input-file %build-inputs
                                                  "bin/wish8.6"))
                #$flags))
       ((#:phases phases '%standard-phases)
        #~(modify-phases #$phases
            (delete 'remove-unusable-perl-commands)
            (replace 'patch-makefiles
              (lambda _
                (substitute* (find-files "." "Makefile")
                  (("/bin/sh") (which "sh"))
                  (("/usr/bin/perl") (which "perl"))
                  (("/usr/bin/python") (which "python3")))))
            (add-after 'build 'build-subtree
              (lambda* (#:key native-inputs inputs #:allow-other-keys)
                (invoke "make" "-C" "Documentation" "asciidoc.conf")
                (with-directory-excursion "contrib/subtree"
                  (invoke "make")
                  (invoke "make" "install")
                  (invoke "make" "install-doc")
                  (substitute* "git-subtree"
                    (("/bin/sh") (which "sh"))))))
            (add-after 'install 'install-doc
              (lambda* (#:key parallel-build? #:allow-other-keys)
                (define job-count (if parallel-build?
                                      (number->string (parallel-job-count))
                                      "1"))
                (invoke "make" "-C" "Documentation"
                        "install-info" "install-man"
                        "-j" job-count
                        ;; The Makefile refer to 'docbook2x-texi', but our
                        ;; binary is named 'docbook2texi'.
                        "DOCBOOK2X_TEXI=docbook2texi" "PERL_PATH=perl")))
            (add-after 'install 'install-credential-netrc
              (lambda _
                (install-file
                 "contrib/credential/netrc/git-credential-netrc.perl"
                 (string-append #$output:credential-netrc "/bin"))
                (rename-file (string-append #$output:credential-netrc
                                            "/bin/git-credential-netrc.perl")
                             (string-append #$output:credential-netrc
                                            "/bin/git-credential-netrc"))
                ;; Previously, Git.pm was automatically found by netrc.
                ;; Perl 5.26 changed how it locates modules so that @INC no
                ;; longer includes the current working directory (the Perl
                ;; community calls this "dotless @INC").
                (wrap-program (string-append #$output:credential-netrc
                                             "/bin/git-credential-netrc")
                  `("PERL5LIB" ":" prefix
                    (,(string-append #$output "/share/perl5"))))))
            (add-after 'install 'install-credential-libsecret
              (lambda _
                (with-directory-excursion "contrib/credential/libsecret"
                  ((assoc-ref gnu:%standard-phases 'build))
                  (install-file "git-credential-libsecret"
                                (string-append #$output:credential-libsecret
                                               "/bin")))))
            (add-after 'install 'install-subtree
              (lambda _
                (install-file "contrib/subtree/git-subtree"
                              (string-append #$output:subtree "/bin"))
                (install-file "contrib/subtree/git-subtree.1"
                              (string-append #$output:subtree
                                             "/share/man/man1"))))
            (add-after 'install 'split
              (lambda* (#:key inputs #:allow-other-keys)
                ;; Split the binaries to the various outputs.
                (let* ((out      #$output)
                       (se       #$output:send-email)
                       (svn      #$output:svn)
                       (gui      #$output:gui)
                       (gitk     (string-append out "/bin/gitk"))
                       (gitk*    (string-append gui "/bin/gitk"))
                       (git-gui  (string-append
                                  out "/libexec/git-core/git-gui"))
                       (git-gui* (string-append
                                  gui "/libexec/git-core/git-gui"))
                       (git-cit  (string-append
                                  out "/libexec/git-core/git-citool"))
                       (git-cit* (string-append
                                  gui "/libexec/git-core/git-citool"))
                       (git-se   (string-append
                                  out "/libexec/git-core/git-send-email"))
                       (git-se*  (string-append
                                  se  "/libexec/git-core/git-send-email"))
                       (git-svn  (string-append
                                  out "/libexec/git-core/git-svn"))
                       (git-svn* (string-append
                                  svn "/libexec/git-core/git-svn"))
                       (git-sm   (string-append
                                  out "/libexec/git-core/git-submodule")))
                  (mkdir-p (string-append gui "/bin"))
                  (mkdir-p (string-append gui "/libexec/git-core"))
                  (mkdir-p (string-append se  "/libexec/git-core"))
                  (mkdir-p (string-append svn "/libexec/git-core"))

                  (for-each (lambda (old new)
                              (copy-file old new)
                              (delete-file old)
                              (chmod new #o555))
                            (list gitk git-gui git-cit git-se git-svn)
                            (list gitk* git-gui* git-cit* git-se* git-svn*))

                  ;; Tell 'git-svn' where Subversion and perl-term-readkey are.

                  ;; FIXME: Old school 'assoc-ref' is used to retrieve
                  ;; subversion here, as #$(this-package-input "subversion")
                  ;; causes a dependency cycle for unknown reasons.
                  (wrap-program git-svn*
                    `("PATH" ":" prefix
                      (,(dirname (search-input-file inputs "bin/perl"))))
                    `("PERL5LIB" ":" prefix
                      ,(search-path-as-list
                        '("lib/perl5/site_perl")
                        (list (assoc-ref inputs "subversion")
                              #$(this-package-input "perl-term-readkey"))))

                    ;; XXX: The .so for SVN/Core.pm lacks a RUNPATH, so
                    ;; help it find 'libsvn_client-1.so'.
                    `("LD_LIBRARY_PATH" ":" prefix
                      (,(string-append (assoc-ref inputs "subversion")
                                       "/lib"))))

                  ;; Tell 'git-send-email' where perl modules are.
                  (wrap-program git-se*
                    `("PERL5LIB" ":" prefix
                      ,(search-path-as-list
                        '("lib/perl5/site_perl")
                        '#$(delete-duplicates
                            (let ((perl-inputs
                                   (list (this-package-input "perl-authen-sasl")
                                         (this-package-input "perl-net-smtp-ssl")
                                         (this-package-input "perl-io-socket-ssl"))))
                              (append perl-inputs
                                      (map last
                                           (append-map
                                            package-transitive-propagated-inputs
                                            perl-inputs))))))))

                  ;; Tell 'gitweb.cgi' where perl modules are.
                  (wrap-program (string-append out "/share/gitweb/gitweb.cgi")
                    `("PERL5LIB" ":" prefix
                      ,(search-path-as-list
                        '("lib/perl5/site_perl")
                        '#$(delete-duplicates
                            (let ((perl-inputs (list (this-package-input
                                                      "perl-cgi"))))
                              (append perl-inputs
                                      (map last
                                           (append-map
                                            package-transitive-propagated-inputs
                                            perl-inputs)))))))))))))))
    (native-inputs
     (modify-inputs native-inputs
       ;; For documentation.
       (append asciidoc
               docbook2x
               docbook-xml-4.5
               docbook-xsl
               libxslt
               pkg-config
               texinfo
               xmlto)))
    (inputs
     (modify-inputs inputs
       (delete "curl" "curl-minimal")   ;replace with real curl below
       (append bash-minimal             ;for wrap-program
               curl
               python                   ;for git-p4

               ;; For PCRE support in git grep (USE_LIBPCRE2).
               pcre2

               ;; For 'gitweb.cgi'.
               perl-cgi

               ;; For 'git-svn'.
               subversion
               perl-term-readkey

               ;; For 'git-send-email'.
               perl-authen-sasl
               perl-net-smtp-ssl
               perl-io-socket-ssl

               ;; For 'git gui', 'gitk', and 'git citool'.
               tcl
               tk

               ;; For 'git-credential-libsecret'
               glib
               libsecret)))))

;;; The symbol git-minimal/fixed should be used when git-minimal needs fixes
;;; (security or else) and this deprecation could be removed.
(define-deprecated/public-alias git-minimal/fixed git-minimal/pinned)

(define-public mergiraf
  (package
    (name "mergiraf")
    (version "0.20.0")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "mergiraf" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "03nbm9pf78kqzvz83i5vz8ri8dc05x8vp467frj66zdvic8f2ysa"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:cargo-test-flags '(list "--"
                                ;; Requires jujutsu.
                                "--skip=jj")))
    ;; for tests
    (native-inputs (list git-minimal/pinned))
    (inputs (cargo-inputs 'mergiraf))
    (home-page "https://mergiraf.org/")
    (synopsis "Syntax-aware merge driver for Git")
    (description "This package provides a syntax-aware merge driver for Git.")
    (license license:gpl3)))

(define-public python-klaus
  (package
    (name "python-klaus")
    (version "3.0.1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "klaus" version))
              (sha256
               (base32
                "1w6sl15llnkcg7kmnpn64awdiis061q2gijnhdx0ng7z4p1glapl"))
              (patches
               (search-patches "python-klaus-support-python-3.12.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ; TODO: https://github.com/jonashaag/klaus/issues/322
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'configure-git
            (lambda* (#:key inputs #:allow-other-keys)
              (for-each (lambda (file)
                          (substitute* file
                            (("\"git\"")
                             (string-append "\""
                                            (search-input-file inputs "/bin/git") "\""))))
                        (list "klaus/ctagsutils.py"
                              "klaus/repo.py"
                              "klaus/utils.py"
                              "tests/test_contrib.py"
                              "tests/test_make_app.py")))))))
    (inputs (list git-minimal))
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (propagated-inputs
     (list python-dulwich python-flask python-httpauth
           python-humanize python-pygments python-werkzeug))
    (home-page "https://github.com/jonashaag/klaus")
    (synopsis "Simple git web viewer")
    (description
"@code{klaus} is a simple, easy-to-set-up git web viewer.  It features
@itemize
@item Super easy to set up -- no configuration required
@item Syntax highlighting
@item Markdown + RestructuredText rendering support
@item Pull + push support (Git Smart HTTP)
@item Code navigation using Exuberant ctags
@end itemize")
    (license license:isc)))

(define-public git2cl
  (let ((commit "1d74d4c0d933fc69ed5cec838c73502584dead05"))
    (package
      (name "git2cl")
      (version (string-append "20120919." (string-take commit 7)))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://git.savannah.nongnu.org/git/git2cl.git")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0wnnbm2sjvfj0qrksj89jlnl69miwl0vk3wrrvgvpclgys3na2g1"))))
      (build-system copy-build-system)
      (inputs
       (list perl))
      (arguments
       `(#:install-plan '(("git2cl" "bin/git2cl"))))
      (home-page "https://savannah.nongnu.org/projects/git2cl")
      (synopsis "Convert Git logs to GNU ChangeLog format")
      (description "@code{git2cl} is a command line tool for converting Git
logs to GNU ChangeLog format.")
      (license license:gpl2+))))

(define-public git-cal
  (package
    (name "git-cal")
    (version "0.9.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/k4rthik/git-cal")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "08s9sif3qlk5n2dqpzq5yjczggnqlnxldljspjdqgpfydb2dqg3z"))))
    (build-system perl-build-system)
    (home-page "https://github.com/k4rthik/git-cal/")
    (synopsis "GitHub like contributions calendar for terminal")
    (description "@code{git-cal} is a script to view commits calendar similar
to GitHub contributions calendar.")
    (license license:expat)))

(define-public git-cliff
  (package
    (name "git-cliff")
    (version "2.14.2")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "git-cliff" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "0y9a1vxhnrcjarfav9653kn14r2n3hncc9x57jkn8nqyhrfqdw1w"))))
    (build-system cargo-build-system)
    (arguments
     (list
       #:install-source? #f
       #:imported-modules (append %copy-build-system-modules
                                  %cargo-build-system-modules)
       #:modules '((guix build cargo-build-system)
                   ((guix build copy-build-system) #:prefix copy:)
                   (guix build utils))
       #:phases
       #~(modify-phases %standard-phases
           (add-after 'install 'install-extras
             (lambda args
               (mkdir "assets")
               (setenv "OUT_DIR" "assets")
               (let ((git-cliff-mangen
                       (if #$(%current-target-system)
                           (search-input-file native-inputs
                                              "bin/git-cliff-mangen")
                           (in-vicinity #$output "bin/git-cliff-mangen")))
                      (git-cliff-completions
                       (if #$(%current-target-system)
                           (search-input-file native-inputs
                                              "bin/git-cliff-completions")
                           (in-vicinity #$output "bin/git-cliff-completions"))))
                 (invoke git-cliff-mangen)
                 (invoke git-cliff-completions))
               ;; Then delete the extra binaries.
               (delete-file (string-append #$output "/bin/git-cliff-mangen"))
               (delete-file (string-append #$output "/bin/git-cliff-completions"))
               (apply (assoc-ref copy:%standard-phases 'install)
                      #:install-plan
                      '(("assets/git-cliff.bash"
                         "share/bash-completion/completions/git-cliff")
                        ("assets/git-cliff.elv"
                         "share//elvish/lib/git-cliff")
                        ("assets/git-cliff.fish"
                         "share/fish/vendor_completions.d/")
                        ("assets/_git-cliff" "share/zsh/site-functions/")
                        ("assets/git-cliff.1" "share/man/man1/"))
                      args))))))
    (native-inputs
     (append (if (%current-target-system)
                 (list this-package)
                 '())
             (list pkg-config)))
    (inputs (cons* libgit2-1.9
                   zlib
                   `(,zstd "lib")
                   (cargo-inputs 'git-cliff)))
    (home-page "https://github.com/orhun/git-cliff")
    (synopsis "Highly customizable changelog generator")
    (description "@command{git-cliff} can generate
@url{https://en.wikipedia.org/wiki/Changelog, changelog} files from the
@url{https://git-scm.com/, Git} history by utilizing
@url{https://git-cliff.org/docs/configuration/git#conventional_commits,
conventional commits} as well as regex-powered
@url{https://git-cliff.org/docs/configuration/git#commit_parsers,
custom parsers}.  The @url{https://git-cliff.org/docs/category/templating,
changelog template} can be customized with a
@url{https://git-cliff.org/docs/configuration, configuration file} to match the
desired format.")
    (license (list license:expat license:asl2.0))))

(define-public git-pages
  (package
    (name "git-pages")
    (version "0.10.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/git-pages/git-pages.git")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qc3ym9lfywd689gzl79gddqrblsp1fz49xjiikyw6gvrq6zfmfk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:build-flags
      #~(list (string-append "-ldflags=-X main.versionOverride=" #$version))
      #:embed-files #~(list "children" "nodes" "text")
      #:import-path "codeberg.org/git-pages/git-pages"
      #:install-source? #f))
    (native-inputs
     (list go-codeberg-org-git-pages-go-headers
           go-codeberg-org-git-pages-go-redirects
           go-codeberg-org-git-pages-go-slog-syslog
           go-github-com-bits-and-blooms-bloom-v3
           go-github-com-burntsushi-toml
           go-github-com-c2h5oh-datasize
           go-github-com-creasty-defaults
           go-github-com-fatih-color
           go-github-com-go-git-go-billy-v6
           go-github-com-go-git-go-git-v6
           go-github-com-jpillora-backoff
           go-github-com-kankanreno-go-snowflake
           go-github-com-kimmachinegun-automemlimit-0.7.5
           go-github-com-klauspost-compress
           go-github-com-maypok86-otter-v2
           go-github-com-minio-minio-go-v7
           go-github-com-pquerna-cachecontrol
           go-github-com-prometheus-client-golang
           go-github-com-samber-slog-multi
           go-github-com-stretchr-testify
           go-github-com-tj-go-redirects
           go-github-com-valyala-fasttemplate
           go-golang-org-x-net
           go-google-golang-org-protobuf))
    (home-page "https://codeberg.org/git-pages/git-pages")
    (synopsis "Scalable static site server for Git forges")
    (description
     "@command{git-pages} is a static site server for use with Git
forges (i.e.  a @code{GitHub} Pages replacement).  It is written with
efficiency in mind, scaling horizontally to any number of machines and serving
sites up to multiple gigabytes in size, while being equally suitable for small
single-user deployments.")
    (license license:bsd-0)))

(define-public git-pages-cli
  (package
    (name "git-pages-cli")
    (version "1.13.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/git-pages/git-pages-cli")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "025d8wcjgz6yc7dmdbxd6vy7xv69mzijxz8dc9h082hmddll22j0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "codeberg.org/git-pages/git-pages-cli"))
    (native-inputs
     (list go-codeberg-org-git-pages-go-redirects
           go-github-com-google-uuid
           go-github-com-klauspost-compress
           go-github-com-spf13-pflag
           go-golang-org-x-net))
    (home-page "https://codeberg.org/git-pages/git-pages-cli")
    (synopsis "Command-line tool for publishing a site to a git-pages server")
    (description
     "@command{git-pages-cli} is a command-line application for publishing
sites to @url{https://codeberg.org/git-pages/git-pages, git-pages}.")
    (license license:bsd-0)))

(define-public git-tools
  (package
    (name "git-tools")
    (version "2025.08")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/MestreLion/git-tools")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1djc40yzyrh4xhj1c717j7sqyhgwapz9mvsn9ja4yph3jxx6zs0f"))))
    (build-system copy-build-system)
    (arguments
     `(#:install-plan '(("git-branches-rename" "bin/git-branches-rename")
                        ("git-clone-subset" "bin/git-clone-subset")
                        ("git-find-uncommitted-repos"
                         "bin/git-find-uncommitted-repos")
                        ("git-rebase-theirs" "bin/git-rebase-theirs")
                        ("git-restore-mtime" "bin/git-restore-mtime")
                        ("git-strip-merge" "bin/git-strip-merge")
                        ("./man1/" "share/man/man1"
                         #:include-regexp (".*\\.1$")))))
    (inputs (list bash-minimal git-minimal python-minimal))
    (home-page "https://github.com/MestreLion/git-tools")
    (synopsis "Assorted git-related scripts and tools")
    (description
     "@code{git-tools} is a collection of bash and python scripts.
Specifically, it includes the following tools:

@itemize
@item @code{git-branches-rename}: Batch rename branches with a matching prefix
to another prefix
@item @code{git-clone-subset}: Clone a subset of a git repository
@item @code{git-find-uncommitted-repos}: Recursively list repositories in the
given directory(ies) that have uncommitted changes
@item @code{git-rebase-theirs}: Resolve rebase conflicts and failed
cherry-picks by favoring \"theirs\" version
@item @code{git-restore-mtime}: Restore modification time of files based on
the date of the most recent commit that modified them
@item @code{git-strip-merge}: A git-merge wrapper that deletes files on a
\"foreign\" branch before merging
@end itemize")
    (license license:gpl3+)))

(define-public git-spice
  (package
    (name "git-spice")
    (version "0.29.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/abhinav/git-spice")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lzjphbix393gzyhbb4l4sar07rj3hzsikkk7rg4hbvb50d2c67c"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.abhg.dev/gs"
      #:install-source? #f
      #:build-flags
      #~(list (string-append "-ldflags=-X main._version=" #$version))
      #:test-flags
      #~(list "-skip"
              (string-join
               ;; XXX: Tests failing with various reasons: requiring
               ;; networking config, git setup, write access, or outbound
               ;; access, check if some of them may be fixed.
               (list "TestAuthenticationFlow_PAT"
                     "TestBranchTreeSelect_Script"
                     "TestBuildRESTHandler"
                     "TestDeviceFlowAuthenticator"
                     "TestForkWorkflow"
                     "TestGraphLogPresenter_Present"
                     "TestIntegrationEditor"
                     "TestSelect")
               "|"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "GODEBUG" "asynctimerchan=0")))
          (add-after 'install 'install-shell-completion
            (lambda _
              (let* ((out #$output)
                     (share (string-append out "/share"))
                     (gs (string-append out "/bin/gs"))
                     (bash-completions-dir
                      (string-append out "/etc/bash_completion.d/"))
                     (fish-completions-dir
                      (string-append share "/fish/vendor_completions.d"))
                     (zsh-completions-dir
                      (string-append share "/zsh/site-functions")))
                (for-each mkdir-p
                          (list bash-completions-dir
                                fish-completions-dir
                                zsh-completions-dir))
                (with-output-to-file
                    (string-append bash-completions-dir "/gs")
                  (lambda _ (invoke gs "shell" "completion" "bash")))
                (with-output-to-file
                    (string-append fish-completions-dir "/gs.fish")
                  (lambda _ (invoke gs "shell" "completion" "fish")))
                (with-output-to-file
                    (string-append zsh-completions-dir "/_gs")
                  (lambda _ (invoke gs "shell" "completion" "zsh")))))))))
    (native-inputs
     (list git-minimal/pinned ; for tests in testdata/scripts
           go-charm-land-bubbles-v2
           go-charm-land-bubbletea-v2
           go-charm-land-lipgloss-v2
           go-github-com-alecthomas-kong
           go-github-com-buildkite-shellwords
           go-github-com-charmbracelet-colorprofile
           go-github-com-charmbracelet-x-ansi
           go-github-com-charmbracelet-x-term
           go-github-com-cli-browser
           go-github-com-creack-pty
           go-github-com-dustin-go-humanize
           go-github-com-hexops-autogold-v2
           go-github-com-mattn-go-isatty
           go-github-com-rogpeppe-go-internal
           go-github-com-sahilm-fuzzy
           go-github-com-shurcool-githubv4
           go-github-com-stretchr-testify
           go-github-com-tidwall-gjson
           go-github-com-vito-midterm
           go-github-com-zalando-go-keyring
           go-go-abhg-dev-container-ring
           go-go-abhg-dev-io-ioutil
           go-go-abhg-dev-komplete
           go-go-abhg-dev-log-silog
           go-go-abhg-dev-testing-stub
           go-go-uber-org-mock
           go-golang-org-x-mod
           go-golang-org-x-oauth2
           go-golang-org-x-sync
           go-gopkg-in-dnaeon-go-vcr-v4
           go-gopkg-in-yaml-v3
           go-pgregory-net-rapid))
    (home-page "https://go.abhg.dev/gs")
    (synopsis "Manage stacks of Git branches")
    (description
     "git-spice (@code{gs}) is a command line tool for stacking Git branches,
a collection of branches expecting the trunk has a base branch.  It manages
and navigates stacks of branches, conveniently modifies and rebases them also
provides an integration with GitHub and GitLab.")
    (license license:gpl3)))

(define-public got
  (package
    (name "got")
    (version "0.131")
    (source (origin
              (method url-fetch)
              (uri
               (string-append
                "https://gameoftrees.org/releases/portable/got-portable-"
                version ".tar.gz"))
              (sha256
               (base32
                "1waikfqz285fkxyk2nm0zcnrpcvvd6xsiy4v3s6kkapy051dw33w"))))
    (inputs
     (list libevent
           `(,util-linux "lib")
           zlib
           libressl
           libmd
           libbsd
           ncurses))
    (native-inputs
     (list pkg-config perl))
    (arguments
     `(;; disable runpath validation, courtesy: libbsd's special
       ;; treatment of libmd, as it embeds path to libmd.so
       #:validate-runpath? #f
       ;; default values of GOT_*_PATH_* point to /usr/bin
       #:make-flags
       '("CFLAGS+=-DGOT_DIAL_PATH_SSH=\\\"ssh\\\""
         "CFLAGS+=-DGOT_TAG_PATH_SSH_KEYGEN=\\\"ssh-keygen\\\""
         "CFLAGS+=-DGOT_TAG_PATH_SIGNIFY=\\\"signify\\\"")
      #:phases ,#~(modify-phases %standard-phases
                    (add-after 'unpack 'patch-execv-to-execvp
                      (lambda _
                        ;; got sources has paths hardcoded to /usr/bin
                        (substitute* "lib/dial.c"
                          (("execv\\(GOT_DIAL_") "execvp(GOT_DIAL_")
                          (("execv %s\", GOT_DIAL") "execvp %s\", GOT_DIAL"))
                        (substitute* "lib/sigs.c"
                          (("execv\\(GOT_TAG") "execvp(GOT_TAG")
                          (("execv %s\", GOT_TAG") "execvp %s\", GOT_TAG")))))))
    (build-system gnu-build-system)
    (synopsis "Distributed version control system")
    (description
     "Game of Trees (Got) is a version control system which prioritizes ease of use
and simplicity over flexibility.")
    (license license:isc)
    (home-page "https://gameoftrees.org/")
    (properties
     ;; Can lint for updates, but not update in place.
     '((release-monitoring-url . "https://gameoftrees.org/releases/")
       (lint-hidden-cpe-vendors . ("got_project"))))))

(define-public xdiff
  (let ((revision "0")
        (commit "a137bc7ee6c76618ed1737c257548eaa10ac0089"))
    (package
      (name "xdiff")
      ;; The base version is taken from the CMakeLists.txt file.
      (version (git-version "0.1" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/libgit2/xdiff")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1rxzpag2pih64qlgq40xg1z6mz0bzvps4baxw7bmykyhjhc2gx75"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:modules '((guix build cmake-build-system)
                    (guix build utils)
                    (srfi srfi-26))
        #:tests? #f                     ;no test suite
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'create-shared-library
              (lambda _
                (substitute* "CMakeLists.txt"
                  (("add_library\\(xdiff STATIC")
                   "add_library(xdiff SHARED"))))
            (replace 'install           ;no install target
              (lambda _
                (with-directory-excursion "../source"
                  (for-each (cute install-file <>
                                  (string-append #$output "/include"))
                            (list "xdiff.h"
                                  "git-xdiff.h"))) ;included by xdiff.h
                (install-file "libxdiff.so"
                              (string-append #$output "/lib")))))))
      (home-page "https://github.com/libgit2/xdiff")
      (synopsis "File differential library used by git")
      (description "@code{xdiff} is the file differential library used by git,
which has been extracted into a standalone library for compatibility with
other git-like projects such as @code{libgit2}.")
      (license license:lgpl2.1+))))

(define-public libgit2-1.9
  (package
    (name "libgit2")
    (version "1.9.7")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libgit2/libgit2")
                    (commit (string-append "v" version))))
              (file-name (git-file-name "libgit2" version))
              (sha256
               (base32 "0jhm723bc9v18yanlqvmwn9kpmnvbcavnlhd4jcw0n082d7jl54h"))
              (patches
               (search-patches "libgit2-proxy-reconnection.patch"
                               "libgit2-path-max.patch"
                               "libgit2-fix-remote-fd-leak.patch"))
              (modules '((guix build utils)))
              (snippet
               #~(begin
                   (for-each delete-file-recursively
                             '("deps/chromium-zlib"
                               "deps/llhttp"
                               "deps/ntlmclient"
                               "deps/pcre2"
                               "deps/winhttp"
                               "deps/zlib"))))))
    (build-system cmake-build-system)
    (outputs '("out" "debug"))
    (arguments
     (list #:configure-flags
           #~(list "-DUSE_NTLMCLIENT=OFF"         ;TODO: package this
                   "-DREGEX_BACKEND=pcre2"
                   "-DUSE_HTTP_PARSER=http-parser"
                   "-DUSE_SSH=ON" ; cmake fails to find libssh if this is missing

                   ;; Use the SHA1 implementation from OpenSSL rather than the
                   ;; builtin one.  This halves the CPU time spent in the
                   ;; "indexing objects" phase when cloning the Guix repo.
                   "-DUSE_SHA1=HTTPS"

                   ;; See https://github.com/libgit2/libgit2/issues/7169
                   #$@(if (target-32bit?)
                          '("-DCMAKE_C_FLAGS=-D_FILE_OFFSET_BITS=64")
                          '()))
           #:phases
           #~(modify-phases %standard-phases
               ;; Run checks more verbosely, unless we are cross-compiling.
               (replace 'check
                 (lambda* (#:key (tests? #t) #:allow-other-keys)
                   (if tests?
                       (invoke "./libgit2_tests" "-v" "-Q")
                       ;; Tests may be disabled if cross-compiling.
                       (format #t "Test suite not run.~%")))))))
    (inputs
     (list http-parser))
    (native-inputs
     (list pkg-config python))
    (propagated-inputs
     ;; These libraries are in 'Requires.private' in libgit2.pc.
     (list openssl libssh2 pcre2 zlib))
    (home-page "https://libgit2.org/")
    (synopsis "Library providing Git core methods")
    (description
     "Libgit2 is a portable, pure C implementation of the Git core methods
provided as a re-entrant linkable library with a solid API, allowing you to
write native speed custom Git applications in any language with bindings.")
    ;; GPLv2 with linking exception
    (license license:gpl2)))

(define-public libgit2-1.8
  (package
    (inherit libgit2-1.9)
    (version "1.8.7")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libgit2/libgit2")
                    (commit (string-append "v" version))))
              (file-name (git-file-name "libgit2" version))
              (sha256
               (base32
                "1lhvrfms0p4n817c2lc9cqpgx1v82szr1p6v60jp4rpm6gfrpg6d"))
              (patches
               (search-patches "libgit2-uninitialized-proxy-settings.patch"))
              (modules '((guix build utils)))
              (snippet
               '(begin
                  (for-each delete-file-recursively
                            '("deps/chromium-zlib"
                              "deps/llhttp"
                              "deps/ntlmclient"
                              "deps/pcre2"
                              "deps/winhttp"
                              "deps/zlib"))))))
    (inputs
     (list libssh2 http-parser))
    (propagated-inputs
     ;; These libraries are in 'Requires.private' in libgit2.pc.
     (list openssl pcre2 zlib))))

(define-public libgit2-1.7
  (package
    (inherit libgit2-1.8)
    (version "1.7.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libgit2/libgit2")
                    (commit (string-append "v" version))))
              (file-name (git-file-name "libgit2" version))
              (sha256
               (base32
                "0i95jwrwx4svh5l4dpa5r4a99f813hlm7nzzkbqzmnw4pkyxhlvx"))
              ;; We need to use the bundled xdiff until an option is given
              ;; to use the one from git.
              (modules '((guix build utils)))
              (snippet
               '(begin
                  (for-each delete-file-recursively
                            '("deps/chromium-zlib"
                              "deps/http-parser"
                              "deps/ntlmclient"
                              "deps/pcre"
                              "deps/winhttp"
                              "deps/zlib"))))))
    (arguments
     (substitute-keyword-arguments (package-arguments libgit2-1.8)
       ((#:configure-flags _ #~(list))
        `(list "-DUSE_NTLMCLIENT=OFF" ;TODO: package this
               "-DREGEX_BACKEND=pcre2"
               "-DUSE_HTTP_PARSER=system"
               "-DUSE_SSH=ON")))))) ; cmake fails to find libssh if this is missing

(define-public libgit2-1.6
  (package
    (inherit libgit2-1.7)
    (version "1.6.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libgit2/libgit2")
                    (commit (string-append "v" version))))
              (file-name (git-file-name "libgit2" version))
              (sha256
               (base32
                "1v8sndvknsknf0i967qidmz73q9jx928iq7fqqgx3rbwn2g1gn6s"))
              (modules '((guix build utils)))
              (snippet
               '(begin
                  (delete-file-recursively "deps")))))))

(define-public libgit2-1.5
  (package
    (inherit libgit2-1.7)
    (version "1.5.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libgit2/libgit2")
                    (commit (string-append "v" version))))
              (file-name (git-file-name "libgit2" version))
              (sha256
               (base32
                "0v9jdaxmqrzbs9v5vhh2xf5xv9h29q8qqn8vmns279ljx1zav5yd"))
              (modules '((guix build utils)))
              (snippet
               '(begin
                  (delete-file-recursively "deps")))))))

(define-public libgit2
  ;; Default version of libgit2.
  libgit2-1.9)

(define-public libgit2-1.3
  (package
    (inherit libgit2-1.5)
    (version "1.3.2")
    (source (origin
              (inherit (package-source libgit2-1.5))
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libgit2/libgit2")
                    (commit (string-append "v" version))))
              (file-name (git-file-name "libgit2" version))
              (sha256
               (base32
                "1dngga8jq419z6ps65wpmh2jihcf70k6r98pb1m1yiwj7qqh9792"))))
    (arguments
     (substitute-keyword-arguments (package-arguments libgit2-1.5)
       ((#:configure-flags _ #~'())
        ;; XXX: Drop '-DUSE_SHA1=HTTPS' to avoid a major rebuild.
        #~(list "-DUSE_NTLMCLIENT=OFF"
                "-DREGEX_BACKEND=pcre2"
                "-DUSE_HTTP_PARSER=system"
                "-DUSE_SSH=ON" ; cmake fails to find libssh if this is missing
                ;; See https://github.com/libgit2/libgit2/issues/7169
                #$@(if (target-32bit?)
                       '("-DCMAKE_C_FLAGS=-D_FILE_OFFSET_BITS=64")
                       '())))
       ((#:phases _ '%standard-phases)
        `(modify-phases %standard-phases
           ;; Run checks more verbosely, unless we are cross-compiling.
           (replace 'check
             (lambda* (#:key (tests? #t) #:allow-other-keys)
               (if tests?
                   (invoke "./libgit2_clar" "-v" "-Q")
                   ;; Tests may be disabled if cross-compiling.
                   (format #t "Test suite not run.~%"))))))))))

(define-public git-issue
  (let ((commit "d056998566d30235072b97982756ff607e9ecce9")
        (revision "0"))
    (package
      (name "git-issue")
      (version (git-version "0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/dspinellis/git-issue")
                      (commit commit)))
                (sha256
                 (base32
                  "0002bjzv6rgpxbbsjiswg73prl7iq217qvafbxhsjp2wjj00i0sm"))))
      (build-system gnu-build-system)
      (arguments
       (list #:make-flags #~(list (string-append "PREFIX=" #$output))
             #:test-target "test"
             #:phases
             #~(modify-phases %standard-phases
                 (delete 'configure) ;no configure script
                 (add-before 'build 'generate-docs
                   (lambda _
                     (invoke "make" "sync-docs")))
                 (add-before 'check 'fix-tests
                   (lambda _
                     (substitute* "test.sh"
                       ;; Skip 3 failing tests.
                       (("fail \"Uncommitted files sync-docs.*")
                        "ok \"ignored\"\n")
                       (("try_grep '\\^Tags:\\.\\*cloned'")
                        "ok \"ignored\"")
                       (("try \"\\$gi\" tag \"\\$issue\" cloned")
                        "ok \"ignored\"")
                       ;; Fix a test.
                       (("#!/bin/sh") (string-append "#!" (which "sh")))))))))
      (native-inputs (list git-minimal/pinned util-linux))
      (inputs (list jq curl))
      (synopsis "Git-based decentralized issue management")
      (description
       "This is a minimalist decentralized issue management system based on
Git, offering (optional) bidirectional integration with GitHub and GitLab
issue management.")
      (home-page "https://github.com/dspinellis/git-issue")
      (license license:gpl3+))))

(define-public git-credential-oauth
  (package
    (name "git-credential-oauth")
    (version "0.15.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hickford/git-credential-oauth")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fid6dl82val6miq61dm203y7k2kzccpmra43fngnqrr1p4hh2pl"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:build-flags #~(list (string-append "-ldflags=-X main.version="
                                           #$version))
      #:import-path "github.com/hickford/git-credential-oauth"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'install-manpages
            (lambda* (#:key import-path #:allow-other-keys)
              (let ((man (string-append "src/" import-path
                                        "/git-credential-oauth.1")))
                (install-file man (string-append #$output "/share/man/man1"))))))))
    (native-inputs
     (list go-golang-org-x-oauth2))
    (home-page "https://github.com/hickford/git-credential-oauth")
    (synopsis "Git credential helper that securely authenticates using OAuth")
    (description
     "git-credential-oauth is a Git credential helper that securely
authenticates to GitHub, GitLab, BitBucket, Gerrit, Gitea, and Forgejo using
OAuth.  The first time you authenticate, the helper opens a browser window to
the host.  Subsequent authentication within storage lifetime is
non-interactive.")
    (license license:asl2.0)))

(define-public git-crypt
  (package
    (name "git-crypt")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/AGWA/git-crypt")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kr3z095vg08mbq9j9sl4lchnq1q9rz4a1nik1pqxh6hdn5kfcpj"))))
    (build-system gnu-build-system)
    (inputs
     (list git openssl))
    (native-inputs
     (list docbook-xml-4.2 docbook-xsl libxslt))
    (arguments
     (list
      #:tests? #f                       ; No tests.
      #:make-flags
      #~(list
         "ENABLE_MAN=yes"
         ;; Add flag to work around OpenSSL 3 incompatibility.
         ;; See <https://github.com/AGWA/git-crypt/issues/232>.
         "CXXFLAGS+=-DOPENSSL_API_COMPAT=0x30000000L"
         (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure))))
    (home-page "https://www.agwa.name/projects/git-crypt/")
    (synopsis "Transparent encryption of files in a git repository")
    (description "git-crypt enables transparent encryption and decryption of
files in a git repository.  Files which you choose to protect are encrypted when
committed, and decrypted when checked out.  git-crypt lets you freely share a
repository containing a mix of public and private content.  git-crypt gracefully
degrades, so developers without the secret key can still clone and commit to a
repository with encrypted files.  This lets you store your secret material (such
as keys or passwords) in the same repository as your code, without requiring you
to lock down your entire repository.")
    (license license:gpl3+)))

(define-public git-remote-gcrypt
  (package
   (name "git-remote-gcrypt")
   (version "1.5")
   (source (origin
             (method git-fetch)
             (uri (git-reference
                   (url "https://git.spwhitton.name/git-remote-gcrypt")
                   (commit version)))
             (file-name (git-file-name name version))
             (sha256
              (base32
               "1m1wlbqpqyhh2z0ka3gjs5yabd32nnkzw5hak6czcqrhhkfsqbmv"))))
   (build-system trivial-build-system)
   (arguments
    `(#:modules ((guix build utils))
      #:builder (begin
                  (use-modules (guix build utils))
                  (let* ((source (assoc-ref %build-inputs "source"))
                         (output (assoc-ref %outputs "out"))
                         (bindir (string-append output "/bin")))
                    (install-file (string-append source "/git-remote-gcrypt")
                                  bindir)))))
   (home-page "https://spwhitton.name/tech/code/git-remote-gcrypt/")
   (synopsis "Whole remote repository encryption")
   (description "git-remote-gcrypt is a Git remote helper to push and pull from
repositories encrypted with GnuPG.  It works with the standard Git transports,
including repository hosting services like GitLab.

Remote helper programs are invoked by Git to handle network transport.  This
helper handles @code{gcrypt:} URLs that access a remote repository encrypted
with GPG, using our custom format.

Supported locations are local, @code{rsync://} and @code{sftp://}, where the
repository is stored as a set of files, or instead any Git URL where gcrypt
will store the same representation in a Git repository, bridged over arbitrary
Git transport.

The aim is to provide confidential, authenticated Git storage and
collaboration using typical untrusted file hosts or services.")
   (license license:gpl3+)))

(define-public git-remote-tor
  (package
    (name "git-remote-tor")
    (version "0.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "git-remote-tor" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "146nyd5ww073iim48r71knfwnldq635xv732h3kl4ycsh2ki3ycx"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'adjust-torify
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((torsocks (search-input-file inputs "/bin/torsocks")))
                (substitute* '("src/main.rs" "git-remote-tor.sh")
                  (("Command::new\\(\"torsocks\"\\)")
                   (string-append "Command::new(\"" torsocks "\")"))
                  (("exec torsocks")
                   (string-append "exec " torsocks))
                  ((" and torsocks installed")
                   ""))))))))
    (inputs (cons torsocks
                  (cargo-inputs 'git-remote-tor)))
    (home-page "https://agentofuser.com/git-remote-tor/")
    (synopsis "Seamless .onion and tor-ified git remotes")
    (description
     "This package provides Seamless .onion and tor-ified git remotes.")
    (license (list license:expat license:asl2.0))))

(define-public git-repo-go
  (package
    (name "git-repo-go")
    (version "1.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Apteryks/git-repo-go")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1y310dmpiaii6d84d9pvdv4wz4mx7snbpm7v9n400q0j8qnjal32"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/Apteryks/git-repo-go"
      #:build-flags
      #~(list "-ldflags" (string-append
                          "-s -w "      ;default ldflags
                          "-X github.com/Apteryks/git-repo-go/version.Version="
                          #$version))
      #:install-source? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-commands
            (lambda* (#:key inputs #:allow-other-keys)
              (with-directory-excursion "src/github.com/Apteryks/git-repo-go"
                (substitute* "config/hooks.go"
                  ;; The commit-msg hook script is executed by Git during the
                  ;; tests, so must have a fully referenced /bin/sh shebang.
                  (("#!/bin/sh")
                   (format #f "#!~a"
                           (search-input-file inputs "bin/sh"))))
                (substitute* "test/t1302-helper-remote-unknown.sh"
                  ;; This test creates some helper scripts.
                  (("#!/bin/sh")
                   (format #f "#!~a" (which "sh")))))))
          (add-before 'check 'make-HOME-writable
            (lambda _
              (setenv "HOME" "/tmp")))
          ;; See: <https://codeberg.org/guix/guix/issues/12557>.
          #;
          (add-after 'install 'functional-check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "PATH" (string-append #$output "/bin:"
                                              (getenv "PATH")))
                ;; Run the integration test suite.  Parallelism
                ;; doesn't currently work (see:
                ;; https://github.com/Apteryks/git-repo-go/issues/1)
                (setenv "GIT_TEST_OPTS" "--verbose")
                (invoke "make" "-C"
                        "src/github.com/Apteryks/git-repo-go/test")))))))
    (native-inputs
     (list git-minimal/pinned
           go-github-com-go-git-go-git-v5
           go-github-com-h2non-gock
           go-github-com-jiangxin-goconfig
           go-github-com-jiangxin-multi-log
           go-github-com-jiu2015-gotestspace
           go-github-com-mattn-go-isatty
           go-github-com-mattn-go-shellwords
           go-github-com-mitchellh-go-homedir
           go-github-com-spf13-cobra
           go-github-com-spf13-pflag
           go-github-com-spf13-viper
           go-github-com-stretchr-testify
           go-golang-org-x-crypto
           go-gopkg-in-yaml-v2
           perl
           python-minimal))
    (inputs
     (list bash-minimal))
    (home-page "https://git-repo.info/en/docs/")
    (synopsis "Git extensions for AGit-Flow and Gerrit servers")
    (description
     "@command{git-repo} provides Git extensions for interacting conveniently
with AGit-Flow or Gerrit servers.  It makes it possible to create, update or
fetch @acronym{PR, pull requests}, and more.  It is based on the
@command{repo} tool that was developed for the Gerrit project, but also
supports AGit-Flow and lifts the requirement to use a manifest file.")
    (license license:asl2.0)))

(define-public github-cli
  (package
    (name "github-cli")
    (version "2.83.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cli/cli")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04kpcy15r7px92mf13jf4w0v07sjnfqc09m1vfvr5pmw7xsg35k2"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/cli/cli/v2/cmd/gh"
      #:unpack-path "github.com/cli/cli/v2"
      #:embed-files
      #~(list ".*\\.xml" ".*\\.tmpl"
              ;; sigstore-go TUF repository files (root.json, staging_root.json)
              ".*_?root\\.json" "trusted_root\\.json"
              ;; go-openapi/spec schema files
              "jsonschema-draft-04\\.json" "schema\\.json")
      #:modules
      '((guix build go-build-system)
        (guix build utils)
        (ice-9 match))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'install-extras
            (lambda* (#:key unpack-path native-inputs #:allow-other-keys)
              (for-each
               (match-lambda
                 ((shell . path)
                  (mkdir-p (in-vicinity #$output (dirname path)))
                  (let ((binary
                         (if #$(%current-target-system)
                             (search-input-file native-inputs "bin/gh")
                             (in-vicinity #$output "bin/gh"))))
                    (with-output-to-file (in-vicinity #$output path)
                      (lambda _
                        (invoke binary "completion" "--shell" shell))))))
               '(("bash" . "share/bash-completion/completions/gh")
                 ("fish" . "share/fish/vendor_completions.d/gh.fish")
                 ("zsh"  . "share/zsh/site-functions/_gh")))
              ;; Also install the manpages
              ;; taken from script/build.go
              (mkdir-p (in-vicinity #$output "share/man/man1"))
              (with-directory-excursion (string-append "src/" unpack-path)
                (invoke "go" "run" "./cmd/gen-docs"
                        "--man-page" "--doc-path"
                        (in-vicinity #$output "share/man/man1"))))))))
    (native-inputs
     (append
       (if (%current-target-system)
           (list this-package)
           '())
       (list go-github-com-atotto-clipboard
             go-github-com-briandowns-spinner
             go-github-com-cenkalti-backoff-v4
             go-github-com-cenkalti-backoff-v5
             go-github-com-charmbracelet-glamour
             go-github-com-charmbracelet-huh
             go-github-com-charmbracelet-lipgloss
             go-github-com-cli-go-gh-v2
             go-github-com-cli-oauth
             go-github-com-cli-safeexec
             go-github-com-digitorus-timestamp
             go-github-com-distribution-reference
             go-github-com-gabriel-vasile-mimetype
             go-github-com-gdamore-tcell-v2
             go-github-com-gorilla-websocket
             go-github-com-hashicorp-go-multierror
             go-github-com-hashicorp-go-version
             go-github-com-itchyny-timefmt-go
             go-github-com-joho-godotenv
             go-github-com-makenowjust-heredoc
             go-github-com-masterminds-sprig-v3
             go-github-com-microsoft-dev-tunnels
             go-github-com-muhammadmuzzammil1998-jsonc
             go-github-com-opentracing-opentracing-go
             go-github-com-rivo-tview
             go-github-com-shurcool-githubv4
             go-github-com-sigstore-sigstore-go
             go-github-com-spf13-cobra
             go-github-com-spf13-pflag
             go-github-com-stretchr-testify
             go-github-com-vmihailenco-msgpack-v5
             go-github-com-zalando-go-keyring
             go-golang-org-x-sys
             go-golang-org-x-term
             go-golang-org-x-text
             go-google-golang-org-grpc
             go-gopkg-in-yaml-v3)))
    (home-page "https://cli.github.com/")
    (synopsis "GitHub's official command-line tool")
    (description
     "@command{gh} is GitHub on the command line.  It brings pull requests,
issues, and other GitHub concepts to the terminal next to where you are
already working with git and your code.  It works with GitHub.com, GitHub
Enterprise Cloud, and GitHub Enterprise Server 2.20+.")
    (license license:expat)))

(define-public cgit
  (package
    (name "cgit")
    ;; Update the ‘git-source’ input as well.
    (version "1.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://git.zx2c4.com/cgit")
                     (commit (string-append "v" version))))
              (sha256
               (base32
                "1miwjvh4maxx6b5345wjnndzw58907lh9vif5ajqwwda6sicsnmj"))
              (file-name (git-file-name name version))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f                    ; XXX: fail to build the in-source git.
      #:test-target "test"
      #:make-flags #~(list (string-append "CC=" #$(cc-for-target))
                           "SHELL_PATH=sh")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'unpack-git
            (lambda* (#:key inputs #:allow-other-keys)
              ;; Unpack the source of git into the 'git' directory.
              (invoke "tar" "--strip-components=1" "-C" "git" "-xf"
                      #$(this-package-input "git-source.tar.xz"))))
          (add-after 'unpack 'patch-absolute-file-names
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (define (quoted-file-name input path)
                (string-append "\"" input path "\""))
              (substitute* "ui-snapshot.c"
                (("\"gzip\"")
                 (quoted-file-name (assoc-ref inputs "gzip") "/bin/gzip"))
                (("\"bzip2\"")
                 (quoted-file-name (assoc-ref inputs "bzip2") "/bin/bzip2"))
                (("\"xz\"")
                 (quoted-file-name (assoc-ref inputs "xz") "/bin/xz")))

              (substitute* "filters/about-formatting.sh"
                (("\\$\\(dirname \\$0\\)") (string-append (assoc-ref outputs "out")
                                                          "/lib/cgit/filters"))
                (("\\| tr") (string-append "| " (which "tr"))))

              (substitute* "filters/html-converters/txt2html"
                (("sed") (which "sed")))

              (substitute* "filters/html-converters/man2html"
                (("groff") (which "groff")))

              (substitute* "filters/html-converters/rst2html"
                (("rst2html\\.py") (which "rst2html.py")))))
          (delete 'configure)         ; no configure script
          (add-after 'build 'build-man
            (lambda* (#:key make-flags #:allow-other-keys)
              (apply invoke "make" "doc-man" make-flags)))
          (replace 'install
            (lambda* (#:key make-flags outputs #:allow-other-keys)
              (let ((out (assoc-ref outputs "out")))
                (apply invoke
                       "make" "install" "install-man"
                       (string-append "prefix=" out)
                       (string-append "CGIT_SCRIPT_PATH=" out "/share/cgit")
                       make-flags)
                ;; Move the platform-dependent 'cgit.cgi' into lib to get it
                ;; stripped.
                (rename-file (string-append out "/share/cgit/cgit.cgi")
                             (string-append out "/lib/cgit/cgit.cgi")))))
          (add-after 'install 'wrap-python-scripts
            (lambda* (#:key outputs #:allow-other-keys)
              (for-each
               (lambda (file)
                 (wrap-program (string-append (assoc-ref outputs "out")
                                              "/lib/cgit/filters/" file)
                   `("GUIX_PYTHONPATH" ":" prefix (,(getenv "GUIX_PYTHONPATH")))))
               '("syntax-highlighting.py"
                 "html-converters/md2html")))))))
    (native-inputs
     ;; For building manpage.
     (list asciidoc))
    (inputs
     (list (origin
             (method url-fetch)
             ;; Building cgit requires a Git source tree.
             ;; cgit is tightly bound to git.  Use GIT_VER from the Makefile,
             ;; which may not match the current (package-version git).
             (uri "mirror://kernel.org/software/scm/git/git-2.53.0.tar.xz")
             (sha256
              (base32
               "0ly6335f4qd5qkzk3xwib6h1i26w17b37968zsyvnqdhh1yvs62q"))
             (file-name "git-source.tar.xz"))
           bash-minimal
           openssl
           python
           python-docutils-0.19
           python-markdown
           python-pygments
           zlib
           ;; bzip2, groff, gzip and xz are inputs (not native inputs)
           ;; since they are actually substituted into cgit source and
           ;; referenced by the built package output.
           bzip2
           groff
           gzip
           xz))
    (home-page "https://git.zx2c4.com/cgit/")
    (synopsis "Web frontend for git repositories")
    (description
     "CGit is an attempt to create a fast web interface for the Git SCM, using
a built-in cache to decrease server I/O pressure.")
    (license license:gpl2)))

(define-public cgit-pink
  (package
    (inherit cgit)
    (name "cgit-pink")
    (version "1.4.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://git.causal.agency/cgit-pink")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0yp6rm60pz8pj8wrm1aglix51hhy00al86mm94ag2bifc92q23ar"))))
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #f)
        (not (%current-target-system)))
       ((#:make-flags _ '())
        #~(list (string-append "CC=" #$(cc-for-target))
                (string-append "PERL_PATH="
                               (search-input-file %build-inputs "/bin/perl"))
                ;; It is important to set an absolute path in SHELL_PATH
                ;; because it is used as the shebang of generated scripts that
                ;; are invoked during the test phase.
                (string-append "SHELL_PATH="
                               (search-input-file %build-inputs "/bin/sh"))))
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            (replace 'unpack-git
              (lambda _
                ;; Unpack the source of git into the 'git' directory.
                (invoke "tar" "--strip-components=1" "-C" "git" "-xf"
                        #$(this-package-input "git-source.tar.xz"))))))))
    (inputs
     (modify-inputs inputs
       (replace "git-source.tar.xz"
         ;; cgit-pink is tightly bound to git. Use GIT_VER from the Makefile,
         ;; which may not match the current (package-version git).
         (origin
           (method url-fetch)
           (uri "mirror://kernel.org/software/scm/git/git-2.36.1.tar.xz")
           (sha256
            (base32
             "0w43a35mhc2qf2gjkxjlnkf2lq8g0snf34iy5gqx2678yq7llpa0"))))))
    (native-inputs
     (modify-inputs native-inputs
       (append gnu-gettext perl)))
    (home-page "https://git.causal.agency/cgit-pink/about/")
    (description "cgit-pink is a fast web interface for the Git SCM, using a
built-in cache to decrease server I/O pressure.  cgit-pink is a fork of
cgit.")))

(define-public python-git-multimail
  (let ((commit "747fad49038b1f0eea12ab4ad453fb404111fe11")
        (revision "0"))
    (package
      (name "python-git-multimail")
      (version (git-version "1.6.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/git-multimail/git-multimail")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "101lm3sxdi844bj91x1sqnjw1lmqv1ir1m2dr2nfv9gap94pvaiw"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        ;; Some tests are failing, but the test suite is not configurable.
        #:tests? #f
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'patch
              (lambda* (#:key inputs #:allow-other-keys)
                (substitute* "setup.py"
                  (("'git-multimail', 'README.rst'")
                   "'README.rst'"))
                (substitute* "git-multimail/git_multimail.py"
                  (("GIT_EXECUTABLE = 'git'")
                   (format #f "GIT_EXECUTABLE = '~a'"
                           (search-input-file inputs "bin/git")))
                  (("/usr/sbin/sendmail")
                   (search-input-file inputs "/sbin/sendmail")))))
            (replace 'check
              (lambda* (#:key tests? #:allow-other-keys)
                (when tests?
                  (with-directory-excursion "t"
                    (invoke "make" "test"))))))))
      (native-inputs (list python-setuptools))
      (inputs (list git sendmail))
      (home-page "https://github.com/git-multimail/git-multimail")
      (synopsis "Send notification emails for Git pushes")
      (description
       "This hook sends emails describing changes introduced by pushes to a Git
repository.  For each reference that was changed, it emits one ReferenceChange
email summarizing how the reference was changed, followed by one Revision
email for each new commit that was introduced by the reference change.

This script is designed to be used as a post-receive hook in a Git
repository")
      (license license:gpl2))))

(define-public python-ghp-import
  (package
    (name "python-ghp-import")
    (version "2.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/c-w/ghp-import")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1v6kay6yr8sz0601ib8lrvbgpxslhll20b28i04bdwj1f1cjygy4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f                       ;no tests, also not in Git
      #:phases
      #~(modify-phases %standard-phases
                  (add-after 'install 'install-documentation
                    (lambda* (#:key outputs #:allow-other-keys)
                      (let* ((out (assoc-ref outputs "out"))
                             (doc (string-append out "/share/doc"))
                             (licenses (string-append out "/share/licenses")))
                        (install-file "README.md" doc)
                        (install-file "LICENSE" licenses)))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs (list python-dateutil))
    (home-page "https://github.com/c-w/ghp-import")
    (synopsis "Copy directory to the gh-pages branch")
    (description "Script that copies a directory to the gh-pages branch (by
default) of the repository.")

    ;; See <https://bugs.gnu.org/27913>.
    (license (license:non-copyleft
              "https://raw.githubusercontent.com/davisp/ghp-import/master/LICENSE"
              "Tumbolia Public License"))))

(define-public python-gitdb
  (package
    (name "python-gitdb")
    (version "4.0.12")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "gitdb" version))
              (sha256
               (base32
                "0wdmzngk870944nc6q5sphzv29jzhgddbh7vzhk366hrbn2izxsy"))))
    (build-system pyproject-build-system)
    (arguments
     ;; One test fails, probably due to low ulimit: ValueError: Expected to
     ;; write 1000 objects into pack, but received only 0 from iterators.
     `(#:test-flags '("-k" "not test_pack_writing"
                      "--ignore-glob=gitdb/test/performance/*.py")
       #:phases (modify-phases %standard-phases
                  (add-before 'check 'create-test-repository
                    (lambda _
                      (mkdir "/tmp/testrepo")
                      ;; Some tests require a git repository, so create one.
                      (with-directory-excursion "/tmp/testrepo"
                        (do ((filecount 1 (1+ filecount)))
                            ((> filecount 1000))
                          (call-with-output-file (string-append
                                                  "file" (number->string filecount))
                            (lambda (port)
                              (format port "~a" filecount))))
                        (begin
                         (invoke "git" "init")
                         (invoke "git" "config" "user.name" "Total Git")
                         (invoke "git" "config" "user.email" "git@localhost")
                         (invoke "git" "add" "-A")
                         (invoke "git" "commit" "-q" "-m" "dummy commit")))

                      ;; The repository checkout must be a "bare" clone.
                      (invoke "git" "clone" "--bare" "/tmp/testrepo"
                              "/tmp/testrepo.git")))
                  (add-before 'check 'pre-check
                    (lambda _
                      (setenv "GITDB_TEST_GIT_REPO_BASE" "/tmp/testrepo.git")
                      ;; Skip tests that must be run from the gitdb repository.
                      (setenv "TRAVIS" "1"))))))
    (propagated-inputs
     (list python-smmap))
    (native-inputs
     (list git-minimal/pinned python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/gitpython-developers/gitdb")
    (synopsis "Python implementation of the Git object database")
    (description
     "GitDB allows you to access @dfn{bare} Git repositories for reading and
writing.  It aims at allowing full access to loose objects as well as packs
with performance and scalability in mind.  It operates exclusively on streams,
allowing to handle large objects with a small memory footprint.")
    (license license:bsd-3)))

(define-public python-gitpython
  (package
    (name "python-gitpython")
    (version "3.1.44")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "gitpython" version))
              (sha256
               (base32
                "0scj4hqk6msyzqvq70wk6583qzwn33w601hvn0c59gskcar30zn8"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f ;XXX: tests can only be run within the GitPython repository
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'embed-git-reference
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute* "git/cmd.py"
                     (("git_exec_name = \"git\"")
                      (string-append "git_exec_name = \""
                                     (search-input-file inputs "/bin/git")
                                     "\""))))))))
    (inputs
     (list git-minimal/pinned))
    (propagated-inputs
     (list python-gitdb))
    (native-inputs
     (list python-setuptools))
    (home-page "https://github.com/gitpython-developers/GitPython")
    (synopsis "Python library for interacting with Git repositories")
    (description
     "GitPython is a python library used to interact with Git repositories,
high-level like git-porcelain, or low-level like git-plumbing.

It provides abstractions of Git objects for easy access of repository data,
and additionally allows you to access the Git repository more directly using
either a pure Python implementation, or the faster, but more resource intensive
 @command{git} command implementation.")
     (license license:bsd-3)))

(define-public savane
  (package
    (name "savane")
    (version "3.12")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://git.savannah.gnu.org/git/administration/savane")
                    (commit (string-append "release-" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "05w12rc1qx10zg3i78v6q6sdhg19pml2jghfmlnnsxwjv0nrdv7n"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf
           automake
           gettext-minimal
           imagemagick))
    (inputs
     (list gnupg
           httpd
           mariadb
           php))
    (propagated-inputs
     (list perl
           perl-dbd-mysql
           perl-dbi
           perl-date-calc
           perl-digest-md5
           perl-mailtools
           perl-file-find-rule
           perl-xml-writer))
    (synopsis "Web-based software hosting system")
    (description
     "Savane is a Web-based software hosting system.  It includes issue
tracking (bugs, tasks, support, news and documentation), project member
management by roles and individual account maintenance.")
    (home-page "https://savannah.nongnu.org/p/administration")
    (license license:agpl3+)))

 (define-public shflags
   (package
     (name "shflags")
    (version "1.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/kward/shflags")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0jj0zkly8yg42b8jvih2cmmafv95vm8mv80n3dyalvr5i14lzqd8"))))
    (build-system gnu-build-system)
    (arguments
     `(#:tests? #f                      ; no tests
       #:phases
       (modify-phases %standard-phases
         (delete 'configure)            ; nothing to configure
         (delete 'build)                ; nothing to build
         (replace 'install
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (src (string-append out "/src")))
               (install-file "shflags" src)
               #t))))))
    (home-page "https://github.com/kward/shflags")
    (synopsis "Command-line flags library for shell scripts")
    (description
     "Shell Flags (shFlags) is a library written to greatly simplify the
handling of command-line flags in Bourne based Unix shell scripts (bash, dash,
ksh, sh, zsh).  Most shell scripts use getopt for flags processing, but the
different versions of getopt on various OSes make writing portable shell
scripts difficult.  shFlags instead provides an API that doesn't change across
shell and OS versions so the script writer can be confident that the script
will work.")
    (license license:lgpl2.1)))

(define-public swh-git
  ;; No public release.
  (let ((commit "488ca40a885505ecb9fa73497270f64ff6cd61ea")
        (revision "0"))
    (package
      (name "swh-git")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/andrew/swh-git")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1kkg6x9jq5vcpai5q8zl5pcx0z4g601pil0xnxs9x5b267949382"))))
      (build-system go-build-system)
      (arguments
       (list
        #:go go-1.27
        #:import-path "github.com/andrew/swh-git/..."
        #:unpack-path "github.com/andrew/swh-git"
        #:install-source? #f))
      (home-page "https://github.com/andrew/swh-git")
      (synopsis "Clone archived repositories from Software Heritage via git")
      (description
       "This package provides two executables:
@itemize
@item @command{git-remote-swh}: Git subcommand that clones archived
repositories from @url{https://www.softwareheritage.org/, Software Heritage},
recognizing @emph{swh::} addresses;
@item @command{swh-git}: HTTP proxy with the same functionality as above.
@end itemize")
      (license license:expat))))

(define-public trac
  (package
    (name "trac")
    (version "1.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "Trac" version))
       (sha256
        (base32 "013kqa93kd1giswir9qsasm5080x5x5x4ab86ky8zmkhyrhkrmv1"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags #~(list "-k"
                                ;; XXX: these two tests fail, check why.
                                (string-append
                                 "not test_remove_composite_keys"
                                 " and not test_remove_simple_keys"))))
    (native-inputs
     (list python-psycopg2
           python-pymysql
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-jinja2
           python-multipart
           python-standard-smtpd))
    (home-page "https://trac.edgewall.org")
    (synopsis "Integrated SCM, wiki, issue tracker and project environment")
    (description "Trac is a minimalistic web-based software project management
and bug/issue tracking system.  It provides an interface to the Git and
Subversion revision control systems, an integrated wiki, flexible issue
tracking and convenient report facilities.")
    (license license:bsd-3)))

(define-public git-flow
  (package
    (name "git-flow")
    ;; This version has not be officially released yet, so we build it
    ;; directly from the git repository.
    (version "1.12.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/petervanderdoes/gitflow-avh/")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "13q4mnrxr03wz2dkhzy73j384g299m4d545cnhxcaznvdwfany4h"))))
    (build-system gnu-build-system)
    (inputs (list shflags))
    (arguments
     '(#:tests? #f                    ; no tests
       #:make-flags (list (string-append "prefix="
                                         (assoc-ref %outputs "out")))
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'reset-shFlags-link
           (lambda* (#:key inputs #:allow-other-keys)
             ;; The link points to a file in the shFlags submodule.
             ;; Redirect it to point to our system shFlags.
             (let ((shflags (assoc-ref inputs "shflags")))
               (begin
                 (delete-file "gitflow-shFlags")
                 (symlink (string-append shflags "/src/shflags")
                          "gitflow-shFlags")))))
         (delete 'configure)
         (delete 'build))))
    (home-page "https://nvie.com/posts/a-successful-git-branching-model/")
    (synopsis "Git extensions for Vincent Driessen's branching model")
    (description
     "Vincent Driessen's branching model is a git branching and release
management strategy that helps developers keep track of features, hotfixes,
and releases in bigger software projects.  The git-flow library of git
subcommands helps automate some parts of the flow to make working with it a
lot easier.")
    (license license:bsd-2)))

(define-public stgit
  (package
    (name "stgit")
    (version "2.5.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/stacked-git/stgit")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pxhl7fnycs4bx46x9m8v33lsf5hwp0fhqyihlr4sf7ms4b7adsc"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:phases
       (modify-phases %standard-phases
         (add-after 'build 'build-extras
           (lambda _
             (substitute* "Documentation/Makefile"
               (("docbook2x-texi") "docbook2texi"))
             (setenv "PERL_PATH" "perl")
             (invoke "make" "-C" "Documentation" "info")
             (invoke "make" "-C" "completion" "stgit.bash")
             (invoke "make" "-C" "completion" "stg.fish")))
         (add-after 'install 'install-extras
           (lambda* (#:key outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out")))
               (invoke "make" "-C" "Documentation" "install-info"
                       (string-append "prefix=" out))
               (invoke "make" "-C" "completion" "install"
                       (string-append "prefix=" out)
                       (string-append "bashdir=" out "/etc/bash_completion.d/"))))))))
    (native-inputs
     (list pkg-config
           ;; For the documentation
           asciidoc
           docbook2x
           libxslt
           perl
           texinfo
           xmlto))
    (inputs (cons* openssl zlib curl (cargo-inputs 'stgit-2)))
    (home-page "https://stacked-git.github.io/")
    (synopsis "Stacked Git (StGit) manages Git commits as a stack of patches")
    (description "StGit uses a patch stack workflow.  Each individual patch
focuses on a single concern, while a stack of patches forms a series of commits.
Patches are stored as normal git commits, allowing easy merging of StGit
patches into other repositories using standard Git.

Features include:
@itemize
@item Import and export patches from Git with @command{stg commit} and
@command{stg uncommit}
@item Create new patches and add them to the stack with @command{stg new}
@item Update a patch from the working tree with @command{stg refresh} and
@command{stg edit}
@item See information about the stack or patch with @command{stg series} and
@command{stg show}
@item Export and send a series of patches by email using @command{stg email}
@end itemize")
    (license license:gpl2)))

(define-public emacs-stgit
  (package
    (inherit stgit)
    (name "emacs-stgit")
    (version "0.17.1")                  ;from stgit.el
    (build-system emacs-build-system)
    (arguments
     (list
      #:tests? #f    ; no tests
      #:lisp-directory "contrib"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-version-executables
            (lambda* (#:key inputs #:allow-other-keys)
              (emacs-substitute-variables "stgit.el"
                ("stgit-stg-program" (search-input-file inputs "/bin/stg")))
              (emacs-substitute-variables "stgit.el"
                ("stgit-git-program" (search-input-file inputs "/bin/git")))))
          (add-before 'install-license-files 'leave-lisp-directory
            (lambda _
              (chdir ".."))))))
    (inputs (list stgit git))
    (synopsis "Emacs major mode for StGit interaction")
    (description "This package a interactive tool to interact with git
branches using StGit.")
    (license license:gpl2+)))

(define-public vcsh
  (package
    (name "vcsh")
    (version "2.0.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/RichiH/vcsh")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15lb09c2q261p1pp5r7j9k8389ybrd2q19xhnp1nnha6gs78i4wq"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf
           automake
           ;; for man page
           ronn-ng
           ;; for tests
           perl
           perl-test-harness
           perl-shell-command
           perl-test-most
           ;; for bash-completion
           pkg-config))
    (inputs
     (list git))
    (arguments
     '(#:phases
       (modify-phases %standard-phases
         (add-before 'bootstrap 'fix-version-gen
           (lambda _
             (call-with-output-file ".tarball-version"
               (lambda (port)
                 (display version port))))))
       #:make-flags (list (string-append "PREFIX="
                                         (assoc-ref %outputs "out")))
       #:test-target "test"))
    (home-page "https://github.com/RichiH/vcsh")
    (synopsis "Version control system for @code{$HOME}")
    (description
     "vcsh version-controls configuration files in several Git repositories,
all in one single directory.  They all maintain their working trees without
clobbering each other or interfering otherwise.  By default, all Git
repositories maintained via vcsh store the actual files in @code{$HOME},
though this can be overridden.")
    (license license:gpl2+)))

(define-public vcstool
  (package
    (name "vcstool")
    (version "0.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "vcstool" version))
       (sha256
        (base32 "0b7f68q25x9nxqa3xcg32js3qgp4jg99anwy2c7nd1jkw5iskcq4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ; network access is required
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'wrap 'wrap-script
            (lambda _
              (wrap-program (string-append #$output "/bin/vcs")
                `("PATH" ":" prefix
                  ,(list (string-append #$git "/bin")
                         (string-append #$breezy "/bin")
                         (string-append #$subversion "/bin")))))))))
    (native-inputs
     (list python-pyyaml
           python-setuptools
           python-wheel))
    (inputs
     (list bash-minimal
           breezy
           git
           subversion))
    (home-page "https://github.com/dirk-thomas/vcstool")
    (synopsis "Multiple VCS repository managing tool")
    (description
     "This package enables manipulating multiple version control repositories
with one command.")
    (license license:asl2.0)))

(define-public git-test-sequence
  (let ((commit "48e5a2f5a13a5f30452647237e23362b459b9c76"))
    (package
      (name "git-test-sequence")
      (version (string-append "20140312." (string-take commit 7)))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      ;; There are many other scripts in this directory; we
                      ;; are interested in just one for this package.
                      (url "https://github.com/dustin/bindir")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1dcq0y16yznbv4k9h8gg90kv1gkn8r8dbvl4m2rpfd7q5nqhn617"))))
      (build-system trivial-build-system)
      (arguments
       `(#:modules ((guix build utils))
         #:builder (begin
                     (use-modules (guix build utils))
                     (let* ((source (assoc-ref %build-inputs "source"))
                            (output (assoc-ref %outputs "out"))
                            (bindir (string-append output "/bin"))
                            (script "git-test-sequence"))
                       (install-file (string-append source "/" script)
                                     bindir)
                       #t))))
      (home-page "https://dustin.sallings.org/2010/03/28/git-test-sequence.html")
      (synopsis "Run a command over a sequence of commits")
      (description
       "git-test-sequence is similar to an automated git bisect except it’s
linear.  It will test every change between two points in the DAG.  It will
also walk each side of a merge and test those changes individually.")
      (license (license:x11-style "file://LICENSE")))))

(define* (make-gitolite #:optional (extra-inputs '()))
  "Make a gitolite package object with EXTRA-INPUTS added to the binary
wrappers, to be used for optional gitolite extensions."
  (package
    (name "gitolite")
    (version "3.6.14")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sitaramc/gitolite")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qfl9qjs9nvgvl244rvidap8s202bq2gsmnxaylqrkj77az6l2h7"))))
    (build-system gnu-build-system)
    (arguments
     (list #:tests? #f                  ; no tests
           #:phases
           #~(modify-phases %standard-phases
               (delete 'configure)
               (delete 'build)
               (add-before 'install 'patch-scripts
                 (lambda* (#:key inputs #:allow-other-keys)
                   ;; This seems to take care of every shell script that
                   ;; invokes Perl.
                   (substitute* (find-files ".")
                     ((" perl -")
                      (string-append
                       " " (search-input-file inputs "bin/perl") " -")))

                   (substitute* (find-files "src/triggers" ".*")
                     ((" sed ")
                      (string-append
                       " " (search-input-file inputs "bin/sed") " ")))

                   (substitute*
                       '("src/triggers/post-compile/update-gitweb-access-list"
                         "src/triggers/post-compile/ssh-authkeys-split"
                         "src/triggers/upstream")
                     ((" grep ")
                      (string-append
                       " " (search-input-file inputs "bin/grep") " ")))

                   (substitute* "src/triggers/post-compile/ssh-authkeys"
                     (("\\$glshell \\$user")
                      (string-append
                       #$output "/bin/gitolite-shell $user")))))
               (add-before 'install 'patch-source
                 (lambda* (#:key inputs #:allow-other-keys)
                   ;; Gitolite uses cat to test the readability of the
                   ;; pubkey
                   (substitute* "src/lib/Gitolite/Setup.pm"
                     (("\"cat ")
                      (string-append
                       "\"" (search-input-file inputs "bin/cat") " "))
                     (("\"ssh-keygen")
                      (string-append
                       "\"" (search-input-file inputs "bin/ssh-keygen"))))

                   (substitute* '("src/lib/Gitolite/Hooks/PostUpdate.pm"
                                  "src/lib/Gitolite/Hooks/Update.pm")
                     (("/usr/bin/perl")
                      (search-input-file inputs "bin/perl")))

                   (substitute* "src/lib/Gitolite/Common.pm"
                     (("\"ssh-keygen")
                      (string-append
                       "\"" (search-input-file inputs "bin/ssh-keygen")))
                     (("\"logger\"")
                      (string-append
                       "\"" (search-input-file inputs "bin/logger") "\"")))

                   (substitute* "src/lib/Gitolite/Cache.pm"
                     (("/usr/sbin/redis-server") "redis-server"))

                   (substitute* "src/commands/svnserve"
                     (("/usr/bin/svnserve") "svnserve"))))
               (replace 'install
                 (lambda* _
                   (let* ((sharedir (string-append #$output "/share/gitolite"))
                          (bindir (string-append #$output "/bin")))
                     (mkdir-p sharedir)
                     (mkdir-p bindir)
                     (invoke "./install" "-to" sharedir)
                     ;; Create symlinks for executable scripts in /bin.
                     (for-each (lambda (script)
                                 (symlink (string-append sharedir "/" script)
                                          (string-append bindir "/" script)))
                               '("gitolite" "gitolite-shell")))))
               (add-after 'install 'wrap-scripts
                 (lambda* (#:key inputs #:allow-other-keys)
                   (for-each (lambda (file-name)
                               (wrap-program (string-append #$output file-name)
                                 `("PATH" ":" prefix
                                   ,(append
                                     (map (lambda (command)
                                            (dirname
                                             (search-input-file
                                              inputs
                                              (string-append "bin/" command))))
                                          '("chmod" ;coreutils
                                            "find"
                                            "git"))
                                     (map (lambda (dir)
                                           (string-append dir "/bin"))
                                         (list #$output
                                               #$@extra-inputs))))))
                             '("/bin/gitolite" "/bin/gitolite-shell")))))))
    (inputs
     (append (list bash-minimal coreutils findutils git inetutils openssh perl)
             extra-inputs))
    (home-page "https://gitolite.com")
    (synopsis "Git access control layer")
    (description
     "Gitolite is an access control layer on top of Git, providing fine access
control to Git repositories.")
    (license license:gpl2)))

(define-public gitolite (make-gitolite))

(define-public gitile
  ;; Use an unreleased version to fix the gitile system test.
  (let ((commit "1feb300c0d3069b1180e62c5e989ac0ed353a248"))
    (package
      (name "gitile")
      (version (string-append "0.1.4-" (string-take commit 7)))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://git.lepiller.eu/git/gitile")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1yhqn54hx7p7sc3vc85vsx7315bxs313bv3i9lzx8q0zpzc0x7xh"))))
      (build-system gnu-build-system)
      (arguments
       `(#:imported-modules ((guix build guile-build-system)
                             ,@%default-gnu-imported-modules)
         #:make-flags (list "GUILE_AUTO_COMPILE=0")
         #:phases
         (modify-phases %standard-phases
           (replace 'bootstrap
             (lambda _
               ;; The 'bootstrap' script lacks a shebang, leading to "Exec
               ;; format error" with glibc 2.35.
               (invoke "autoreconf" "-vfi")))
           (add-after 'install 'wrap-program
             (lambda* (#:key inputs outputs #:allow-other-keys)
               (use-modules (guix build guile-build-system))
               ;; Wrap the 'gitile' command to refer to the right modules.
               (let* ((out    (assoc-ref outputs "out"))
                      (commonmark (assoc-ref inputs "guile-commonmark"))
                      (git    (assoc-ref inputs "guile-git"))
                      (bytes  (assoc-ref inputs "guile-bytestructures"))
                      (fibers (assoc-ref inputs "guile-fibers"))
                      (gcrypt (assoc-ref inputs "guile-gcrypt"))
                      (syntax-highlight (assoc-ref inputs "guile-syntax-highlight"))
                      (deps   (list out commonmark git bytes fibers gcrypt
                                    syntax-highlight))
                      (guile  (assoc-ref inputs "guile"))
                      (effective (target-guile-effective-version))
                      (mods   (string-drop-right  ;drop trailing colon
                               (string-join deps
                                            (string-append "/share/guile/site/"
                                                           effective ":")
                                            'suffix)
                               1))
                      (objs   (string-drop-right
                               (string-join deps
                                            (string-append "/lib/guile/" effective
                                                           "/site-ccache:")
                                            'suffix)
                               1)))
                 (wrap-program (string-append out "/bin/gitile")
                   `("GUILE_LOAD_PATH" ":" prefix (,mods))
                   `("GUILE_LOAD_COMPILED_PATH" ":" prefix (,objs)))))))))
      (native-inputs
       (list autoconf automake guile-3.0 pkg-config))
      (inputs
       (list bash-minimal                 ;for wrap-program
             guile-3.0
             guile-commonmark
             guile-fibers
             guile-gcrypt
             guile-git
             guile-syntax-highlight
             guile-gnutls))
      (home-page "https://git.lepiller.eu/gitile")
      (synopsis "Simple Git forge written in Guile")
      (description "Gitile is a Git forge written in Guile that lets you
visualize your public Git repositories on a web interface.")
      (license license:agpl3+))))

(define-public pre-commit
  (package
    (name "pre-commit") ;formerly known as python-pre-commit
    (version "4.7.0")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
             (url "https://github.com/pre-commit/pre-commit")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1f3fkki865z8wx9dspb51878hzlw6vxj4n302qi2v93pms6kfaw8"))
       (modules '((guix build utils)))
       (snippet '(substitute* "setup.cfg"
                   (("virtualenv>=20.10.0") ;our virtualenv (20.3.1) is fine
                    "virtualenv>=20.0.8")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(append
         ;; Skip language-specific tests because they depend on language tools.
         (list "--ignore=tests/languages")
         ;; These tests rely on a hook that tries to install packages from pip.
         (map (lambda (test)
                (string-append "--deselect=tests/repository_test.py::"
                               test))
              (list "test_additional_dependencies_roll_forward"
                    "test_control_c_control_c_on_install"
                    "test_invalidated_virtualenv"
                    "test_local_python_repo"
                    "test_repository_state_compatibility"
                    "test_reinstall"
                    "test_really_long_file_paths"))
         ;; XXX: These fail with AssertionError, unclear why.
         (map (lambda (test)
                (string-append "--deselect=tests/commands/"
                               "install_uninstall_test.py::" test))
              (list "test_install_existing_hooks_no_overwrite"
                    "test_uninstall_restores_legacy_hooks"
                    "test_installed_from_venv")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'prepare-check-env
            (lambda _
              ;; Change from /homeless-shelter to /tmp for write permission.
              (setenv "HOME" "/tmp")
              ;; Environment variables used in the tests.
              (setenv "GIT_AUTHOR_NAME" "Your Name")
              (setenv "GIT_COMMITTER_NAME" "Your Name")
              (setenv "GIT_AUTHOR_EMAIL" "you@example.com")
              (setenv "GIT_COMMITTER_EMAIL" "you@example.com")
              ;; Some tests still fail with PermissionError.  Make the source
              ;; tree writable.
              ;; (for-each make-file-writable (find-files "."))
              ;; Some tests will need a working git repository.
              (invoke "git" "init")
              (invoke "git" "config" "--global" "user.name" "Your Name")
              (invoke "git" "config" "--global" "user.email" "you@example.com"))))))
    (native-inputs
     (list git-minimal/pinned
           python-distlib
           python-pytest
           python-pytest-env
           python-re-assert
           python-setuptools
           python-wheel
           which))
    ;; Propagate because pre-commit is also used as a module.
    (propagated-inputs
     (list python-cfgv
           python-identify
           python-nodeenv
           python-pyyaml
           python-virtualenv))
    (home-page "https://pre-commit.com/")
    (synopsis "Framework for managing and maintaining pre-commit hooks")
    (description
     "Pre-commit is a multi-language package manager for pre-commit hooks.  You
specify a list of hooks you want and pre-commit manages the installation and
execution of any hook written in any language before every commit.")
    (license license:expat)))

(define-public mercurial
  (package
    (name "mercurial")
    (version "7.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.mercurial-scm.org/"
                           "release/mercurial-" version ".tar.gz"))
       (patches (search-patches "mercurial-hg-extension-path.patch"))
       (sha256
        (base32 "1jz54akdnsp5frlbsr2xg71kbp2919v61gkkx7c7bi1q7k421ng8"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:imported-modules %pyproject-build-system-modules
      #:modules '((guix build gnu-build-system)
                  ((guix build pyproject-build-system) #:prefix py:)
                  (guix build utils))
      #:make-flags #~(list (string-append "PREFIX=" #$output))
      #:phases
        #~(modify-phases %standard-phases
            (delete 'configure)
            (add-after 'unpack 'patch-tests
              (lambda* (#:key inputs #:allow-other-keys)
                (substitute* (find-files "tests" "\\.(t|py)$")
                  (("/bin/sh")
                   (search-input-file inputs "bin/sh"))
                  (("/usr/bin/env")
                   (search-input-file inputs "bin/env")))))
            (add-before 'check 'configure-check
              (lambda* (#:key tests? #:allow-other-keys)
                (with-directory-excursion "tests"
                  (substitute* "run-tests.py"
                    ;; XXX: Adapt pip call to build daemon chroot.
                    (("b\"install\", b\"\\.\"")
                     "b\"install\", b\"--no-build-isolation\", b\".\"")
                    ;; XXX: Log the actual PYTHONPATH.
                    (("\"PYTHONPATH\"")
                     "\"GUIX_PYTHONPATH\"")))))
            (add-before 'configure-check 'add-install-to-pythonpath
              (assoc-ref py:%standard-phases 'add-install-to-pythonpath))
            (add-after 'install 'wrap
              (assoc-ref py:%standard-phases 'wrap))
            (delete 'check)
            (add-after 'wrap 'check
              (lambda* (#:key tests? #:allow-other-keys)
                (with-directory-excursion "tests"
                  ;; The following tests are known to fail.
                  (for-each delete-file
                            '(;; XXX: This test calls 'run-tests.py --with-hg=
                              ;; `which hg`' and fails because there is no hg on
                              ;; PATH from before (that's why we are building it!)?
                              "test-hghave.t"

                              ;; This test is missing a debug line
                              ;; mmapping $TESTTMP/a/.hg/store/00changelog.i (no-pure !)
                              ;; but the relevant output is correct.
                              "test-revlog-mmapindex.t"

                              ;; This test creates a shebang spanning multiple
                              ;; lines which is difficult to substitute.  It
                              ;; only tests the test runner itself, which gets
                              ;; thoroughly tested during the check phase anyway.
                              "test-run-tests.t"

                              ;; These tests fail because the program is not
                              ;; connected to a TTY in the build container.
                              "test-nointerrupt.t"
                              "test-transaction-rollback-on-sigpipe.t"

                              ;; FIXME: This gets killed but does not receive an interrupt.
                              "test-commandserver.t"

                              ;; These tests get unexpected warnings about using
                              ;; deprecated functionality in Python, but otherwise
                              ;; succeed; try enabling for later Mercurial versions.
                              "test-demandimport.py"
                              "test-patchbomb-tls.t"
                              ;; Similarly, this gets a more informative error
                              ;; message from Python 3.10 than it expects.
                              "test-http-bad-server.t"

                              ;; Only works when run in a hg-repo, not in an
                              ;; extracted tarball
                              "test-doctest.py"

                              ;; TODO: the fqaddr() call fails in the build
                              ;; container, causing these server tests to fail.
                              "test-hgwebdir.t"
                              "test-http-branchmap.t"
                              "test-pull-bundle.t"
                              "test-push-http.t"
                              "test-serve.t"
                              "test-subrepo-deep-nested-change.t"
                              "test-subrepo-recursion.t"
                              ;; FIXME: Investigate why it failed.
                              "test-convert-darcs.t"))
                  (when tests?
                    (invoke "./run-tests.py"
                            ;; ‘make check’ does not respect ‘-j’.
                            (string-append "-j" (number->string
                                                 (parallel-job-count)))
                            ;; The default time-outs are too low for many systems.
                            ;; Raise them generously: Guix enforces its own.
                            "--timeout" "86400"
                            "--slowtimeout" "86400"
                            ;; The test suite takes a long time and produces little
                            ;; output by default.  Prevent timeouts due to silence.
                            "-v")))))
            (add-after 'check 'python-sanity-check
              (lambda* (#:key inputs outputs #:allow-other-keys)
                ((assoc-ref py:%standard-phases 'sanity-check)
                 #:inputs `(("sanity-check.py" . ,#$(default-sanity-check.py))
                            ,@inputs)
               #:outputs outputs))))))
    (native-inputs
     (list python-docutils
           ;; The following inputs are only needed to run the tests.
           python-setuptools
           python-setuptools-scm
           unzip
           which))
    (inputs
     (list python-wrapper
           python-roman))
    ;; Find third-party extensions.
    (native-search-paths
     (list (search-path-specification
             (variable "HGEXTENSIONPATH")
             (files (list
                     ;; Cannot use the line below due to circular imports.
                     ;;(version-major+minor (package-version python))
                     "lib/python3.12/site-packages/hgext3rd")))))
    (home-page "https://www.mercurial-scm.org/")
    (synopsis "Decentralized version control system")
    (description
     "Mercurial is a free, distributed source control management tool.  It
efficiently handles projects of any size and offers an easy and intuitive
interface.")
    (license license:gpl2+)))

(define-public python-hg-evolve
  (package
    (name "python-hg-evolve")
    (version "11.1.3")
    (source
      (origin
        (method hg-fetch)
        (uri (hg-reference
               (url "https://www.mercurial-scm.org/repo/evolve")
               (changeset version)))
        (file-name (hg-file-name name version))
        (sha256
          (base32
            "09rq3hgbb6qjws0kymnh8lbglsc5yjby3b2bc0savs2agf88j83z"))))
    (build-system pyproject-build-system)
    (arguments
     ;; Tests need mercurial source code.
     (list #:tests? #f))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list mercurial))
    (home-page "https://www.mercurial-scm.org/doc/evolution/")
    (synopsis "Flexible evolution of Mercurial history")
    (description "Evolve is a Mercurial extension for faster and safer mutable
history.  It implements the changeset evolution concept for Mercurial.")
    (license license:gpl2)))

(define-public hg-commitsigs
  ;; Latest tag is 11 years old.
  (let ((changeset "b53eb6862bff")
        (revision "0"))
    (package
      (name "hg-commitsigs")
      (version (git-version "0.1.0" revision changeset))
      (source (origin
                (method hg-fetch)
                (uri (hg-reference
                      (url "https://foss.heptapod.net/mercurial/commitsigs")
                      (changeset changeset)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "059gm66q06m6ayl4brsc517zkw3ahmz249b6xm1m32ac5y24wb9x"))))
      (build-system copy-build-system)
      (arguments
       (list
        #:imported-modules (append %pyproject-build-system-modules
                                   %copy-build-system-modules)
        #:modules `((guix build pyproject-build-system)
                    (guix build copy-build-system)
                    (guix build utils))
        #:install-plan
        #~`(("commitsigs.py"
             ,(string-append "lib/python"
                             (python-version
                              #$(this-package-native-input "python"))
                             "/site-packages/hgext3rd/commitsigs.py")))
        #:phases
          #~(modify-phases %standard-phases
              (add-after 'unpack 'patch-paths
                (lambda _
                  (substitute* "commitsigs.py"
                    (("b'(gpg|openssl)'," _ bin)
                   (format #f "b'~a'," (which bin)))))))))
      (native-inputs
       (list python))
      (inputs
       (list gnupg openssl))
      (home-page "https://foss.heptapod.net/mercurial/commitsigs")
      (synopsis "Automatic signing of changeset hashes")
      (description "This package provides a Mercurial extension for signing
the changeset hash of commits.  The signure is embedded directly in the
changeset itself; there won't be any extra commits.  Either GnuPG or OpenSSL
can be used for signing.")
      (license license:gpl2))))                   ;per commitsigs.py

;; XXX: Not maintained since 2019.
(define-public heatwave
  (package
    (name "heatwave")
    (version "1.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "heatwave" version))
       (sha256
        (base32 "1zzwmb9hvbyswzjgap02rrq8p44hb6xlzk1wd8w01mh2vva0xlx7"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;no tests in PyPI
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-click
           python-gitpython
           python-monthdelta))
    (home-page "https://github.com/james-stoup/heatwave")
    (synopsis "Heat map visualization of a git repository")
    (description
     "This package provides a way of visualizing a heat map of a git repo.")
    (license license:gpl3)))

(define-public neon
  (package
    (name "neon")
    (version "0.32.2")
    (source (origin
             (method url-fetch)
             (uri (string-append "https://notroj.github.io/neon/neon-"
                                 version ".tar.gz"))
             (sha256
              (base32
               "11mj5zpp317dmds874wfwcpgij9i3scaahdi1xfzr5b2ii36crcq"))))
    (build-system gnu-build-system)
    (native-inputs
     (list perl pkg-config))
    (inputs
     (list libxml2 openssl zlib))
    (arguments
     `(;; FIXME: Add tests once reverse address lookup is fixed in glibc, see
       ;; https://sourceware.org/bugzilla/show_bug.cgi?id=16475
       #:tests? #f
       #:configure-flags '("--enable-shared"
                           "--disable-static"
                           ;; requires libgnutils-config, deprecated
                           ;; in gnutls 2.8.
                           ; "--with-ssl=gnutls")))
                           "--with-ssl=openssl")))
    (home-page "https://notroj.github.io/neon/")
    (synopsis "HTTP and WebDAV client library")
    (description
     "Neon is an HTTP and WebDAV client library, with a C interface and the
following features:
@enumerate
@item High-level wrappers for common HTTP and WebDAV operations (GET, MOVE,
  DELETE, etc.);
@item low-level interface to the HTTP request/response engine, allowing the use
  of arbitrary HTTP methods, headers, etc.;
@item authentication support including Basic and Digest support, along with
  GSSAPI-based Negotiate on Unix, and SSPI-based Negotiate/NTLM on Win32;
@item SSL/TLS support using OpenSSL or GnuTLS, exposing an abstraction layer for
  verifying server certificates, handling client certificates, and examining
  certificate properties, smartcard-based client certificates are also
  supported via a PKCS#11 wrapper interface;
@item abstract interface to parsing XML using libxml2 or expat, and wrappers for
  simplifying handling XML HTTP response bodies;
@item WebDAV metadata support, wrappers for PROPFIND and PROPPATCH to simplify
  property manipulation.
@end enumerate\n")
    (license license:gpl2+))) ; for documentation and tests; source under lgpl2.0+

(define-public subversion
  (package
    (name "subversion")
    (version "1.14.5")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://apache/subversion/"
                                  "subversion-" version ".tar.bz2"))
              (sha256
               (base32
                "18a4avism0a7b1siikkm6v2snhanlmqqzl4p8hspp2vbfvkjk2p7"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; Running the tests in parallel causes test failures on i686-linux.
      ;; The issue was reported to users@subversion.apache.org, as suggested
      ;; at https://subversion.apache.org/reporting-issues.
      #:parallel-tests? #f
      #:configure-flags #~(list "--enable-static=no")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'configure 'patch-libtool-wrapper-ls
            (lambda* (#:key inputs #:allow-other-keys)
              ;; This substitution allows tests svnauthz_tests and svnlook_tests
              ;; to pass.  These tests execute svnauthz and svnlook through
              ;; their libtool wrapper scripts from svn hooks, whose empty
              ;; environments cause "ls: command not found" errors.  It would be
              ;; nice if this fix ultimately made its way into libtool.
              (substitute* "libtool"
                (("\\\\`ls")
                 (string-append "\\`" (search-input-file inputs "bin/ls"))))))
          (add-before 'build 'patch-test-sh
            (lambda _
              (substitute* "subversion/tests/libsvn_repos/repos-test.c"
                (("#!/bin/sh") (string-append "#!" (which "sh"))))))
          (add-before 'check 'set-PARALLEL
            (lambda* (#:key parallel-tests? #:allow-other-keys)
              (if parallel-tests?
                  (setenv "PARALLEL" (number->string (parallel-job-count)))
                  (simple-format #t "parallel-tests? are disabled\n"))))
          (add-after 'install 'install-perl-bindings
            (lambda _
              ;; Follow the instructions from 'subversion/bindings/swig/INSTALL'.
              (invoke "make" "swig-pl-lib")
              ;; FIXME: Test failures.
              ;; (invoke "make" "check-swig-pl")
              (invoke "make" "install-swig-pl-lib")

              ;; Set the right installation prefix.
              (with-directory-excursion "subversion/bindings/swig/perl/native"
                (invoke "perl" "Makefile.PL" "NO_PERLLOCAL=1"
                        (string-append "PREFIX=" #$output))
                (invoke "make" "install"
                        (string-append "OTHERLDFLAGS=-Wl,-rpath="
                                       #$output "/lib"))))))))
    (native-inputs
     (list pkg-config
           ;; For the Perl bindings.
           swig-4.0))
    (inputs
     (list apr
           apr-util
           lz4
           perl
           python-wrapper
           serf
           sqlite
           utf8proc
           zlib))
    (home-page "https://subversion.apache.org/")
    (synopsis "Revision control system")
    (description
     "@dfn{Subversion} (svn) exists to be recognized and adopted as a
centralized version control system characterized by its
reliability as a safe haven for valuable data; the simplicity of its model and
usage; and its ability to support the needs of a wide variety of users and
projects, from individuals to large-scale enterprise operations.")
    (license license:asl2.0)))

(define-public rcs
  (package
    (name "rcs")
    (version "5.10.1")
    (source (origin
             (method url-fetch)
             (uri (string-append "mirror://gnu/rcs/rcs-"
                                 version ".tar.lz"))
             (sha256
              (base32
               "1iac4d1dhsfy5zb0n3p605pihdq702v06r4g8vi8b2saf88gxpa3"))))
    (build-system gnu-build-system)
    (arguments `(#:phases
                 (modify-phases %standard-phases
                   (add-after 'install 'install-rcsfreeze
                     (lambda* (#:key outputs #:allow-other-keys)
                       (let* ((out (assoc-ref outputs "out"))
                              (bin (string-append out "/bin"))
                              (man1 (string-append out "/share/man/man1")))
                         (chmod "src/rcsfreeze" #o755)
                         (install-file "src/rcsfreeze" bin)
                         (install-file "man/rcsfreeze.1" man1)))))))
    (native-inputs (list ed lzip))
    (home-page "https://www.gnu.org/software/rcs/")
    (synopsis "Per-file local revision control system")
    (description
     "RCS is the original Revision Control System.  It works on a
file-by-file basis, in contrast to subsequent version control systems such as
CVS, Subversion, and Git.  This can make it suitable for system
administration files, for example, which are often inherently local to one
machine.")
    (license license:gpl3+)))

(define-public rcs-blame
  (package
    (name "rcs-blame")
    (version "1.3.1-20210207")
    (source (origin
             (method url-fetch)
             (uri (string-append
                   "https://invisible-mirror.net/archives/rcs-blame/blame-"
                   version ".tgz"))
             (sha256
              (base32
               "1j0brsvdx3hlbwchddafh8r2xmxv5vg4ahpd68v4bb9xhcq6pcih"))))
    (build-system gnu-build-system)
    (home-page "https://invisible-island.net/rcs-blame/rcs-blame.html")
    (synopsis "Display the last modification for each line in an RCS file")
    (description
     "@code{blame} outputs an annotated revision from each RCS file.  An
annotated RCS file describes the revision and date in which each line was
added to the file, and the author of each line.")
    (license license:gpl2+)))

(define-public rcshist
  (package
    (name "rcshist")
    (version "1.04-20190106")
    (source (origin
             (method url-fetch)
             (uri (string-append
                   "https://invisible-mirror.net/archives/rcshist/rcshist-"
                   version ".tgz"))
             (sha256
              (base32
               "01ab3xwgm934lxr8bm758am3vxwx4hxx7cc9prbgqj5nh30vdg1n"))))
    (build-system gnu-build-system)
    (home-page "https://invisible-island.net/rcshist/rcshist.html")
    (synopsis "Display RCS change history")
    (description
     "The @code{rcshist} utility displays the complete revision history of a
set of RCS files including log messages and patches.  It can also display the
patch associated with a particular revision of an RCS file.")
    (license (list license:bsd-2
                   license:bsd-3))))  ; bsd_queue.h

(define-public cvs
  (package
    (name "cvs")
    (version "1.12.13")
    (source (origin
             (method url-fetch)
             (uri (string-append
                   "https://ftp.gnu.org/non-gnu/cvs/source/feature/"
                   version "/cvs-" version ".tar.bz2"))
             (patches (search-patches "cvs-CVE-2017-12836.patch"))
             (sha256
              (base32
               "0pjir8cwn0087mxszzbsi1gyfc6373vif96cw4q3m1x6p49kd1bq"))))
    (build-system gnu-build-system)
    (arguments
     ;; XXX: The test suite looks flawed, and the package is obsolete anyway.
     (list
       #:tests? #f
       #:configure-flags
         #~(list
             "--with-external-zlib"
             "CFLAGS=-g -O2 -Wno-error=implicit-function-declaration"
             #$@(if (%current-target-system)
                    '("cvs_cv_func_printf_ptr=yes"
                      (string-append "EDITOR="
                                     (search-input-file %build-inputs
                                                        "bin/nano")))
                    '()))
       #:phases
         #~(modify-phases %standard-phases
           (add-after 'unpack 'fix-include
             (lambda _
               (substitute* "lib/sighandle.c"
                 (("#ifdef STDC_HEADERS" all)
                  (string-append "#define STDC_HEADERS 1\n" all))))))))
    (inputs (list zlib nano))                    ; the default editor
    (home-page "https://cvs.nongnu.org")
    (synopsis "Historical centralized version control system")
    (description
     "CVS is a version control system, an important component of Source
Configuration Management (SCM).  Using it, you can record the history of
sources files, and documents.  It fills a similar role to the free software
RCS, PRCS, and Aegis packages.")
    (properties '((lint-hidden-cpe-vendors . ("jenkins"))))
    (license license:gpl1+)))

(define-public cvs-fast-export
  (package
    (name "cvs-fast-export")
    (version "1.68")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.com/esr/cvs-fast-export")
              (commit version)))
       (sha256
        (base32
         "17225lamdw8rf2yk76rhx8zxhzqjhv88ig3ng21qgvxbhl52wnzm"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; Tests require a lot of dependencies and are glacially slow.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure))
      #:make-flags
      #~(list (string-append "CC=" #$(cc-for-target))
              (string-append "CFLAGS+=-Wno-error=calloc-transposed-args")
              (string-append "prefix?=" #$output))))
    (inputs
     (list git python-wrapper))
    (native-inputs
     (list ruby-asciidoctor/minimal
           bison
           flex))
    (home-page "http://www.catb.org/esr/cvs-fast-export/")
    (synopsis "Export an RCS or CVS history as a fast-import stream")
    (description
     "This program analyzes a collection of RCS files in a CVS repository (or
outside of one) and, when possible, emits an equivalent history in the form of
a fast-import stream.  Not all possible histories can be rendered this way;
the program tries to emit useful warnings when it can't.

The program can also produce a visualization of the resulting commit
@acronym{DAG, directed acyclic graph} in the input format of
@uref{http://www.graphviz.org, Graphviz}.  The package also includes
@command{cvssync}, a tool for mirroring masters from remote CVS hosts.")
    (license license:gpl2+)))

(define-public vc-dwim
  (package
    (name "vc-dwim")
    (version "1.10")
    (source (origin
             (method url-fetch)
             (uri (string-append "mirror://gnu/vc-dwim/vc-dwim-"
                                 version ".tar.xz"))
             (sha256
              (base32
               "0am6axxdvkm2vwgg0gjrd930yv4dlsdbf0rdv0zh5bhy1ir64rph"))))
    (build-system gnu-build-system)
    (inputs (list perl))
    (native-inputs
     (list emacs-minimal ; for `ctags'
           inetutils))   ; for `hostname', used in the tests
    (home-page "https://www.gnu.org/software/vc-dwim/")
    (synopsis "Version-control-agnostic ChangeLog diff and commit tool")
    (description
     "The vc-dwim package contains two tools, \"vc-dwim\" and \"vc-chlog\".
vc-dwim is a tool that simplifies the task of maintaining a ChangeLog and
using version control at the same time, for example by printing a reminder
when a file change has been described in the ChangeLog but the file has not
been added to the VC.  vc-chlog scans changed files and generates
standards-compliant ChangeLog entries based on the changes that it detects.")
    (license license:gpl3+)))

(define-public diffstat
  (package
    (name "diffstat")
    (version "1.65")
    (source (origin
              (method url-fetch)
              (uri
               (list
                 (string-append "ftp://invisible-island.net/diffstat/"
                                "diffstat-" version ".tgz")
                 (string-append "http://invisible-mirror.net/archives/diffstat/"
                                "diffstat-" version ".tgz")))
              (sha256
               (base32
                "12m2aysq6syw83bn4gqhpm284a2ran8w6m8pja2wvsvdj8j79wlc"))))
    (build-system gnu-build-system)
    (home-page "https://invisible-island.net/diffstat/")
    (synopsis "Make histograms from the output of @command{diff}")
    (description
     "Diffstat reads the output of @command{diff} and displays a histogram of
the insertions, deletions, and modifications per file.  It is useful for
reviewing large, complex patch files.")
    (license (license:x11-style "file://COPYING"))))

(define-public cssc
  (package
    (name "cssc")
    (version "1.4.1")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://gnu/" name "/CSSC-"
                                  version ".tar.gz"))
              (sha256
               (base32
                "1vsisqq573xjr2qpn19iwmpqgl3mq03m790akpa4rvj60b4d1gni"))))
    (build-system gnu-build-system)
    (arguments
     `(#:phases
       (modify-phases %standard-phases
         (add-before 'check 'precheck
           (lambda _
             (begin
               (substitute* "tests/common/test-common"
                 (("/bin/pwd") (which "pwd")))

               (substitute* "tests/prt/all-512.sh"
                 (("/bin/sh") (which "sh")))

               (for-each
                (lambda (file)
                  (substitute* file (("egrep") "grep -E")))
                '("tests/common/test-common"
                  "tests/admin/comment.sh"
                  "tests/cdc/2comment.sh"
                  "tests/cdc/4order.sh"
                  "tests/get/subst.sh"))

               ;; XXX: This test has no hope of passing until there is a "nogroup"
               ;; entry (or at least some group to which the guix builder does
               ;; not belong) in the /etc/group file of the build environment.
               ;; Currently we do not have such a group.  Disable this test for now.
               (substitute* "tests/Makefile"
                 (("test-delta ") ""))))))))
    ;; These are needed for the tests
    (native-inputs (list git cvs))
    (home-page "https://www.gnu.org/software/cssc/")
    (synopsis "File-based version control like SCCS")
    (description  "GNU CSSC provides a replacement for the legacy Unix source
code control system SCCS.  This allows old code still under that system to be
accessed and migrated on modern systems.")
    (license license:gpl3+)))

(define-public tig
  (package
    (name "tig")
    (version "2.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jonas/tig")
             (commit (string-append "tig-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ixhi5jx1acg6hdq66q4zjm6zyy62w5jrddci4qrn7v7pbdavyb5"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'install-doc
            (lambda _
              (invoke "make" "install-doc")))
          (add-after 'install 'install-completions
            (lambda _
              (let ((share (string-append #$output "/share")))
                (mkdir-p (string-append share "/bash-completion/completions"))
                (mkdir-p (string-append share "/zsh/site-functions"))
                (copy-file "contrib/tig-completion.bash"
                           (string-append share "/bash-completion/completions/tig"))
                (copy-file "contrib/tig-completion.zsh"
                           (string-append share "/zsh/site-functions/_tig"))))))
      #:test-target "test"
      #:tests? #f))                    ; tests require access to /dev/tty
    (native-inputs
     (list asciidoc autoconf automake docbook-xsl libxml2 pkg-config xmlto))
    (inputs
     (list ncurses readline))
    (home-page "https://jonas.github.io/tig/")
    (synopsis "Ncurses-based text user interface for Git")
    (description
     "Tig is an ncurses text user interface for Git, primarily intended as
a history browser.  It can also stage hunks for commit, or colorize the
output of the @code{git} command.")
    (license license:gpl2+)))

(define-public findnewest
  (package
    (name "findnewest")
    (version "0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/0-wiz-0/findnewest")
             (commit (string-append "findnewest-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x1cbn2b27h5r0ah5xc06fkalfdci2ngrgd4wibxjw0h88h0nvgq"))))
    (build-system gnu-build-system)
    (native-inputs (list autoconf automake))
    (home-page "https://github.com/0-wiz-0/findnewest/releases")
    (synopsis "Print the modification time of the latest file")
    (description
     "Recursively find the newest file in a file tree and print its
modification time.")
    (license license:bsd-2)))

(define-public libfossil
  (package
    (name "libfossil")
    (version "0.6.1")
    (source
     (origin
       (method fossil-fetch)
       (uri (fossil-reference
             (uri "https://fossil.wanderinghorse.net/r/libfossil")
             (check-in version)))
       (sha256
        (base32 "16zrha8vb4dwfmyq86iaz2xz4k91dh018bk94xkxgqbyrr33nm7y"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "autosetup" "proj.tcl" "wh-common.tcl")
            (delete-file-recursively "extsrc")))))
    (build-system gnu-build-system)
    (arguments
     (list #:configure-flags
           #~(list "--no-debug" "--no-fnc" ;TODO: C++ and Tcl binding?
                   (string-append "--with-sqlite="
                                  #$(this-package-input "sqlite"))
                   (string-append "--soname=libfossil.so"))
           #:phases
           #~(modify-phases %standard-phases
               (replace 'configure
                 (lambda* (#:key configure-flags #:allow-other-keys)
                   (apply invoke "autosetup"
                          (string-append "--prefix=" #$output)
                          configure-flags)))
               (replace 'check
                 (lambda* (#:key tests? #:allow-other-keys)
                   (when tests?
                     (substitute* "sanity-checks.sh"
                       ;; FIXME: these tests requires a Fossil checkout.
                       (("\\./f-sanity.*") "")
                       (("\\./f-parseparty.*") ""))
                     (setenv "LD_LIBRARY_PATH" (getcwd))
                     (invoke "./sanity-checks.sh")))))))
    (native-inputs (list autosetup))
    (inputs (list sqlite-next zlib))
    (home-page "https://fossil.wanderinghorse.net/r/libfossil")
    (synopsis "Unofficial Fossil SCM Library API")
    (description
     "@code{libfossil} is an alternative interface into Fossil repositories,
as opposed to a replacement for the core fossil application,
intended for new ways to access and manipulate fossil repositories.")
    (license license:bsd-2)))

(define-public fnc
  (let ((check-in
         "c158d7ac2175078b4b783157be92de38aa627dc1a237febab9ec92093420cedb")
        (revision "0"))
    (package
      (name "fnc")
      (version (fossil-version "0.19" revision check-in))
      (source
       (origin
         (method fossil-fetch)
         (uri (fossil-reference
               (uri "https://fnc.sh")
               (check-in check-in)))
         (file-name (fossil-file-name name version))
         (sha256
          (base32 "00n3qrd34nccxdwwbvs9zikhz6wps6qgbvk4mfww46mshvg7mxdn"))
         (modules '((guix build utils)))
         (snippet #~(begin
                      (delete-file-recursively "lib")
                      (substitute* (find-files "." "\\.c$")
                        (("^#include \"libfossil.h\"")
                         "#include <fossil-scm/libfossil.h>"))
                      (substitute* "fnc.bld.mk"
                        ((" \\$\\{SQLITE_OBJS\\} \\$\\{FOSSIL_OBJS\\}") "")
                        (("-lm -lutil -lz ") "")
                        ;; Fix cross-compiling.
                        (("install -s") "install"))))))
      (build-system gnu-build-system)
      (arguments
       (list
        #:phases #~(modify-phases %standard-phases
                     (delete 'configure))
        #:tests? #f                     ;no tests
        #:make-flags #~(list (string-append "CC=" #$(cc-for-target))
                             "LDFLAGS=-lfossil -lsqlite3"
                             (string-append "PREFIX=" #$output))))
      (inputs (list libfossil ncurses sqlite-next))
      (home-page "https://fnc.sh")
      (synopsis "Interactive text-based user interface for Fossil")
      (description "fnc uses ncurses and libfossil to create a fossil user
interface in the terminal.  It can view local changes at the hunk level to
prepare atomic commits.")
      (license license:isc))))

(define-public myrepos
  (package
    (name "myrepos")
    (version "1.20180726")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "git://myrepos.branchable.com/myrepos")
             (commit version)))
       (file-name (string-append name "-" version "-checkout"))
       (sha256
        (base32 "0jphw61plm8cgklja6hs639xhdvxgvjwbr6jpvjwpp7hc5gmhms5"))))
    (build-system gnu-build-system)
    (arguments
     '(#:test-target "test"
       #:make-flags (list (string-append "PREFIX=" %output))
       #:phases
       (modify-phases %standard-phases
         (delete 'configure)
         (add-after 'install 'wrap-webcheckout
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out")))
               (wrap-program (string-append out "/bin/webcheckout")
                 `("PERL5LIB" ":" prefix
                   ,(map (lambda (i) (string-append (assoc-ref inputs i)
                                                    "/lib/perl5/site_perl"))
                         '("perl-encode-locale" "perl-http-date"
                           "perl-http-message" "perl-html-parser" "perl-libwww"
                           "perl-uri" "perl-try-tiny"))))))))))
    (inputs
     (list bash-minimal                 ;for wrap-program
           perl
           perl-encode-locale
           perl-html-parser
           perl-http-date
           perl-http-message
           perl-libwww
           perl-try-tiny
           perl-uri))
    (home-page "https://myrepos.branchable.com/")
    (synopsis "Multiple repository management tool")
    (description
     "Myrepos provides the @code{mr} command, which maps an operation (e.g.,
fetching updates) over a collection of version control repositories.  It
supports a large number of version control systems: Git, Subversion,
Mercurial, Bazaar, Darcs, CVS, Fossil, and Veracity.")
    (license license:gpl2+)))

(define-public grokmirror
  (package
    (name "grokmirror")
    (version "2.0.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url (string-append "https://git.kernel.org/pub/scm/"
                                 "utils/grokmirror/grokmirror.git"))
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0plmd753pjqficvqk4jn8rjp43j775c4rjq6ja04jqa89rq1ak71"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;no test suite
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'install-manpages
            (lambda _
              (let* ((man (string-append #$output "/man/man1/")))
                (for-each (lambda (file)
                            (install-file file man))
                          (find-files "." "\\.1$"))))))))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-packaging python-requests))
    (home-page
     "https://git.kernel.org/pub/scm/utils/grokmirror/grokmirror.git")
    (synopsis "Framework to smartly mirror git repositories")
    (description "Grokmirror enables replicating large git repository
collections efficiently.  Mirrors decide to clone and update repositories
based on a manifest file published by servers.")
    (license license:gpl3+)))

(define-public patatt
  (package
    (name "patatt")
    (version "0.6.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.kernel.org/pub/scm/utils/patatt/patatt.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1brak6kwnwbz8739aaxxks4nyaxrlldscfmzxdcqxi24afiw3h8z"))))
    (build-system pyproject-build-system)
    (arguments
     ;; XXX: No tests in this release, but they are there on master.
     (list #:tests? #f))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-pynacl))
    (home-page "https://git.kernel.org/pub/scm/utils/patatt/patatt.git")
    (synopsis "Tool for cryptographic patch attestation")
    (description "This utility provides end-to-end cryptographic attestation
of patches sent via mail.  It does so by adapting the DKIM email signature
standard to include cryptographic signatures via the X-Developer-Signature
email header.")
    (license license:expat-0)))

(define-public python-patatt
  (package
    (name "python-patatt")
    (version "0.8.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://git.kernel.org/pub/scm/utils/patatt/patatt.git")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0p1ncw7v8m9l5hfjxl06wyfbsrjy98wicw49jl0y3yi2k1lk1pxq"))))
    (build-system pyproject-build-system)
    ;; The tests currently fail due to missing sample filessuch as
    ;; "samples/openssh-signed.txt".
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-commands
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "src/patatt/__init__.py"
                (("'git'")
                 (format #f "'~a'" (search-input-file inputs "bin/git")))
                (("GPGBIN = 'gpg'")
                 (format #f "GPGBIN = '~a'"
                         (search-input-file inputs "bin/gpg")))
                (("SSHKBIN = 'ssh-keygen'")
                 (format #f "SSHKBIN = '~a'"
                         (search-input-file inputs "bin/ssh-keygen")))))))))
    (inputs (list git gnupg openssh))
    (propagated-inputs (list python-pynacl))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://git.kernel.org/pub/scm/utils/patatt/patatt.git/about/")
    (synopsis "Python library and CLI for cryptographic patch attestation")
    (description "Patatt is a Python library and @acronym{CLI, command-line
interface} for adding end-to-end cryptographic attestation to patches sent via
email.  It adapts the DKIM email signature standard to include cryptographic
signatures via the X-Developer-Signature header.")
    (license license:expat-0)))

(define-public patman
  (package
    (name "patman")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/nxtboot/patman")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       ;; XXX: Since 0.3.0, u-boot-pylib is bundled with some modifications.
       (sha256
        (base32 "1f0dsgvi1g7k6hbvvaaqy99cd93ldn4l5zplf5bh4i5916mxc2nx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'skip-problematic-tests
            (lambda _
              (substitute* "patman/func_test.py"
                (("([[:blank:]]*)def test_custom_get_maintainer_script\\(.*"
                  all indent)
                 ;; FIXME: This test fails only in the container with:
                 ;; CommandExc: Error running
                 ;; '/tmp/guix-build-patman-0.3.0.drv-0/patman.j2zlgyhe/dummy-script.sh
                 ;; 0001-new-commit.patch': [Errno 2] No such file or
                 ;; directory.
                 (string-append indent
                                "@unittest.skip('fails in build container')\n"
                                all)))
              (substitute* "patman/test_cseries.py"
                (("([[:blank:]]*)def test_series_send\\(.*" all indent)
                 ;; This test always fail, whether in the build container or
                 ;; outside of it (see:
                 ;; <https://github.com/nxtboot/patman/issues/46>).
                 (string-append indent
                                "@unittest.skip('always fails')\n"
                                all)))))
          (replace 'wrap
            (lambda* (#:key inputs #:allow-other-keys)
              (wrap-script (string-append #$output "/bin/patman")
                (let* ((python (assoc-ref inputs "python"))
                       (version (python-version python))
                       (site-suffix (string-append "/lib/python" version
                                                   "/site-packages")))
                  `("GUIX_PYTHONPATH" prefix
                    ,(cons (string-append #$output site-suffix)
                           (map (lambda (x)
                                  (string-append (assoc-ref inputs x)
                                                 site-suffix))
                                (list "python-aiohttp"
                                      "python-patatt"
                                      "python-pygit2")))))
                `("PATH" prefix
                  ,(map (lambda (command)
                          (dirname (search-input-file inputs command)))
                        (list "bin/git" "bin/less")))
                `("GIT_EXEC_PATH" prefix
                  (,(dirname (search-input-file
                              inputs "libexec/git-core/git-commit"))
                   ,(dirname (search-input-file
                              inputs
                              "libexec/git-core/git-send-email")))))))
          (add-before 'check 'prepare-for-tests
            (lambda _
              (substitute* "patman/func_test.py"
                (("/usr/bin/env python3")
                 (which "python3")))
              (setenv "HOME" (getcwd))
              (setenv "USER" "guixbuilder")
              (invoke "git" "config" "--global" "user.email" "you@example.com")
              (invoke "git" "config" "--global" "user.name" "Your Name")))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "patman" "test")))))))
    (native-inputs
     (list perl
           python-concurrencytest
           python-setuptools))
    (inputs
     (list git
           `(,git "send-email")
           guile-3.0/pinned             ;for wrap-script
           less
           python-aiohttp
           python-patatt
           python-pygit2))
    (home-page "https://github.com/nxtboot/patman")
    (synopsis "Patch automation tool")
    (description "Patman is a patch automation script which:
@itemize
@item Creates patches directly from your branch
@item Cleans them up by removing unwanted tags
@item Inserts a cover letter with change lists
@item Runs the patches through automated checks
@item Optionally emails them out to selected people.
@end itemize")
    (license license:gpl2+)))

(define-public b4
  (package
    (name "b4")
    (version "0.15.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.kernel.org/pub/scm/utils/b4/b4.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "00h27hcdj13gq8lg408mjr6cpjzxlmy6sanzagj319lh2bfhndin"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? (not (%current-target-system)) ; git path is hardcoded.
      #:phases
      #~(modify-phases %standard-phases
          ;; This ensures git is present when called.
          (add-after 'unpack 'hardcode-git-bin
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* (find-files "src/b4" "\\.py$")
                (("\\['git'")
                 (string-append
                  "['" (search-input-file inputs "bin/git") "'"))))))))
    (inputs
     (list git-filter-repo
           git-minimal
           patatt
           python-dkimpy
           python-dnspython
           python-requests))
    (native-inputs
     (list python-anyio
           python-pytest
           python-pytest-asyncio
           python-setuptools
           python-textual))
    (home-page "https://b4.docs.kernel.org/en/latest/")
    (synopsis "Tool for working with patches in public-inbox archives")
    (description
     "The @code{b4} command is designed to make it easier to participate in
patch-based workflows for projects that have public-inbox archives.

Features include:
@itemize
@item downloading a thread's mbox given a message ID
@item processing an mbox so that is ready to be fed to @code{git-am}
@item creating templated replies for processed patches and pull requests
@item submitting cryptographic attestation for patches.
@end itemize")
    (license license:gpl2+)))

(define-public git-annex-remote-rclone
  (package
    (name "git-annex-remote-rclone")
    (version "0.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/DanielDent/git-annex-remote-rclone")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "03m95620fp891ki6rsqw5nkydwx84nag5nhyvzfi3q64fpnpmb07"))))
    (build-system trivial-build-system)
    (arguments
     `(#:modules ((guix build utils))
       #:builder
       (begin
         (use-modules (guix build utils))
         (let ((bash (search-input-file %build-inputs "/bin/bash"))
               (rclone (search-input-file %build-inputs "/bin/rclone")))
           (copy-file (string-append (assoc-ref %build-inputs "source")
                                     "/git-annex-remote-rclone")
                      "git-annex-remote-rclone")
           (substitute* "git-annex-remote-rclone"
             (("/bin/bash") bash)
             (("runcmd rclone") (string-append "runcmd " rclone)))
           (install-file "git-annex-remote-rclone"
                         (string-append %output "/bin"))
           #t))))
    (inputs
     (list bash rclone))
    (home-page "https://github.com/DanielDent/git-annex-remote-rclone")
    (synopsis "Use rclone-supported cloud storage providers with git-annex")
    (description "This wrapper around rclone makes any destination supported
by rclone usable with git-annex.")
    (license license:gpl3+)))

(define-public fossil
  (package
    (name "fossil")
    (version "2.28")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://fossil-scm.org/home/tarball/version-" version
             "/fossil-" version ".tar.gz"))
       (sha256
        (base32 "1lw3ridv2id4hf5ksrpjwf7fv65wzs81wli4ksc0qr4h3xfyi66b"))))
    (build-system gnu-build-system)
    (native-inputs
     (list tcl                          ;for configuration only
           which                        ;for tests only
           ed))                         ;ditto
    (inputs
     ;; Need sqlite >= 3.43.0.
     (list openssl zlib sqlite-next))
    (arguments
     `(#:configure-flags (list "--with-openssl=auto"
                               "--enable-json"
                               "--disable-internal-sqlite")
       #:test-target "test"
       #:phases (modify-phases %standard-phases
                  (add-after 'patch-source-shebangs 'patch-sh
                    (lambda _
                      (substitute* '("auto.def")
                        (("/bin/sh") (which "sh")))))
                  (replace 'configure
                    (lambda* (#:key outputs (configure-flags '())
                              #:allow-other-keys)
                      ;; The 'configure' script is not an autoconf script and
                      ;; chokes on unrecognized options.
                      (apply invoke
                             "./configure"
                             (string-append "--prefix="
                                            (assoc-ref outputs "out"))
                             configure-flags)))
                  (add-before 'check 'test-setup
                    (lambda _
                      (setenv "USER" "guix")
                      (setenv "TZ" "UTC"))))))
    (home-page "https://fossil-scm.org")
    (synopsis "Software configuration management system")
    (description
     "Fossil is a distributed source control management system which supports
access and administration over HTTP CGI or via a built-in HTTP server.  It has
a built-in wiki, built-in file browsing, built-in tickets system, etc.")
    (properties
     '((release-monitoring-url
        . "https://fossil-scm.org/home/uv/latest-release.md")))
    (license (list license:public-domain        ;src/miniz.c, src/shell.c
                   license:bsd-2))))

(define-public pijul
  (package
    (name "pijul")
    (version "1.0.0-beta.24")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "pijul" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "0cjm4rm6f505sq3q8b086zpvq7fb36psgbm2mr1djgvi37r05gvz"))))
    (build-system cargo-build-system)
    (arguments
     (list
       #:install-source? #f
       #:modules
       '((guix build cargo-build-system)
         (guix build utils)
         (ice-9 match))
       #:phases
       #~(modify-phases %standard-phases
           (add-after 'install 'install-extras
             (lambda* (#:key native-inputs #:allow-other-keys)
               (for-each
                (match-lambda
                  ((shell . path)
                   (mkdir-p (in-vicinity #$output (dirname path)))
                   (let ((binary
                          (if #$(%current-target-system)
                              (search-input-file native-inputs "bin/pijul")
                              (in-vicinity #$output "bin/pijul"))))
                     (with-output-to-file (in-vicinity #$output path)
                       (lambda _
                         (invoke binary "completion" shell))))))
                '(("bash"   . "share/bash-completion/completions/pijul")
                  ("elvish" . "share/elvish/lib/pijul")
                  ("fish"   . "share/fish/vendor_completions.d/pijul.fish")
                  ("zsh"    . "share/zsh/site-functions/_pijul"))))))))
    (native-inputs
     (append (if (%current-target-system)
                 (list this-package)
                 '())
             (list pkg-config)))
    (inputs (cons* libgit2-1.9 libsodium openssl (cargo-inputs/adjusted 'pijul)))
    (home-page "https://nest.pijul.com/pijul/pijul")
    (synopsis "Distributed version control system")
    (description "This package provides pijul, a sound and fast distributed
version control system based on a mathematical theory of asynchronous work.")
    (license license:gpl2+)))

(define-public stagit
  (package
    (name "stagit")
    (version "1.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    ;; NOTE: It can only be cloned using the git protocol
                    (url "git://git.codemadness.org/stagit")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "17yggk3fbm731z98warvix332487s0k6knhxnf9zc6f667qi2mlr"))))
    (build-system gnu-build-system)
    (arguments
     (list #:tests? #f ; No tests
           #:make-flags #~(list (string-append "CC=" #$(cc-for-target))
                                (string-append "PREFIX=" #$output))
           #:phases
           #~(modify-phases %standard-phases
               (delete 'configure)))) ; No configure script
    (inputs
     (list libgit2))
    (home-page "https://git.codemadness.org/stagit/")
    (synopsis "Static git page generator")
    (description "Stagit creates static pages for git repositories, the results can
be served with a HTTP file server of your choice.")
    (license license:expat)))

(define-public gource
  (package
    (name "gource")
    (version "0.55")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://github.com/acaudwell/Gource/releases/download"
                    "/gource-" version "/gource-" version ".tar.gz"))
              (sha256
               (base32
                "0hh17h0pf4b7yq23xsr5zhl1cs02d2bijxj7ks6m01wbs89948y8"))))
    (build-system gnu-build-system)
    (arguments
     `(#:configure-flags
       (list (string-append "--with-boost-libdir="
                            (assoc-ref %build-inputs "boost")
                            "/lib")
             "--with-tinyxml")
       #:disallowed-references ,(list (this-package-native-input "tzdata"))
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'unbundle
                    (lambda _
                      (delete-file-recursively "src/tinyxml")))
                  (add-before 'check 'check-setup
                    (lambda* (#:key inputs #:allow-other-keys)
                      (setenv "TZDIR"   ; for src/test/datetime_tests.cpp
                              (search-input-directory inputs
                                                      "share/zoneinfo")))))))
    (native-inputs
     (list pkg-config tzdata-for-tests))
    (inputs
     (list boost-1.83
           ftgl
           glew
           glm
           glu
           libpng
           mesa
           pcre2
           (sdl-union (list sdl2 sdl2-image))
           tinyxml))
    (home-page "https://gource.io/")
    (synopsis "3D visualisation tool for source control repositories")
    (description "@code{gource} provides a software version control
visualization.  The repository is displayed as a tree where the root of the
repository is the centre, directories are branches and files are leaves.
Contributors to the source code appear and disappear as they contribute to
specific files and directories.")
    (license license:gpl3+)))

(define-public src
  (package
    (name "src")
    (version "1.32")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/esr/src.git/")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kxbmpjr98kfacjidizxcghl541fwnf8yzfvwfq5f9zbv42p8l41"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "prefix=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)           ; no 'configure' script
          (add-after 'install 'wrap-program
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((prog (string-append #$output "/bin/src"))
                     (rcs  (search-input-file inputs "bin/rcs")))
                (wrap-program prog
                  `("PATH" ":" prefix (,(dirname rcs)))))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "HOME" (getenv "TMPDIR"))
                (invoke "git" "config" "--global" "user.name" "guix")
                (invoke "git" "config" "--global" "user.email" "guix")
                (invoke "./srctest")))))))
    (native-inputs
     (list asciidoc
           ;; For testing.
           git
           perl))
    (inputs
     (list bash-minimal
           cssc
           python-wrapper
           rcs))
    (synopsis "Simple revision control")
    (home-page "http://www.catb.org/~esr/src/")
    (description
     "SRC (or src) is simple revision control, a version-control system for
single-file projects by solo developers and authors.  It modernizes the
venerable RCS, hence the anagrammatic acronym.  The design is tuned for use
cases like all those little scripts in your @file{~/bin} directory, or a
directory full of HOWTOs.")
    (license license:bsd-2)))

(define-public git-when-merged
  ;; Use an unreleased version to get a PY3 compatibility fix.
  (let ((commit "ab6af7865a0ba55ba364a6c507e0be6f84f31c6d"))
    (package
      (name "git-when-merged")
      (version (string-append "1.2.0-" (string-take commit 7)))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/mhagger/git-when-merged/")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0iyk2psf97bc9h43m89p3xjmm79fsx99i7px29g4lcnmdy5kmz0p"))))
      (build-system gnu-build-system)
      (arguments
       `(#:tests? #f                    ; there are no tests
         #:phases
         (modify-phases %standard-phases
           (delete 'configure)
           (delete 'build)
           (replace 'install
             (lambda* (#:key outputs #:allow-other-keys)
               (install-file "bin/git-when-merged"
                             (string-append (assoc-ref outputs "out")
                                            "/bin"))))
           (add-before 'install 'patch-git
             (lambda* (#:key inputs #:allow-other-keys)
               (let ((git (search-input-file inputs "/bin/git")))
                 (substitute* "bin/git-when-merged"
                   (("'git'") (string-append "'" git "'"))))))
           (add-after 'install 'wrap-script
             (lambda* (#:key outputs #:allow-other-keys)
               (wrap-program (string-append (assoc-ref outputs "out")
                                            "/bin/git-when-merged")
                 `("GUIX_PYTHONPATH" ":" prefix
                   (,(getenv "GUIX_PYTHONPATH")))))))))
      (inputs (list bash-minimal git python-wrapper))
      (home-page "https://github.com/mhagger/git-when-merged")
      (synopsis "Determine when a commit was merged into a Git branch")
      (description "This Git extension defines a subcommand,
@code{when-merged}, whose core operation is to find the merge that brought a
given commit into the specified ref(s).  It has various options that control
how information about the merge is displayed.")
      (license license:gpl2+))))

(define-public git-imerge
  (package
    (name "git-imerge")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mhagger/git-imerge")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vi1w3f0yk4gqhxj2hzqafqq28rihyhyfnp8x7xzib96j2si14a4"))))
    (build-system gnu-build-system)
    (arguments
     `(#:tests? #f                      ; only manual test scripts
       #:make-flags (list (string-append "DESTDIR=" %output)
                          "PREFIX=")
       #:phases
       (modify-phases %standard-phases
         (delete 'configure)
         (add-before 'install 'patch-git
           (lambda* (#:key inputs #:allow-other-keys)
             (let ((git (search-input-file inputs "/bin/git")))
               (substitute* "git-imerge"
                 (("'git'") (string-append "'" git "'"))))))
         (add-after 'install 'wrap-script
           (lambda* (#:key outputs #:allow-other-keys)
             (wrap-program (string-append (assoc-ref outputs "out")
                                          "/bin/git-imerge")
               `("GUIX_PYTHONPATH" ":" prefix
                 (,(getenv "GUIX_PYTHONPATH")))))))))
    (inputs (list bash-minimal git python-wrapper))
    (home-page "https://github.com/mhagger/git-imerge")
    (synopsis "Incremental merge for Git")
    (description "This Git extension defines a subcommand, @code{imerge},
which performs an incremental merge between two branches.  Its two primary
design goals are to reduce the pain of resolving merge conflicts by finding
the smallest possible conflicts and to allow a merge to be saved, tested,
interrupted, published, and collaborated on while in progress.")
    (license license:gpl2+)))

(define-public go-github-com-git-lfs-wildmatch-v2
  (package
    (name "go-github-com-git-lfs-wildmatch-v2")
    (version "2.0.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/git-lfs/wildmatch")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0yg6d77d5l6v7cd8vr00y68z9aqb8qs4lidv0hkqh4fvz0ggvpln"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/git-lfs/wildmatch/v2"))
    (home-page "https://github.com/git-lfs/wildmatch")
    (synopsis "Go implementation of Git's wildmatch")
    (description
     "This package is an implementation of Git's wildmatch.c-style pattern
matching.")
    (license license:expat)))

(define-public git-lfs
  (package
    (name "git-lfs")
    (version "3.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/git-lfs/git-lfs")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0c3w392bgiw1s9dcxn5qdb7v3w4lb9i021i7lrlfxdbm90zqhjfh"))))
    (build-system go-build-system)
    (arguments
     (list
      #:embed-files #~(list "children" "nodes" "text")
      #:import-path "github.com/git-lfs/git-lfs/v3"
      #:install-source? #f
      #:test-flags #~(list "-skip" "TestHistoryRewriterUpdatesRefs")
      #:phases
      #~(modify-phases %standard-phases
          ;; Only build the man pages if ruby-asciidoctor is available.
          #$@(if (this-package-native-input "ruby-asciidoctor")
                 #~((add-before 'build 'man-gen
                      ;; Without this, the binary generated in 'build
                      ;; phase won't have any embedded usage-text.
                      (lambda _
                        (with-directory-excursion "src/github.com/git-lfs/git-lfs/v3"
                          (invoke "make" "mangen"))))
                    (add-after 'build 'build-man-pages
                      (lambda _
                        (with-directory-excursion "src/github.com/git-lfs/git-lfs/v3"
                          (invoke "make" "man"))))
                    (add-after 'install 'install-man-pages
                      (lambda* (#:key outputs #:allow-other-keys)
                        (with-directory-excursion "src/github.com/git-lfs/git-lfs/v3/man"
                          (for-each
                           (lambda (manpage)
                             (install-file manpage
                                           (string-append #$output "/share/man/man1")))
                           (find-files "." "^git-lfs.*\\.1$"))))))
                 #~())
          (add-after 'install 'rename-binary
            (lambda _
              (with-directory-excursion (string-append #$output "/bin")
                (rename-file "v3" "git-lfs")))))))
    (native-inputs
     (append (list git-minimal/pinned
                   go-github-com-avast-retry-go
                   go-github-com-dpotapov-go-spnego
                   go-github-com-git-lfs-gitobj-v2
                   go-github-com-git-lfs-go-netrc
                   go-github-com-git-lfs-pktline
                   go-github-com-git-lfs-wildmatch-v2
                   go-github-com-golang-groupcache
                   go-github-com-jmhodges-clock
                   go-github-com-klauspost-compress
                   go-github-com-leonelquinteros-gotext
                   go-github-com-mattn-go-isatty
                   go-github-com-olekukonko-ts
                   go-github-com-pkg-errors
                   go-github-com-rubyist-tracerx
                   go-github-com-spf13-cobra
                   go-github-com-ssgelm-cookiejarparser
                   go-github-com-stretchr-testify
                   go-github-com-xeipuuv-gojsonschema
                   go-golang-org-x-net
                   go-golang-org-x-sync
                   go-golang-org-x-sys)
             ;; make `ronn` available during build for man page generation
             (if (supported-package? ruby-asciidoctor/minimal)
                 (list ronn-ng ruby-asciidoctor/minimal)
                 '())))
    (home-page "https://git-lfs.com/")
    (synopsis "Git extension for versioning large files")
    (description
     "Git Large File Storage (LFS) replaces large files such as audio samples,
videos, datasets, and graphics with text pointers inside Git, while storing the
file contents on a remote server.")
    (license license:expat)))

(define-public lfs-s3
  (package
    (name "lfs-s3")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/nicolas-graves/lfs-s3")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pbzwwj4nl8arm1ilcmp97r9dldip7m9jqqavy80k3drwjbx63h3"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/nicolas-graves/lfs-s3"))
    (inputs (list git-lfs))
    (propagated-inputs
     (list go-github-com-aws-aws-sdk-go-v2
           go-github-com-aws-aws-sdk-go-v2-config
           go-github-com-aws-aws-sdk-go-v2-feature-s3-manager
           go-github-com-aws-aws-sdk-go-v2-service-s3
           go-github-com-aws-smithy-go
           go-github-com-klauspost-compress))
    (home-page "https://git.sr.ht/~ngraves/lfs-s3/")
    (synopsis "Git extension for versioning large files in S3")
    (description
     "This package provides a custom transfer agent for Git LFS, allowing
plain S3 bucket usage as remote storage for media files. This package uses a
standalone agent instead of a server.")
    (license license:expat)))

(define-public git-open
  (package
    (name "git-open")
    (version "2.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/paulirish/git-open")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11n46bngvca5wbdbfcxzjhjbfdbad7sgf7h9gf956cb1q8swsdm0"))))
    (build-system copy-build-system)
    (inputs
     (list bash-minimal xdg-utils))
    (arguments
     `(#:phases
       (modify-phases %standard-phases
         (add-after 'install 'wrap-program
           (lambda* (#:key outputs inputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out"))
                   (xdg-utils (assoc-ref inputs "xdg-utils")))
               (wrap-program (string-append out "/bin/git-open")
                 `("PATH" ":" prefix (,(string-append xdg-utils "/bin"))))))))
       #:install-plan
       '(("git-open" "bin/git-open"))))
    (home-page "https://github.com/paulirish/git-open")
    (synopsis "Open a Git repository's homepage from the command-line")
    (description
     "@code{git open} opens the repository's website from the command-line,
guessing the URL pattern from the @code{origin} remote.")
    (license license:expat)))

(define-public tla
  (package
    (name "gnu-arch")
    (version "1.3.5")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://ftp.gnu.org/old-gnu/gnu-arch/"
                                  "tla-" version ".tar.gz"))
              (sha256
               (base32
                "01mfzj1i6p4s8191cgd5850hds1zls88hkf9rb6qx1vqjv585aj0"))
              (modules '((guix build utils)))
              (snippet
               '(begin
                  ;; In tar 1.32, '--preserve' is ambiguous and leads to an
                  ;; error, so address that.
                  (substitute* "src/tla/libarch/archive.c"
                    (("\"--preserve\"")
                     "\"--preserve-permissions\""))))))
    (build-system gnu-build-system)
    (arguments
     (list #:phases #~(modify-phases %standard-phases
                        (replace 'configure
                          (lambda _
                            (chdir "src")

                            (mkdir "=build")
                            (chdir "=build")

                            ;; For libneon's 'configure' script.
                            ;; XXX: There's a bundled copy of neon.
                            (setenv "CONFIG_SHELL" (which "sh"))

                            (invoke "../configure" "--prefix" #$output
                                    "--config-shell" (which "sh")
                                    "--with-posix-shell" (which "sh")
                                    "--with-cc" "gcc"))))

           ;; There are build failures when building in parallel.
           #:parallel-build? #f
           #:parallel-tests? #f

           #:test-target "test"))
    (native-inputs
     (list gcc-10 which))
    (synopsis "Historical distributed version-control system")
    (description
     "GNU Arch, aka. @code{tla}, was one of the first free distributed
version-control systems (DVCS).  It saw its last release in 2006.  This
package is provided for users who need to recover @code{tla} repositories and
for historians.")
    (home-page "https://www.gnu.org/software/gnu-arch/")
    (license license:gpl2)))                      ;version 2 only

(define-public diff-so-fancy
  (package
    (name "diff-so-fancy")
    (version "1.4.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/so-fancy/diff-so-fancy")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0ck9v9dc9zm3wr1vdq96zwvv9szsbimyxvnd76q5l4vcb4iqnpy8"))))
    (inputs
     (list bash-minimal perl ncurses))
    (build-system copy-build-system)
    (arguments
     '(#:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'patch-lib-path
           (lambda* (#:key outputs #:allow-other-keys)
             (let ((lib (string-append (assoc-ref outputs "out") "/lib")))
               (substitute* "diff-so-fancy"
                 (("use lib.*$")
                  (string-append "use lib '" lib "';\n"))))))
         (add-after 'install 'symlink-executable
           (lambda* (#:key outputs inputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out"))
                   (ncurses (assoc-ref inputs "ncurses"))
                   (perl (assoc-ref inputs "perl")))
               (wrap-program (string-append out "/bin/diff-so-fancy")
                 `("PATH" ":" prefix (,(string-append ncurses "/bin")
                                      ,(string-append perl "/bin"))))))))
       #:install-plan
       '(("lib" "lib")
         ("diff-so-fancy" "bin/"))))
    (home-page "https://github.com/so-fancy/diff-so-fancy")
    (synopsis "Makes diffs more human friendly and readable")
    (description
     "@code{diff-so-fancy} strives to make your diffs human readable instead
of machine readable.  This helps improve code quality and helps you spot
defects faster.")
    (license license:expat)))

(define-public gita
  (package
    (name "gita")
    (version "0.16.7.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/nosarthur/gita")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "118dzmjgml0c32yllr2178ash2hvgn201i463bv4y0qbywajm9ax"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--ignore" "tests/test_main.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (invoke (string-append
                       #$(this-package-native-input "git-minimal") "/bin/git")
                      "init")))
          (add-after 'install 'install-shell-completions
            (lambda _
              (let* ((out #$output)
                     (bash-completion (string-append out "/etc/bash_completion.d"))
                     (zsh-completion (string-append out "/etc/zsh/site-functions")))
                (mkdir-p bash-completion)
                (copy-file "auto-completion/bash/.gita-completion.bash"
                           (string-append bash-completion "/gita"))
                (mkdir-p zsh-completion)
                (copy-file "auto-completion/zsh/.gita-completion.zsh"
                           (string-append zsh-completion "/_gita"))))))))
    (native-inputs
     (list git-minimal/pinned ;for tests
           python-pytest
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-argcomplete))
    (home-page "https://github.com/nosarthur/gita")
    (synopsis "Command-line tool to manage multiple Git repos")
    (description "This package provides a command-line tool to manage
multiple Git repos.

This tool does two things:
@itemize
@item display the status of multiple Git repos such as branch, modification,
commit message side by side
@item (batch) delegate Git commands/aliases from any working directory
@end itemize

If several repos are related, it helps to see their status together.")
    (license license:expat)))

(define-public ghq
  (package
    (name "ghq")
    (version "1.7.1")
    (home-page "https://github.com/x-motemen/ghq")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url home-page)
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0ai3klp3fm5r0idnml5pm55wcvkav3w0s11snlmr0ab1ki8m9sg5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/x-motemen/ghq"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'install-completions
            (lambda* (#:key outputs import-path #:allow-other-keys)
              (let* ((out #$output)
                     (bash-completion (string-append out "/etc/bash_completion.d"))
                     (zsh-completion (string-append out "/share/zsh/site-functions")))
                (with-directory-excursion (string-append "src/" import-path)
                  (mkdir-p bash-completion)
                  (copy-file "misc/bash/_ghq"
                             (string-append bash-completion "/ghq"))
                  (mkdir-p zsh-completion)
                  (copy-file "misc/zsh/_ghq"
                             (string-append zsh-completion "/_ghq")))))))))
    (native-inputs
     (list git-minimal/pinned))
    (inputs
     (list go-github-com-mattn-go-isatty
           go-github-com-motemen-go-colorine
           go-github-com-saracen-walker
           go-github-com-songmu-gitconfig
           go-github-com-urfave-cli-v2
           go-golang-org-x-net
           go-golang-org-x-sync
           go-golang-org-x-text))
    (synopsis "Manage remote repository clones")
    (description
     "@code{ghq} provides a way to organize remote repository clones, like
@code{go get} does.  When you clone a remote repository by @code{ghq get}, ghq
makes a directory under a specific root directory (by default @file{~/ghq})
using the remote repository URL's host and path.")
    (license license:expat)))

(define-public tkrev
  (package
    (name "tkrev")
    (version "9.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "mirror://sourceforge/tkcvs/tkrev_" version ".tar.gz"))
       (sha256
        (base32 "0bpfbhkngzmwy476mfc69mkd94l0m2wxznrn0qzd81s450yxjw2q"))))
    (build-system gnu-build-system)
    (arguments
     `(#:phases
       (modify-phases %standard-phases
         (delete 'configure)
         (delete 'build)
         (replace 'install
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (bin (string-append out "/bin")))
               (invoke "wish" "doinstall.tcl" "-nox" out)
               (install-file "contrib/tkdirdiff" bin))))
         (add-after 'install 'wrap-programs
           (lambda* (#:key outputs #:allow-other-keys)
             (for-each
               (lambda (file)
                 (wrap-program (string-append (assoc-ref outputs "out")
                                              "/bin/" file)
                   `("PATH" ":" prefix (,(dirname (which "wish"))))))
               '("tkdiff"
                 "tkdirdiff"
                 "tkrev")))))
       #:tests? #f))
    (inputs
     (list bash-minimal tk))
    (home-page "https://tkcvs.sourceforge.io")
    (synopsis "Graphical interface to CVS, Subversion, Git, and RCS")
    (description
     "TkRev (formerly TkCVS) is a Tcl/Tk-based graphical interface to the CVS,
Subversion and Git configuration management systems.  It will also help with
RCS.  It shows the status of the files in the current working directory, and
has tools for tagging, merging, checking in/out, and other user operations.
TkDiff is included for browsing and merging your changes.")
    (license license:gpl2+)))

(define-public qgit
  (package
    (name "qgit")
    (version "2.13")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/tibirna/qgit")
                     (commit (string-append "qgit-" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0di205cy97qdfgwnmzscw0ar7i734gmqjxz1lyfdrfhwhwapmv44"))))
    (build-system qt-build-system)
    (arguments
     (list #:qtbase qtbase
           #:tests? #f)) ;no tests
    (propagated-inputs
     (list git))
    (inputs
     (list qt5compat
           qtwayland))
    (home-page "https://github.com/tibirna/qgit")
    (synopsis "Graphical front-end for git")
    (description
     "Qgit is a graphical front-end for git, with features to:
@itemize
@item view revisions, diffs, files history, files annotation and archive tree,
@item commit changes visually cherry picking modified files,
@item apply or save patch series from selected commits, drag and drop commits,
@item associate commands sequences, scripts and anything else executable to a
 custom action,
@item push/pop commits,
@item apply/save/create patches
@item and cherry pick single modified files.
@end itemize")
    (license license:gpl3+)))

(define-public git-filter-repo
  (package
    (name "git-filter-repo")
    (version "2.47.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/newren/git-filter-repo")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "15gwl1gax7rxwjd7q4az25xc1wmmxd1f5q63wkv4n9dab6i4ighx"))
       ;; Modified from <https://github.com/newren/git-filter-repo/pull/477>.
       ;; Used with 'unpack-git-source phase.
       (patches
        (search-patches "git-filter-repo-2.38.0-generate-doc.patch"
                        "git-filter-repo-2.47.0-dont-crash-on-multiline-stuff.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:modules
      '(((guix build gnu-build-system) #:prefix gnu:)
        (guix build pyproject-build-system)
        (guix build utils)
        (srfi srfi-26))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'unpack 'unpack-git-source
            (lambda _
              (let* ((old-path (getcwd))
                     (doc-source (string-append old-path "/Documentation")))
                (mkdir-p "git-source")
                (chdir "git-source")
                ((assoc-ref %standard-phases 'unpack)
                 #:source
                 #+(package-source (this-package-native-input "git-minimal")))
                (for-each
                 (cut install-file <> doc-source)
                 (find-files "." "asciidoc\\.conf\\.in$|manpage.*\\.xsl$"))
                ;; These attributes are probably not needed.
                (with-directory-excursion doc-source
                  (substitute* "asciidoc.conf.in"
                    (("@GIT_(VERSION|DATE)@") ""))
                  (rename-file "asciidoc.conf.in" "asciidoc.conf"))
                (chdir old-path)
                (delete-file-recursively "git-source"))))
          (add-after 'unpack-git-source 'fix-t9391
            (lambda* (#:key inputs native-inputs #:allow-other-keys)
              (substitute* "t/t9391-filter-repo-lib-usage.sh"
                (("/bin/bash")
                 (search-input-file (or native-inputs inputs) "/bin/bash")))))
          (add-before 'build 'set-pythondir
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (substitute* "Makefile"
                (("(pythondir = ).*" _ pre)
                 (string-append pre (site-packages inputs outputs))))))
          (add-after 'build 'build-doc
            (lambda _
              (invoke "make" "doc"
                      (string-append "prefix=" #$output)
                      (string-append "VERSION=" #$version))))
          (add-after 'install 'install-doc
            (lambda _
              (let ((man1 (string-append #$output "/share/man/man1")))
                (copy-recursively "Documentation/man1" man1))))
          (add-after 'install-doc 'compress-documentation
            (assoc-ref gnu:%standard-phases 'compress-documentation))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "t/run_tests")))))))
    (native-inputs
     (list asciidoc
           docbook-xsl
           git-minimal/pinned
           libxml2                        ;for XML_CATALOG_FILES
           xmlto
           perl
           python-setuptools
           python-setuptools-scm
           rsync))
    (inputs (list python))                ;for the shebang
    (home-page "https://github.com/newren/git-filter-repo")
    (synopsis "Quickly rewrite Git repository history")
    (description
     "@command{git filter-repo} is a versatile tool for rewriting history,
which roughly falls into the same space of tool like git filter-branch but
with more capabilities.  @command{git filter-repo} is now recommended by the
Git project instead of @command{git filter-branch}.")
    (license (list license:expat ;; Main license.
                   license:gpl2)))) ;; For test harness.

(define-public gitleaks
  (package
    (name "gitleaks")
    (version "8.30.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gitleaks/gitleaks")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04qx06wxrdp8g27r80ghqcm8klcskrpcsn9671z5aw0rdfgg9r4p"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/zricethezav/gitleaks/v8"
      #:build-flags
      #~(list (string-append "-ldflags=-X github.com/zricethezav/gitleaks/"
                             "v8/version.Version=v"
                             #$version))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'rename-binary
            (lambda _
              (with-directory-excursion #$output
                (rename-file "bin/v8" "bin/gitleaks")))))))
    (native-inputs
     (list git-minimal
           go-github-com-bobusumisu-aho-corasick
           go-github-com-charmbracelet-lipgloss
           go-github-com-fatih-semgroup
           go-github-com-gitleaks-go-gitdiff
           go-github-com-google-go-cmp
           go-github-com-h2non-filetype
           go-github-com-hashicorp-go-version
           go-github-com-lucasjones-reggen
           go-github-com-masterminds-sprig-v3
           go-github-com-mholt-archives
           go-github-com-rs-zerolog
           go-github-com-spf13-cobra
           go-github-com-spf13-viper
           go-github-com-stretchr-testify
           go-github-com-wasilibs-go-re2
           go-golang-org-x-exp))
    (home-page "https://github.com/gitleaks/gitleaks")
    (synopsis "Secret scanner for files and git repositories")
    (description
     "Gitleaks is a tool for detecting secrets like passwords, API keys,
and tokens in git repos, files, and whatever else you wanna throw at it
via stdin.")
    (license license:expat)))

(define-public gitlint
  (package
    (name "gitlint")
    (version "0.19.1")
    (source (origin
              (method url-fetch)
              ;; the gitlint-core pypi package contains the actual gitlint
              ;; code; the gitlint package only pulls in gitlint-core with
              ;; stricter dependency versioning
              (uri (pypi-uri "gitlint_core" version))
              (sha256
               (base32
                "14lrlbdbnm1biczd54iymbgi5k02hnxmxxh3kr5650gm7yq7gybv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;not included in PyPI, see pyproejct.toml
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'loosen-requirements
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "gitlint/shell.py"
                (("'git'") (string-append
                            "'"
                            (search-input-file inputs "bin/git")
                            "'"))
                ;; force using subprocess instead of sh so git does not need
                ;; to be a propagated input
                (("if USE_SH_LIB") "if False")))))))
    (native-inputs
     (list python-hatch-vcs
           python-hatchling))
    (inputs
     (list git python-arrow python-click python-sh))
    (home-page "https://jorisroovers.com/gitlint/")
    (synopsis "Linting Git commit messages")
    (description
     "Gitlint is a Git commit message linter written in Python: it checks your
commit messages for style.")
    (license license:expat)))

(define-public git-extras
  (package
    (name "git-extras")
    (version "7.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tj/git-extras")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yrnzhf7z21rrirw55vm9rwaliy4hib3qsibf0y8gs4gsv0lnr06"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; XXX: Tests require additional setup with Pytest, see
      ;; <.github/workflows/ci.yml>.
      #:tests? #f
      #:make-flags
      #~(list (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          ;; No configure script, build process, or tests.
          (delete 'bootstrap)
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (add-after 'unpack 'hardcode-dependency-paths
            (lambda* (#:key inputs #:allow-other-keys)
              ;; Write to and copy from temporary file to prevent
              ;; "make: bash: Argument list too long" errors.
              (let* ((temp-file (mkstemp! "temp-file.XXXXXX"))
                     (temp-filename (port-filename temp-file)))
                (map (lambda (name)
                       (format temp-file "export PATH=$PATH:~a/bin~%"
                               (assoc-ref inputs name)))
                     (list "coreutils-minimal"
                           "curl"
                           "findutils"
                           "gawk"
                           "less"
                           "ncurses"
                           "procps"
                           "rsync"
                           "sed"
                           "util-linux"))
                ;; The Makefile injects helper scripts and functions into each
                ;; script. This substitution injects a PATH appending the bin
                ;; directory of each non-propagated input in order to minimize
                ;; the number of packages propagated to the profile.
                (substitute* "Makefile"
                  (("head -1 bin/\\$\\(COMMAND\\) > \\$\\(TEMPFILE\\); \\\\" line)
                   (string-append
                    line "\n"
                    "cat " temp-filename " >> $(TEMPFILE); \\")))))))))
    (propagated-inputs (list git))
    (inputs
     (list coreutils-minimal
           curl
           findutils
           gawk
           less
           ncurses
           procps
           rsync
           sed
           util-linux))
    (home-page "https://github.com/tj/git-extras")
    (synopsis "Additional Git utilities")
    (description "The git-extras package provides a collection of additional
git commands for repository metrics and summarization, commit and log editing,
developer workflow, and project and release management.")
    (license license:expat)))

(define-public ngit-cli
  (package
    (name "ngit-cli")
    (version "2.5.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://ngit.dev/ngit.git")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (patches
               (search-patches "ngit-cli-tests-libgit2-version.patch"))
              (sha256
               (base32
                "1k3h0rkm9zfpyzwvfp0aix3b8lphz1y5pb431jl2jg8wrarpf4bz"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      ;; Integration tests drive loopback network services, including an
      ;; external ngit-grasp binary; run only self-contained unit tests.
      #:cargo-test-flags ''("--lib" "--bins" "--benches" "--examples")
      ;; cargo-build-system checks packages[0] from `cargo metadata` when
      ;; deciding whether to run `cargo install`.  This workspace lists the
      ;; library-only test_harness package first, so force installing the root
      ;; package that provides the ngit and git-remote-nostr binaries.
      #:cargo-install-paths ''(".")
      #:phases
      #~(modify-phases %standard-phases
          ;; Replace the bare "git" command names (and the self-referential
          ;; "ngit" one) with absolute store references so that ngit never
          ;; resolves these executables through the ambient $PATH.
          (add-after 'unpack 'hardcode-executable-paths
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let ((git (search-input-file inputs "bin/git"))
                    (ngit (string-append (assoc-ref outputs "out")
                                         "/bin/ngit")))
                (substitute* '("src/bin/ngit/sub_commands/apply.rs"
                               "src/bin/ngit/sub_commands/list.rs"
                               "src/bin/ngit/sub_commands/pr_merge.rs")
                  (("Command::new\\(\"git\"\\)")
                   (string-append "Command::new(\"" git "\")")))
                (substitute* "src/bin/ngit/sub_commands/init.rs"
                  (("let command = \"git\";")
                   (string-append "let command = \"" git "\";"))
                  (("let command = \"ngit\";")
                   (string-append "let command = \"" ngit "\";"))))))
          ;; The invocation sites above use absolute store paths, but two
          ;; lookups still go by name:
          ;;   - git finds the `git-remote-nostr' remote helper on $PATH;
          ;;   - the credentials callback that ngit's shared library
          ;;     installs (src/lib/fetch.rs, push.rs, list.rs) makes git2
          ;;     run `sh -c "git credential-<name> get"'.  That command is
          ;;     built in the git2 crate, not in ngit, so the substitution
          ;;     above cannot reach it.
          ;; Prepend the directories that provide those programs.
          (add-after 'install 'wrap-programs
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (git (dirname (search-input-file inputs "bin/git")))
                     (bash (dirname (search-input-file inputs "bin/bash"))))
                ;; ngit-cli's bin provides git-remote-nostr, git's bin
                ;; provides `git', and bash's bin provides `sh'.  Prepend
                ;; (not replace) so the caller's PATH stays: git invokes
                ;; user-configured programs by name (credential helpers,
                ;; askpass, hooks, editors, filters)--which replacing PATH
                ;; would break.
                (wrap-program (string-append bin "/ngit")
                  `("PATH" ":" prefix (,bin ,git ,bash)))
                ;; git-remote-nostr gets no entry for ngit-cli's bin: git
                ;; already found it, and it never looks up itself or a
                ;; sibling.  git's and bash's bins are here for the `git'
                ;; and `sh' that the credential invocation needs.
                (wrap-program (string-append bin "/git-remote-nostr")
                  `("PATH" ":" prefix (,git ,bash)))))))))
    (inputs
     (cons* bash-minimal git-minimal libgit2-1.9 libsecp256k1 libssh2
            openssl zlib
            (cargo-inputs/adjusted 'ngit-cli)))
    (native-inputs
     (list pkg-config))
    (synopsis "Put Git and collaboration metadata on Nostr")
    (description
     "This package provides a way to store git metadata on Nostr
(including collaboration stuff like PRs, issues, statuses, ...).")
    (home-page "https://gitworkshop.dev/danconwaydev.com/ngit")
    (license license:expat)))

(define-public git-quick-stats
  (package
    (name "git-quick-stats")
    (version "2.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/git-quick-stats/git-quick-stats")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1sx6idfl0s88xx5wd39cg1540hzkh7p6yad0l56qnf9v2i38hra1"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:test-target "test"
      #:tests? #f ;Tests require interactive terminal
      #:make-flags #~(list (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'install 'wrap-program
            (lambda _
              (wrap-program (string-append #$output "/bin/git-quick-stats")
                '("PATH" ":" prefix
                  #$(map (lambda (x)
                          (file-append (cadr x) "/bin"))
                        (package-inputs this-package)))))))))
    (native-inputs (list which))
    (inputs (list bash-minimal
                  coreutils-minimal
                  gawk
                  git-minimal/pinned
                  grep
                  ncurses
                  util-linux))
    (home-page "https://git-quick-stats.sh")
    (synopsis "Access various statistics in git repositories")
    (description
     "Any git repository may contain tons of information about commits,
contributors, and files.  Extracting this information is not always trivial,
mostly because there are a gazillion options to a gazillion git commands.
This package provides a cleaner interface to access this information.")
    (license license:expat)))

(define-public hut
  (package
    (name "hut")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.sr.ht/~xenrox/hut")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0q8g43szgj16jhhzj1y362a85cxmrf6kmy0czrgjhlp5xirnmcbm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "git.sr.ht/~xenrox/hut"
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                ;; The flags are copied from (guix build go-build-system).
                (setenv "CGO_LDFLAGS" "-s -w")
                (invoke "make" "all" "GOFLAGS=-v -x"))))
          (replace 'install
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (invoke "make" "install"
                        (string-append "PREFIX=" #$output))))))
      #:test-flags #~(list "-vet=off")))
    (native-inputs
     (list scdoc))
    (inputs
     (list go-codeberg-org-emersion-go-scfg
           go-git-sr-ht-emersion-gqlclient
           go-github-com-dustin-go-humanize
           go-github-com-google-shlex
           go-github-com-juju-ansiterm
           go-github-com-spf13-cobra
           go-golang-org-x-term))
    (home-page "https://git.sr.ht/~xenrox/hut")
    (synopsis "CLI tool for sr.ht")
    (description "@command{hut} is a CLI tool for
@uref{https://sr.ht/~sircmpwn/sourcehut/, sr.ht}.  It helps you interact with
sr.ht's public services:
@table @asis
@item builds
submit and manage build jobs
@item git
create, and manage git repositories and artifacts
@item hg
list Mercurial repositories
@item lists
manage mailing lists and patches
@item meta
manage PGP, and SSH keys
@item pages
publish and manage hosted websites
@item paste
create and manage pastes
@item todo
create and manage trackers, tickets
@item graphql
interact with GraphQL APIs directly
@end table")
    (license license:agpl3)))

(define-public commit-patch
  (package
    (name "commit-patch")
    (version "2.6.2")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://github.com/caldwell/commit-patch/releases/download/"
                    version "/commit-patch-" version ".tar.gz"))
              (sha256
               (base32
                "0v11vjyisk243zi0ym90bnqb229j7iaqx1lwqdkszxzn1yxwq4ck"))))
    (build-system copy-build-system)
    (arguments
     (list #:phases #~(modify-phases %standard-phases
                        (add-after 'unpack 'fix-paths
                          (lambda* (#:key inputs #:allow-other-keys)
                            (patch-shebang "commit-patch"))))
           #:install-plan ''(("commit-patch" "bin/")
                             ("commit-patch-buffer.el"
                              "share/emacs/site-lisp/"))))
    (inputs (list perl))
    (propagated-inputs (list patchutils))
    (synopsis "Commit parts of changes to VCS repositories")
    (description
     "commit-patch is a utility that lets you check in select portions of a
file into Darcs, Git, Mercurial, Bazaar, Subversion, or CVS repositories.  It
comes as a command line app and also an Emacs interface.")
    (home-page "https://porkrind.org/commit-patch/")
    (license license:gpl2+)))

(define-public git-sizer
  (package
    (name "git-sizer")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/github/git-sizer")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b4sl4djnfaxwph41y4bh9yal4bpd1nz4403ryp7nzna7h2x0zis"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/github/git-sizer"
      #:test-flags
      ;; TestExec and TestSubmodule require a copy of the Git repository.
      #~(list "-skip" "TestExec|TestSubmodule")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-paths
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* '("src/github.com/github/git-sizer/git/git.go")
                (("gitBin, err := findGitBin\\(\\)")
                 (string-append "gitBin := \""
                                (search-input-file inputs "bin/git")
                                "\"\n\tvar err error")))
              (substitute* '("src/github.com/github/git-sizer/git_sizer_test.go")
                (("bin/git-sizer")
                 (string-append #$output "/bin/git-sizer"))))))))
    (inputs
     (list git-minimal))
    (native-inputs
     (list go-github-com-cli-safeexec
           go-github-com-pmezard-go-difflib
           go-github-com-spf13-pflag
           go-github-com-stretchr-testify
           go-go-uber-org-goleak
           go-golang-org-x-sync
           go-gopkg-in-yaml-v3))
    (home-page "https://github.com/github/git-sizer")
    (synopsis "Analyze size of a Git repo")
    (description "Compute various size metrics for a Git repository, flagging
those that might cause problems or inconvenience.")
    (license license:expat)))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above by existing packages with similar
;;; functionality or similar names.
;;;
