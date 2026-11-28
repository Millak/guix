;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2013, 2014, 2015 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2014, 2015 Mark H Weaver <mhw@netris.org>
;;; Copyright © 2015 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2017-2024 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2017 Leo Famulari <leo@famulari.name>
;;; Copyright © 2018 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2018, 2020 Marius Bakke <mbakke@fastmail.com>
;;; Copyright © 2020 Mark Wielaard <mark@klomp.org>
;;; Copyright © 2020 Michael Rohleder <mike@rohleder.de>
;;; Copyright © 2021 Leo Le Bouter <lle-bout@zaclys.net>
;;; Copyright © 2021 Maxime Devos <maximedevos@telenet.be>
;;; Copyright © 2022 Daniel Maksymow <daniel.maksymow@tuta.io>
;;; Copyright © 2023, 2024 Janneke Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2024 Zheng Junjie <873216071@qq.com>
;;; Copyright © 2025 John Kehayias <john.kehayias@protonmail.com>
;;; Copyright © 2025 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2025, 2026 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2025, 2026 Artyom V. Poptsov <poptsov.artyom@gmail.com>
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

(define-module (gnu packages elf)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system gnu)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages digest)
  #:use-module (gnu packages docbook)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages gawk)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages logging)
  #:use-module (gnu packages m4)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages sphinx)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages textutils)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages xml)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26))

(define-public chrpath
  (package
    (name "chrpath")
    (version "0.18")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://codeberg.org/pere/chrpath")
                    (commit (string-append "release_" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0n7fp6xm660m8inaadlblh7zr8izyc3x39bfdqi6rj1kn0vmzra6"))))
    (build-system gnu-build-system)
    (native-inputs (list automake autoconf))
    (home-page "https://codeberg.org/pere/chrpath")
    (synopsis "Utility for editing the RPATH or RUNPATH of ELF binaries")
    (description "@code{chrpath} allows listing, changing or removing the
dynamic library load path (RPATH and RUNPATH) of compiled programs and
libraries.")
    (license license:gpl2+)))

(define-public elfio
  ;; Version 3.12 was released in in 2023 and the upstream has a lot of
  ;; changes (including bug fixes) since then.
  (let ((commit "660e90514a2e80fba1c55f2cee07bbeda3d1c601")
        (revision "0"))
    (package
      (name "elfio")
      (version (git-version "3.12" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url "https://github.com/serge1/ELFIO")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "003yi02bnv02083ygq5s2swnq5drw2ablm0vkya3qnf9bqn8x8ky"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags #~(list "-DELFIO_BUILD_TESTS=ON")))
      (native-inputs (list googletest))
      (home-page "https://elfio.sourceforge.net/")
      (synopsis "Header-only C++ library for reading and generating ELF files")
      (description "@code{elfio} and @code{ario} are robust, header-only C++
libraries designed to make binary file and archive manipulation effortless,
efficient, and portable.  Allows listing, changing or removing the dynamic
library load path (@code{RPATH} and @code{RUNPATH}) of compiled programs and
libraries.")
      (license license:expat))))

(define-public elfutils
  (package
    (name "elfutils")
    (version "0.192")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://sourceware.org/elfutils/ftp/"
                                  version "/elfutils-" version ".tar.bz2"))
              (sha256
               (base32
                "1d0nnkm59pwi9hrr28w0ifb6smldrjk6rn33kcgs3ar4msz9jq31"))
              (patches (search-patches "elfutils-tests-ptrace.patch"))))
    (build-system gnu-build-system)

    ;; Separate programs because that's usually not what elfutils users want,
    ;; and because they duplicate what Binutils provides (but are named
    ;; differently, using the eu- prefix and can be installed in parallel).
    (outputs '("out"                           ; libelf.so, elfutils/*.h, etc.
               "bin"))                         ; eu-nm, eu-objdump, etc.

    (arguments
     ;; Programs don't have libelf.so in their RUNPATH and libraries don't
     ;; know where to find each other.
     `(#:configure-flags (list (string-append "LDFLAGS=-Wl,-rpath="
                                              (assoc-ref %outputs "out")
                                              "/lib")
                               "--disable-static"
                               ;; TODO: Enable the debuginfo server.  It
                               ;; increases the closure size significantly
                               ;; and presents bootstrapping problems, so
                               ;; we disable it for now.  See
                               ;; https://issues.guix.gnu.org/38803 and
                               ;; https://sourceware.org/bugzilla/show_bug.cgi?id=25509
                               ;; for more information.
                               "--disable-libdebuginfod"
                               "--disable-debuginfod")

       ,@(if (target-hurd64?)
             '(#:make-flags '("core-file_no_Werror=yes"))
             '())

       ;; Disable tests on MIPS and PowerPC (without changing
       ;; the arguments list on other systems).
       ,@(if (any (cute string-prefix? <> (or (%current-target-system)
                                              (%current-system)))
                  '("mips" "powerpc"))
             '(#:tests? #f)
             '())

       #:phases
       ,#~(modify-phases %standard-phases
            ;; No reason has been found for this test to reliably fail on aarch64-linux.
            (add-after 'unpack 'disable-failing-aarch64-tests
              (lambda _
                (substitute* "tests/Makefile.in"
                  (("run-backtrace-native.sh") ""))
                #t))
            #$@(if (target-riscv64?)
                   #~((add-after 'unpack 'disable-failing-riscv64-test
                        (lambda _
                          (substitute* "tests/Makefile.in"
                            ;; dwfl_thread_getframes: No DWARF information found
                            (("run-backtrace-dwarf.sh") "")
                            ;; These tests have several errors:
                            ;; unknown program header entry type 0x70000003
                            ;; '.riscv.attributes' has unsupported type 1879048195
                            (("run-reverse-sections-self.sh") "")
                            (("run-strip-strmerge.sh") "")
                            (("run-elflint-self.sh") "")))))
                   #~())
            #$@(if (system-hurd?)
                   #~((add-after 'unpack 'skip-tests
                        (lambda _
                          (substitute* '("tests/elfstrtab.c"
                                         "tests/emptyfile.c")
                            (("elf_version \\(EV_CURRENT\\);" all)
                             "exit (77);"))
                          (substitute* '("tests/run-all-dwarf-ranges.sh"
                                         "tests/run-allfcts-multi.sh"
                                         "tests/run-attr-integrate-skel.sh"
                                         "tests/run-bug1-test.sh"
                                         "tests/run-copyadd-sections.sh"
                                         "tests/run-declfiles.sh"
                                         "tests/run-deleted.sh"
                                         "tests/run-dwarf-getmacros.sh"
                                         "tests/run-get-units-split.sh"
                                         "tests/run-native-test.sh"
                                         "tests/run-readelf-loc.sh"
                                         "tests/run-readelf-ranges.sh"
                                         "tests/run-unit-info.sh"
                                         "tests/run-varlocs.sh")
                            (("^#!.*" all)
                             (string-append all "exit 77;\n"))))))
                   #~()))))

    (native-inputs (list m4))
    (inputs (list xz zlib))
    (home-page "https://sourceware.org/elfutils/")
    (synopsis "Collection of utilities and libraries to handle ELF files and
DWARF data")
    (description
     "Elfutils is a collection of utilities and libraries to read, create and
modify Executable and Linkable Format (@dfn{ELF}) binary files, find and
handle Debugging With Arbitrary Record Formats (@dfn{DWARF}) debug data,
symbols, thread state and stacktraces for processes and core files on
GNU/Linux.  Elfutils includes @file{libelf} for manipulating ELF files,
@file{libdw} for inspecting DWARF data and process state and utilities like
@command{eu-stack} (to show backtraces), @command{eu-nm} (for listing symbols
from object files), @command{eu-size} (for listing the section sizes of an
object or archive file), @command{eu-strip} (for discarding symbols),
@command{eu-readelf} (to see the raw ELF file structures),
@command{eu-elflint} (to check for well-formed ELF files),
@command{eu-elfcompress} (to compress or decompress ELF sections), and more.")

    ;; Libraries are dual-licensed LGPLv3.0+ | GPLv2, and programs are GPLv3+.
    (license license:lgpl3+)))

(define-public libabigail
  (package
    (name "libabigail")
    (home-page "https://sourceware.org/libabigail/")
    (version "2.9")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://sourceware.org/pub/libabigail/"
                                  "libabigail-" version ".tar.xz"))
              (sha256
               (base32
                "0f6p86ispkiaxsqlqp9xdmhn0yjyagq1w7q94pd8m8h566m6pf5l"))))
    (build-system gnu-build-system)
    (arguments
     (list #:configure-flags #~(list "--disable-static"
                                     "--enable-bash-completion"
                                     "--enable-manual")
       #:make-flags #~(list "V=1")
       #:phases #~(modify-phases %standard-phases
                    (add-after 'unpack 'patch-source
                      (lambda _
                        (substitute* "build-aux/ltmain.sh"
                          ;; Don't add -specs=/usr/lib/rpm/redhat/redhat-hardened-ld
                          ;; to the GCC command line.
                          (("compiler_flags=\"-specs=.*")
                           "compiler_flags=\n"))))
                    (add-after 'build 'build-documentation
                      (lambda _
                        (invoke "make" "-C" "doc/manuals" "html-doc" "man" "info")))
                    (add-before 'check 'set-test-environment
                      (lambda _
                        (setenv "XDG_CACHE_HOME" "/tmp")))
                    (add-after 'install 'install-documentation
                      (lambda _
                        (invoke "make" "-C" "doc/manuals"
                                "install-man-and-info-doc")))
                    (add-after 'install-documentation 'install-bash-completion
                      (lambda _
                        (for-each (lambda (file)
                                    (install-file
                                     file (string-append #$output
                                                         "/share/bash-completion"
                                                         "/completions")))
                                  (find-files "bash-completion" ".*abi.*")))))))
    (native-inputs
     (list pkg-config texinfo python-sphinx python))
    (propagated-inputs
     (list elfutils ;libabigail.la says -lelf
           libxml2  ;in Requires.private of libabigail.pc
           xxhash))
    (synopsis "Analyze application binary interfaces (ABIs)")
    (description
     "@dfn{ABIGAIL} stands for the Application Binary Interface Generic
Analysis and Instrumentation Library.  It is a framework which aims at
helping developers and software distributors to spot ABI-related issues
like interface incompatibility in ELF shared libraries by performing a
static analysis of the ELF binaries at hand.")
    (license license:lgpl3+)))

(define-public libelf
  (package
    (name "libelf")
    (version "0.8.13")
    (source
     (origin
       (method url-fetch)
       (uri (list
             ;; As of May 2019, the original URL at mr511.de redirects to a
             ;; domain that doesn't resolve.  Use these two mirrors instead.
             (string-append "https://fossies.org/linux/misc/old/"
                            "libelf-" version ".tar.gz")
             (string-append "https://ftp.osuosl.org/pub/blfs/conglomeration/"
                            "libelf/libelf-" version ".tar.gz")))
       (sha256
        (base32
         "0vf7s9dwk2xkmhb79aigqm0x0yfbw1j0b9ksm51207qwr179n6jr"))))
    (build-system gnu-build-system)
    (arguments
     `(#:phases
       (modify-phases %standard-phases
         ;; This old 'configure' script doesn't support cross-compilation
         ;; well.  I.e., it fails to find the cross-compiler.  Also,
         ;; the old `configure' script doesn't support variables passed as
         ;; arguments.  A third problem is that config.sub is too old to
         ;; recognise aarch64 and powerpc64le.
         ;;
         ;; Solve this by regenerating the configure script and letting
         ;; autoreconf update 'config.sub'.  While 'config.sub' is updated
         ;; anyway, update 'config.guess' as well.
         (add-before 'bootstrap 'delete-configure
           (lambda* (#:key native-inputs inputs #:allow-other-keys)
             (delete-file "configure")
             (delete-file "config.sub")
             (delete-file "config.guess")
             (for-each (lambda (file)
                         (install-file
                          (string-append
                           (assoc-ref (or native-inputs inputs) "automake")
                           "/share/automake-"
                           ,(version-major+minor (package-version automake))
                           "/" file) "."))
                       '("config.sub" "config.guess")))))))
    (native-inputs
     (list autoconf
           ;; For up-to-date 'config.guess' and 'config.sub'
           automake))
    (home-page (string-append "https://web.archive.org/web/20181111033959/"
                              "http://www.mr511.de/software/english.html"))
    (synopsis "ELF object file access library")
    (description "Libelf is a C library to access ELF object files.")
    (license license:lgpl2.0+)))

(define-public libelfin
  ;; It is the version that is required by the ripes package.
  (let ((commit "c06ecb09c0d2145091119d15b911c54d2d378ea7")
        (revision "0"))
    (package
      (name "libelfin")
      (version (git-version "0.0.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url "https://github.com/mortbopet/libelfin")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1p81y84w7rbh5m5mipdma04iw2zd2gzf10bhdnsnmn1bmvq3srv1"))))
      (build-system gnu-build-system)
      (arguments
       (list
        ;; Tests seems to require specific versions of GCC to run.
        #:tests? #f
        #:make-flags #~(list "CXXFLAGS=-I../"
                             (string-append "PREFIX=" #$output))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'patch-makefile
              (lambda _
                (substitute* (list "Makefile"
                                   "elf/Makefile"
                                   "dwarf/Makefile")
                  (("-std=c\\+\\+0x") "-std=c++14"))))
            (add-after 'patch-makefile 'patch-sources
              (lambda _
                (substitute* "elf/mmap_loader.cc"
                  ;; Patch the file to use unbundled version of "cpp-mmaplib".
                  (("\"external/cpp-mmaplib/mmaplib.h\"") "<mmaplib.h>"))))
            (delete 'configure))))
      (native-inputs (list cpp-mmaplib python-minimal-wrapper))
      (home-page "https://github.com/mortbopet/libelfin")
      (synopsis "C++11 ELF/DWARF parser")
      (description "@code{libelfin} is a C++11 library for reading ELF
binaries and DWARFv4 debug information.")
      (license license:expat))))

;; This is a shared library version of libelf, currently only needed for ROCm
;; packages in (gnu packages rocm).
(define-public libelf-shared
  (package
    (inherit libelf)
    (arguments
      (substitute-keyword-arguments arguments
        ((#:make-flags flags #~'())
         #~(append #$flags '("CFLAGS=-fPIC")))))
    (properties `((hidden? . #t) ,@(package-properties libelf)))))

(define-public lief
  (package
    (name "lief")
    (version "1.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/lief-project/LIEF")
                     (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0yhs1x8nli5lhwiq383nnfv8ajgbdidcjckdls1j0zrmyf9kbfa2"))
              (modules '((guix build utils)))
              (snippet '(delete-file-recursively "third-party"))
              (patches (search-patches "lief-utfcpp-4.2.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DLIEF_OPT_EXTERNAL_EXPECTED=ON"
                   "-DLIEF_OPT_EXTERNAL_SPAN=ON"
                   "-DLIEF_EXTERNAL_SPDLOG=ON"
                   "-DLIEF_OPT_FROZEN_EXTERNAL=ON"
                   "-DLIEF_OPT_MBEDTLS_EXTERNAL=ON"
                   "-DLIEF_OPT_NLOHMANN_JSON_EXTERNAL=ON"
                   "-DLIEF_OPT_UTFCPP_EXTERNAL=ON"
                   "-DBUILD_SHARED_LIBS=ON")
           ;; The test suite is disabled by default, and requires to
           ;; download/extract a 350 MiB compressed archive of test data.
           #:tests? #f))
    (inputs
     (list frozen
           mbedtls-4.0     ;<https://github.com/lief-project/LIEF/issues/1381>
           nlohmann-json
           spdlog
           utfcpp))    ;<https://github.com/lief-project/LIEF/issues/1382>
    (propagated-inputs
     ;; Included in the include/LIEF/third-party headers.
     (list libexpected
           tcbrindle-span))
    (home-page "https://lief.re/")
    (synopsis "Library to instrument executable formats")
    (description "The @acronym{LIEF, Library to Instrument Executable Formats}
library can parse, modify and abstract ELF, PE, MachO and other formats.  It
provides an abstraction over common features like sections, symbols and entry
points.  This package provides the C/C++ API.  The table below lists its main
features in more details:
@table @asis
@item Parsing
LIEF can parse ELF, PE, MachO, COFF, OAT, DEX, VDEX, ART and provides a
user-friendly API to access their internals.

@item Modify
LIEF can be used to modify some parts of these formats (adding a section,
changing a symbol's name, etc.)

@item Abstract
Three formats have common features like sections, symbols, entry point, etc.  LIEF
factors them.

@item API
The LIEF API is available for C/C++ (this package), Python (@code{python-lief}),
and other languages.
@end table")
    (license license:asl2.0)))

(define-public lief-patchelf
  (package
    (inherit lief)
    (name "lief-patchelf")
    (outputs '("out" "precompiled" "sdk"))
    (arguments
     (substitute-keyword-arguments (package-arguments lief)
       ((#:imported-modules _ ''())
        `(,@%cargo-build-system-modules
          ,@%cmake-build-system-modules))
       ((#:modules _ ''())
        '(((guix build cargo-build-system) #:prefix cargo:)
          (guix build cmake-build-system)
          (guix build utils)
          (srfi srfi-1))) ;for append
       ((#:build-type _ ''())
        "Release")
       ((#:configure-flags flags ''())
        #~(append (list "-DLIEF_PYTHON_API=OFF" ;Separated into the python-lief package
                        "-DLIEF_RUST_API=ON"
                        (string-append "-DCMAKE_INSTALL_PREFIX="
                                       (assoc-ref %outputs "sdk")))
                  (delete "-DBUILD_SHARED_LIBS=ON"
                          #$flags)))
       ((#:phases phases '%standard-phases)
        (with-extensions (list (cargo-guile-json))
          #~(modify-phases #$phases
              (add-after 'configure 'prepare-cargo-build-system
                  (lambda args
                    (for-each (lambda (phase)
                                (format #t
                                        "Running cargo phase: ~a~%"
                                        phase)
                                (apply (assoc-ref
                                        cargo:%standard-phases
                                        phase) args))
                              '(prepare-rust-crates
                                unpack-rust-crates
                                configure
                                check-for-pregenerated-files
                                patch-cargo-checksums))))
                (add-after 'install 'finish-sdk-build
                  (lambda _
                    (chdir "../source")))
                (add-after 'finish-sdk-build 'use-guix-vendored-dependencies
                  (lambda _
                    ;; Delete Cargo.lock files, the cargo configure phase would do
                    ;; this, but the package is built from multiple directories.
                    (delete-file
                     "api/rust/crates/Cargo.lock")
                    (delete-file "tools/Cargo.lock")
                    (substitute* '("api/rust/crates/lief-ffi/Cargo.toml"
                                   "api/rust/crates/lief-ffigen/Cargo.toml")
                      (("git[^,]+,")
                       "")
                      (("branch[^,]+, (version.*)$" _ end)
                       end)
                      (("branch = \"([^\"]+)\"" _ branch)
                       (string-append "version = \""
                                      branch "\"")))
                    (substitute* "tools/lief-patchelf/Cargo.toml"
                      (("path = \"[^\"]+\"")
                       (string-append "version = \""
                                      #$(package-version
                                         this-package)
                                      "\"")))))
                (add-after 'use-guix-vendored-dependencies 'build-lief-ffigen
                  (lambda* (#:key cargo:cargo-build-flags
                            #:allow-other-keys #:rest args)
                    (chdir "api/rust/crates")
                    ;; Only build lief-ffigen, this is the prerequisite for
                    ;; everything else.
                    (apply (assoc-ref
                            cargo:%standard-phases
                            'build)
                           (append args
                                   (list
                                    #:cargo-build-flags '
                                    ("--release" "-p"
                                     "lief-ffigen"))))
                    (chdir "../../../")))
                (add-after 'build-lief-ffigen 'build-rust-precompiled
                  (lambda _
                    (setenv "RUSTFLAGS" "-l dylib=spdlog")
                    ;; First compile the C++ bridge files
                    (invoke "api/rust/crates/target/release/lief-ffigen"
                            "--output-dir" "cxx-bridge"
                            "--source-dir" "api/rust/crates/lief-ffi")
                    (substitute* '("api/rust/cmake-ffi/rust_cpp_bridge.cpp")
                      (("#include \"asm/config.hpp\"")
                       "#include <asm/config.hpp>"))
                    ;; Second, compile the results with CMake
                    (invoke "cmake"
                            "-GNinja"
                            "-S" "api/rust/cmake-ffi"
                            "-B" "cxx-bridge-build"
                            (string-append "-DLIEF_DIR=" #$output:sdk "/lib/cmake/LIEF/")
                            (string-append "-DLIEF_RUST_FFI_SRC=" (getcwd) "/cxx-bridge")
                            (string-append "-DCMAKE_CXX_FLAGS=-I" (getcwd) "/cxx-bridge")
                            "-DCMAKE_INSTALL_PREFIX=cxx-bridge-out")
                    (invoke "ninja" "-C" "cxx-bridge-build/")))
                (add-after 'build-rust-precompiled 'install-rust-precompiled
                  (lambda _
                    (install-file (string-append #$output:sdk
                                                 "/lib/libLIEF.a")
                                  (string-append #$output:precompiled
                                                 "/lib"))
                    (install-file
                     "cxx-bridge-build/liblief-sys.a"
                     (string-append #$output:precompiled
                                    "/lib"))))
                (add-after 'install-rust-precompiled 'build-patchelf
                  (lambda args
                    ;; The lief-ffi lib checks for some precompiled lief files,
                    ;; if not found it tries to download them from github.
                    (setenv "LIEF_RUST_PRECOMPILED"
                            #$output:precompiled)
                    (setenv "RUSTFLAGS"
                            (string-join (list "fmt"
                                               "mbedtls"
                                               "mbedcrypto"
                                               "mbedx509"
                                               "spdlog")
                                         " -l dylib="
                                         'prefix))
                    (chdir "tools")
                    (apply (assoc-ref
                            cargo:%standard-phases
                            'build) args)))
                (add-after 'build-patchelf 'install-patchelf
                  (lambda _
                    (install-file
                     "target/release/lief-patchelf"
                     (string-append #$output:out "/bin")))))))))
    (native-inputs (cons* rust
                          `(,rust "cargo")
                          (cargo-inputs 'lief-patchelf)))))

(define-public patchelf
  (package
    (name "patchelf")
    (version "0.18.0")
    (source (origin
             (method url-fetch)
             (uri (string-append
                   "https://github.com/NixOS/patchelf/releases/download/"
                   version
                   "/patchelf-" version ".tar.bz2"))
             (sha256
              (base32
               "02s7ap86rx6yagfh9xwp96sgsj0p6hp99vhiq9wn4mxshakv4lhr"))))
    (build-system gnu-build-system)
    (arguments
     '(#:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'fix-tests
           ;; Our GCC code ensures that RUNPATH is never empty, it includes
           ;; at least glibc/lib and gcc:lib/lib.
           (lambda* (#:key inputs #:allow-other-keys)
             (substitute* "tests/no-rpath.sh"
               ;; Disable checking for an empty runpath:
               (("^if test.*") "")
               ;; Find libgcc_s.so, which is necessary for the test:
               (("/xxxxxxxxxxxxxxx") (string-append (assoc-ref inputs "gcc:lib")
                                                    "/lib")))
             (substitute* "tests/replace-needed.sh"
               ;; This test assumes that only libc will be linked alongside
               ;; libfoo, but we also link libgcc_s.
               (("grep -v 'foo\\\\.so'") "grep -E 'libc.*\\.so'"))
             (substitute* "tests/set-empty-rpath.sh"
               ;; Binaries with empty RPATHs cannot run on Guix, because
               ;; we still need to find libgcc_s (see above).
               (("^\"\\$\\{SCRATCH\\}\"\\/simple.$") ""))
             ;; Skip this test for now.
             (substitute* "tests/Makefile.in"
               ((".*shared-rpath\\.sh \\.*") "")))))))
    (native-inputs
     `(("gcc:lib" ,gcc "lib")))
    (home-page "https://nixos.org/patchelf.html")
    (synopsis "Modify the dynamic linker and RPATH of ELF executables")
    (description
     "PatchELF allows the ELF \"interpreter\" and RPATH of an ELF binary to be
changed.")
    (license license:gpl3+)))

;; Newer patchelf may break binaries.  e.g. When setting RUNPATH for a Go
;; program.
;; See also: https://github.com/NixOS/patchelf/issues/482
(define-public patchelf-0.16
  (package
    (inherit patchelf)
    (name "patchelf")
    (version "0.16.1")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://github.com/NixOS/patchelf/releases/download/"
                    version
                    "/patchelf-" version ".tar.bz2"))
              (sha256
               (base32
                "0zdby3gpmm8q4735pviaq92zj41i2rdnhwhyrsb3sinc9hzmz4db"))))
    (arguments
     (substitute-keyword-arguments arguments
       ((#:phases phases '%standard-phases)
        #~(modify-phases #$phases
            (add-after 'fix-tests 'skip-empty-rpath-test
              (lambda _
                (substitute* "tests/set-empty-rpath.sh"
                  (("^\\$\\{SCRATCH\\}\\/simple.$") ""))))))))))

(define-public pax-utils
  (package
    (name "pax-utils")
    (version "1.3.9")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://anongit.gentoo.org/git/proj/pax-utils.git")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1ds0bjlivvqpm3kr8y9blawrkhn134zwng2zq6cdbh5xw87vqwg4"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:modules '((guix build meson-build-system)
                  (guix build utils)
                  (srfi srfi-26))
      #:configure-flags #~(list "-Dlddtree_implementation=sh")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'wrap-lddtree
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((needed-bin
                      (map (cut string-append <> "/bin")
                           (list #$(this-package-input "coreutils-minimal")
                                 #$(this-package-input "gawk")
                                 #$(this-package-input "sed")
                                 #$output)))
                     (PATH `("PATH" = (,@needed-bin))))
                (for-each (lambda (p)
                            (wrap-program
                                (search-input-file outputs
                                                   (string-append "bin/" p))
                              PATH))
                          (list "lddtree" "symtree"))))))))
    (native-inputs (list docbook-xsl xmlto))
    (inputs (list bash-minimal coreutils-minimal gawk sed))
    (home-page "https://wiki.gentoo.org/wiki/Hardened/PaX_Utilities")
    (synopsis "ELF integrity and security-focused utils")
    (description "The pax-utils package contains a small set of utilities
for performing mostly security checks on systems.  It is focused on the ELF
format.  The included utilities are:
@table @command
@item pspax List ELF/PaX information about running processes
@item scanelf Scan ELF binaries
@item dumpelf Dump internal ELF structure
@item scanmacho Scan Mach-O binaries
@item symtree Display libraries that satisfy undefined symbols, as a tree
@item lddtree Display ELF dependencies as a tree.
@end table")
    (license license:gpl2+)))

(define-public libdwarf
  (package
    (name "libdwarf")
    (version "0.11.0")
    (source (origin
              (method git-fetch)
              ;; The archive at
              ;; https://www.prevanders.net/libdwarf-0.5.0.tar.xz
              ;; has a bad date header (3600).
              (uri (git-reference
                    (url "https://github.com/davea42/libdwarf-code")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0j4r6558rsgx7fhwa46mqix4jlxyf6m4h8i2nsxcq8j30siq5b85"))))
    (build-system gnu-build-system)
    (arguments
     '(#:configure-flags '("--enable-shared")))
    (native-inputs (list autoconf automake libtool pkg-config python))
    (inputs (list elfutils))
    (home-page "https://www.prevanders.net/dwarf.html")
    (synopsis "Handle DWARF debugging information")
    (description "@code{libdwarf} is a library that handles the DWARF
debugging information format.")
    ;; See https://www.prevanders.net/dwarflicense.html:
    (license (list license:lgpl2.1 license:gpl2 license:bsd-2))))
