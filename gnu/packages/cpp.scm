;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2017 Ethan R. Jones <doubleplusgood23@gmail.com>
;;; Copyright © 2018–2021 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2018 Fis Trivial <ybbs.daans@hotmail.com>
;;; Copyright © 2018, 2021, 2023-2024 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2019, 2020, 2022 Mathieu Othacehe <m.othacehe@gmail.com>
;;; Copyright © 2019 Pierre Neidhardt <mail@ambrevar.xyz>
;;; Copyright © 2019 Jan Wielkiewicz <tona_kosmicznego_smiecia@interia.pl>
;;; Copyright © 2020, 2021 Nicolò Balzarotti <nicolo@nixo.xyz>
;;; Copyright © 2020 Roel Janssen <roel@gnu.org>
;;; Copyright © 2020, 2021, 2023-2026 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2020 Brice Waegeneire <brice@waegenei.re>
;;; Copyright © 2020, 2021, 2022, 2024, 2025 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2020, 2022 Marius Bakke <marius@gnu.org>
;;; Copyright © 2020 Michael Rohleder <mike@rohleder.de>
;;; Copyright © 2020 Alexandros Theodotou <alex@zrythm.org>
;;; Copyright © 2020-2022 Greg Hogan <code@greghogan.com>
;;; Copyright © 2020 Brett Gilio <brettg@gnu.org>
;;; Copyright © 2020 Milkey Mouse <milkeymouse@meme.institute>
;;; Copyright © 2021 Raghav Gururajan <rg@raghavgururajan.name>
;;; Copyright © 2021 Felix Gruber <felgru@posteo.net>
;;; Copyright © 2021 Nicolò Balzarotti <nicolo@nixo.xyz>
;;; Copyright © 2021 Guillaume Le Vaillant <glv@posteo.net>
;;; Copyright © 2021 Nikolay Korotkiy <sikmir@disroot.org>
;;; Copyright © 2021 jgart <jgart@dismail.de>
;;; Copyright © 2021 Julien Lepiller <julien@lepiller.eu>
;;; Copyright © 2021 Disseminate Dissent <disseminatedissent@protonmail.com>
;;; Copyright © 2022-2024 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2022 muradm <mail@muradm.net>
;;; Copyright © 2022 Attila Lendvai <attila@lendvai.name>
;;; Copyright © 2022, 2026 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2022-2025 David Elsing <david.elsing@posteo.net>
;;; Copyright © 2022-2024 Zheng Junjie <873216071@qq.com>
;;; Copyright © 2022-2024, 2026 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2022 Antero Mejr <antero@mailbox.org>
;;; Copyright © 2023, 2025 Sughosha <Sughosha@disroot.org>
;;; Copyright © 2023-2026 Artyom V. Poptsov <poptsov.artyom@gmail.com>
;;; Copyright © 2023 Liliana Marie Prikler <liliana.prikler@gmail.com>
;;; Copyright © 2023 Denis 'GNUtoo' Carikli <GNUtoo@cyberdimension.org>
;;; Copyright © 2023 Foundation Devices, Inc. <hello@foundationdevices.com>
;;; Copyright © 2023-2024 Paul A. Patience <paul@apatience.com>
;;; Copyright © 2024 dan <i@dan.games>
;;; Copyright © 2024 Peepo Froggings <peepofroggings@tutanota.de>
;;; Copyright © 2024 Laura Kirsch <laurakirsch240406@gmail.com>
;;; Copyright © 2025 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2025 Sergio Pastor Pérez <sergio.pastorperez@gmail.com>
;;; Copyright © 2025, 2026 Ashish SHUKLA <ashish.is@lostca.se>
;;; Copyright © 2025 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2025 Romain Garbage <romain.garbage@inria.fr>
;;; Copyright © 2024, 2025 Janneke Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2025 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2025 Philippe Swartvagher <phil.swart@gmx.fr>
;;; Copyright © 2025 Murilo <murilo@disroot.org>
;;; Copyright © 2026 Justin Veilleux <terramorpha@cock.li>
;;; Copyright © 2026 Daniel Littlewood <dan@danielittlewood.xyz>
;;; Copyright © 2026 bdunahu <bdunahu@operationnull.com>
;;; Copyright © 2026 Cayetano Santos <csantosb@disroot.org>
;;; Copyright © 2026 Emmanouil Fragkiskos Ragkousis <manolis837@gmail.com>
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

(define-module (gnu packages cpp)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix deprecation)
  #:use-module (guix download)
  #:use-module (guix utils)
  #:use-module (guix git-download)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system scons)
  #:use-module (guix modules)
  #:use-module (guix gexp)
  #:use-module (gnu packages)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages assembly)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bdw-gc)
  #:use-module (gnu packages benchmark)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages c)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages code)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages crypto)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages datastructures)
  #:use-module (gnu packages disk)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages file)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages image)
  #:use-module (gnu packages libevent)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages libunwind)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages logging)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages onc-rpc)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages popt)
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages pulseaudio)
  #:use-module (gnu packages samba)
  #:use-module (gnu packages sdl)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages tex)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages web)
  #:use-module (gnu packages webkit)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  ;; Using autoload to avoid a cycle.
  ;; Note that (gnu packages serialization) has #:use-module (gnu packages cpp)
  #:autoload   (gnu packages serialization) (cereal jsoncpp)
  #:use-module (ice-9 match))

(define-public argagg
  (package
    (name "argagg")
    (version "0.4.7")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/vietjtnguyen/argagg")
                     (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1pr0xqcc3wpwh02fwll3yf67rbxj39wbr2rqdd6bvjalmahg6hqv"))))
    (build-system cmake-build-system)
    (outputs '("out" "doc"))
    (arguments
     (list
      #:configure-flags #~(list
                           (format #f "-DCMAKE_CXX_FLAGS=~a"
                                   (string-join
                                    (list "-Wno-error=array-bounds="
                                          "-Wno-error=sign-conversion"))))
      #:phases #~(modify-phases %standard-phases
                   (add-after 'install 'move-doc
                     (lambda* (#:key outputs #:allow-other-keys)
                       (let ((name #$(package-name argagg))
                             (doc (assoc-ref outputs "doc")))
                         (mkdir-p (string-append doc "/share/doc"))
                         (rename-file
                          (string-append #$output "/share/doc/" name)
                          (string-append doc "/share/doc/" name))))))))
    (native-inputs (list doxygen))
    (home-page "https://github.com/vietjtnguyen/argagg")
    (synopsis "C++11 command line argument parser")
    (description
     "ArgAgg is yet another C++ command line argument/option
parser.  It was written as a simple and idiomatic alternative to other
frameworks like getopt, Boost program options, TCLAP, and others.  The goal is
to achieve the majority of argument parsing needs in a simple manner with an
easy to use API.")
    (license license:expat)))

(define-public argengine
  (package
    (name "argengine")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/juzzlin/Argengine")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0m03lw3hd7a1k2np27r25ii1myhjxl178w1i4gfxdkzx551ynsrz"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DBUILD_EXAMPLES=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'delete-static-archive
            (lambda _
              (delete-file
               (in-vicinity #$output "lib/libArgengine_static.a")))))))
    (home-page "https://github.com/juzzlin/Argengine")
    (synopsis "Simple @acronym{CLI, Command Line Interface} parser")
    (description "Argengine is a @acronym{CLI, Command Line Interface} parser
for C++.  It is based on lambda callbacks and supports automatic help
generation.")
    (license license:expat)))

(define-public argpp
  ;; No tagged releases; this is the master tip.
  (let ((commit "b52420a843327361713b6242e47afaa6b6ab2a89")
        (revision "1"))
    (package
      (name "argpp")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/Grumbel/argpp")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "07kmw7qz8l7qz572axpag7db4s97fl1mprblsrw238wdmvh9lvwc"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags
        #~(list "-DBUILD_TESTS=ON")))
      (native-inputs
       (list tinycmmc))
      (home-page "https://github.com/Grumbel/argpp")
      (synopsis "Argument parser for C++")
      (description "This package provides a simple argument parser for C++.")
      (license license:gpl3+))))

(define-public asmjit
  (let ((commit "0bd5787b54b575ed94bf32ac452153b34385c514")
        (revision "0"))
    (package
      (name "asmjit")
      ;; asmjit/core/api-config.h defines ASMJIT_LIBRARY_VERSION.
      (version (git-version "1.21.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri
          (git-reference
           (url "https://github.com/asmjit/asmjit")
           (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "083xq06rz0qikkfpyxrgll9hmm00i23li61k9rms8wxn66hyj6cq"))))
      (build-system cmake-build-system)
      (arguments
       (list #:configure-flags #~(list "-DASMJIT_TEST=TRUE")))
      (home-page "https://asmjit.com/")
      (synopsis "Machine code generation for C++")
      (description "AsmJit is a lightweight library for machine code
generation written in C++ language.  It can generate machine code for X86 and
X86_64 architectures with the support for the whole instruction set from
legacy MMX to the newest AVX-512 and AMX.  It has a type-safe API that allows
C++ compiler to do semantic checks at compile-time even before the assembled
code is generated or executed.  It also provides an optional register
allocator that makes it easy to generate complex code without a significant
development effort.")
      (license license:zlib))))

(define-public asmjit-1.17
  (let ((commit "2ff454d41555d16d0759e4d0e95ade3c875b615e")
        (revision "0"))
    (package
      (inherit asmjit)
      (name "asmjit")
      ;; src/asmjit/core/api-config.h defines ASMJIT_LIBRARY_VERSION.
      (version (git-version "1.17.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri
          (git-reference
           (url "https://github.com/asmjit/asmjit")
           (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1n8j1s5xj5mkbrsihxc385pf5c6h3wyv7b16h79jj9sm5zz851g1")))))))

(define-public asyncplusplus
  (package
    (name "asyncplusplus")
    (version "1.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Amanieu/asyncplusplus")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0iswbh7y46kn412c52af0n8bc4fplm3y94yh10n2lchispzar72j"))
              (modules '((guix build utils)))
              (snippet
               ;; Fix install location of cmake files.
               '(substitute* "CMakeLists.txt"
                  (("DESTINATION cmake")
                    "DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake")))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f)) ;no tests
    (home-page "https://github.com/Amanieu/asyncplusplus")
    (synopsis "Concurrency framework for C++11")
    (description "Async++ is a concurrency framework for C++11.")
    (license license:expat)))

(define-public biblesync
  (package
    (name "biblesync")
    (version "2.1.0")
    (source (origin
              (method git-fetch)
              (uri
               (git-reference
                (url "https://github.com/karlkleinpaste/biblesync")
                (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0prmd12jq2cjdhsph5v89y38j7hhd51dr3r1hivgkhczr3m5hf4s"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f                    ;FIXME: Not sure how to run tests, if any
      #:configure-flags
      #~(list (string-append "-DBUILD_SHARED_LIBS=TRUE"))))
    (inputs (list `(,util-linux "lib")))
    (synopsis "C++ library implementing the BibleSync protocol")
    (description
     "BibleSync is a multicast protocol to support Bible software shared
co-navigation.  The premise is that there is a local network over which to
multicast Bible navigation, and someone, possibly several someones, will
transmit, and others will receive.  The library implementing the protocol is
a single C++ class providing a complete yet minimal public interface to
support mode setting, setup for packet reception, transmit on local
navigation, and handling of incoming packets.")
    (home-page "https://github.com/karlkleinpaste/biblesync")
    (license license:public-domain)))

(define-public castxml
(package
  (name "castxml")
  (version "0.7.0")
  (source (origin
            (method git-fetch)
            (uri
             (git-reference
              (url "https://github.com/CastXML/CastXML")
              (commit (string-append "v" version))))
            (file-name (git-file-name name version))
            (sha256
             (base32 "03l9nyd871c5gk5cdp8fbgyszps5989rhw12wap8dgmr6s6jv3rj"))))
  (build-system cmake-build-system)
  (arguments
   (list
    #:configure-flags
    #~(list
       (string-append "-DCLANG_RESOURCE_DIR="
                      #$(this-package-native-input "clang") "/lib/clang/"
                      #$(version-major
                         (package-version (this-package-native-input "clang")))))))
  (inputs (list libffi))
  (native-inputs (list clang-21 llvm-21))
  (home-page "https://github.com/CastXML/CastXML")
  (synopsis "C-family abstract syntax tree XML output")
  (description "CastXML is a C-family abstract syntax tree XML output tool.
This project is maintained by Kitware in support of ITK, the Insight
Segmentation and Registration Toolkit.")
  (license license:asl2.0)))

(define-public collada-dom
  (package
    (name "collada-dom")
    (version "2.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/rdiankov/collada-dom.git")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1npz3yynv02g7w70c39zqn5w0g4sb438bmkkw0x7gj8cknjnwv9z"))
       (patches (search-patches "collada-dom-boost.patch"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f))      ; No tests present
    (native-inputs (list pkg-config))
    (inputs (list boost libxml2 minizip zlib))
    (home-page "https://github.com/rdiankov/collada-dom")
    (synopsis "COLLADA DOM C++ library")
    (description "COLLADA-DOM is a C++ library for loading
and saving COLLADA documents that can contain 2D, 3D, physics
and other types of content.")
    (license license:expat)))

(define-public cpp-utilities
  (package
    (name "cpp-utilities")
    (version "5.27.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Martchus/cpp-utilities")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1nm6d87j11jc5617qk58a81ajxgrncr7xsf4dkyscrygi2n3dbgz"))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f))
    (home-page "https://github.com/Martchus/cpp-utilities/")
    (synopsis "Useful C++ classes and routines")
    (description
     "This package provides useful C++ classes and routines such as argument
parser, IO and conversion utilities.")
    (license license:gpl2+)))

(define-public cpptrace
  (package
    (name "cpptrace")
    (version "1.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jeremy-rifkin/cpptrace")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11lnfjgch6849p9ajk2j6pi0xfwnn5a9d0g1jnq34s9m8l80jq1a"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         "-DCPPTRACE_USE_EXTERNAL_ZSTD=ON"
         "-DCPPTRACE_USE_EXTERNAL_LIBDWARF=ON"
         "-DCPPTRACE_FIND_LIBDWARF_WITH_PKGCONFIG=ON"
         "-DCPPTRACE_UNWIND_WITH_LIBUNWIND=ON"
         "-DBUILD_SHARED_LIBS=ON"
         "-DCPPTRACE_USE_EXTERNAL_GTEST=ON")
      #:phases
      #~(modify-phases %standard-phases
          ;; Fails with "zlib and zstd are missing, cannot decompress section".
          (add-after 'unpack 'disable-failing-tests
            (lambda _
              (substitute* "test/CMakeLists.txt"
                ((".*stacktrace.*") "")
                ((".*object_trace.*") "")
                ((".*from_current.*") "")
                ((".*try_catch.*") "")
                ((".*traced_exception.*") "")
                ((".*rethrow.*") "")))))))
    (native-inputs
     (list googletest pkg-config))
    (inputs
     (list libdwarf libunwind zlib zstd))
    (home-page "https://github.com/jeremy-rifkin/cpptrace")
    (synopsis "Stacktrace library for C++11 and newer")
    (description "@code{cpptrace} is a simple and portable C++ stacktrace
library supporting C++11 and greater.  In addition to providing access to
stack traces, @code{cpptrace} also provides a mechanism for getting
stacktraces from thrown exceptions for debugging and triaging.")
    (license license:expat)))

(define-public rang
  (package
    (name "rang")
    (version "3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/agauniyal/rang")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x2fp7zjjivgxblvx1j0qphn4ln6jq42x7xr757fywm3k03y7bil"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f))      ; no tests
    (home-page "https://agauniyal.github.io/rang/")
    (synopsis "Header only terminal C++ library")
    (description
     "Rang is a minimal, header only C++ library for terminal goodies.")
    (license license:asl2.0)))

(define-public range-v3
  (package
    (name "range-v3")
    (version "0.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ericniebler/range-v3.git")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0r85s5rmp5ixmik2y5y4w760pa38j1sg9hbr1fss2flibzvrf53d"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DRANGES_NATIVE=OFF")))
    (native-inputs (list doxygen perl))
    (inputs (list boost))
    (synopsis "Range library for C++14/17/20")
    (description
     "Range-v3 is an extension of the Standard Template Library that
makes its iterators and algorithms more powerful by making them composable.
Unlike other range-like solutions which, seek to do away with iterators, in
range-v3 ranges are an abstraction layer on top of iterators.")
    (home-page "https://github.com/ericniebler/range-v3/")
    (license (list
              ;; Elements of Programming
              (license:x11-style "file:///LICENSE.txt")
              ;; SGI STL
              license:sgifreeb2.0
              ;; LibC++ (dual-licensed)
              license:expat
              license:ncsa
              ;; Others
              license:boost1.0))))

(define-public robin-hood-hashing
  (package
    (name "robin-hood-hashing")
    (version "3.11.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/martinus/robin-hood-hashing")
                    (commit version)))
              (modules '((guix build utils)))
              (snippet #~(delete-file-recursively "src/test/thirdparty"))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1qx6i09sp8c3l89mhyaql144nzh2h26ky9ms3n5l85qplx1vv2r7"))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f ;; Needs bundled libraries for tests.
           ;; By default this option is set to ON and removes the ability to
           ;; install the library.
           #:configure-flags
           #~(list "-DRH_STANDALONE_PROJECT=OFF")))
    (home-page "https://github.com/martinus/robin-hood-hashing")
    (synopsis "Unordered set and map data structures library")
    (description "This library provides a header-only unordered set and map
data structures for C++.")
    (license license:expat)))

(define-public c++-gsl
  (package
    (name "c++-gsl")
    (version "4.2.0")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://github.com/microsoft/GSL.git")
         (commit
          (string-append "v" version))))
       (file-name
        (git-file-name name version))
       (sha256
        (base32 "08w3ppd43wx9vq641ljw5izjd7p5w7drynw13ll9shwy41ydif9n"))))
    (build-system cmake-build-system)
    (native-inputs
     (list googletest-1.13 pkg-config))
    (synopsis "Guidelines Support Library")
    (description "c++-gsl contains functions and types that are suggested for
use by the C++ Core Guidelines maintained by the Standard C++ Foundation.")
    (home-page "https://github.com/microsoft/GSL/")
    (license license:expat)))

(define-public c2ffi
  (package
    (name "c2ffi")
    ;; As per the c2ffi README: the first three elements are encoding the
    ;; required Clang/LLVM version, and the last one is the c2ffi revision.
    (version "18.1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rpav/c2ffi")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03hw650wjrc4jb4ra8bwc4rnprr0fpnf3wlxzacfjysvl25jb0j6"))
       (modules '((guix build utils)))
       (snippet
        '(substitute* "CMakeLists.txt"
           ;; Guix seems to be packaging LLVM libs separately thus -lLLVM
           ;; won't work.  Instead every library used must be listed.
           (("c2ffi PUBLIC clang-cpp LLVM")
            "c2ffi PUBLIC clang-cpp LLVMCore LLVMSupport LLVMMCParser \
LLVMOption LLVMBitReader LLVMProfileData")))))
    (build-system cmake-build-system)
    (arguments
     '(;; If LLVM was built without RTTI, we need to also be built without
       ;; it.  See: https://stackoverflow.com/q/11904519
       #:configure-flags '("-DCMAKE_CXX_FLAGS=-fno-rtti")
       #:phases
       (modify-phases %standard-phases
         (replace 'check
           (lambda* (#:key tests? #:allow-other-keys)
             (when tests?
               (invoke "./bin/c2ffi" "--help")))))))
    (native-inputs
     (list clang-18)) ; CMakeLists.txt invokes `clang -print-resource-dir`
    (inputs
     (list clang-18)) ; Compiled with gcc, but links against libclang-cpp.so
    (home-page "https://github.com/rpav/c2ffi")
    (synopsis "Clang-based FFI wrapper generator")
    (description
     "@code{c2ffi} is a tool for extracting definitions from C, C++, and
Objective C headers for use with foreign function call interfaces.  It uses
the @code{Clang/LLVM} infrastructure to extract the data, and emits it in
various formats, including @code{json}.")
    (license license:gpl2+)))

(define-public edlib
  (package
    (name "edlib")
    (version "1.2.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Martinsos/edlib")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ibpxs3r8ii2s3g7kdbyr8brg6ha5l0fb21idw8531gx9v2qzh4v"))))
    (build-system cmake-build-system)
    (arguments
     '(#:configure-flags '("-DBUILD_SHARED_LIBS=ON")))
    (home-page "https://github.com/Martinsos/edlib")
    (synopsis "Lightweight library for sequence alignment")
    (description "This package provides a lightweight library for calculating
the edit distance between two sequences and finding an optimal alignment path
for transforming one sequence into another.")
    (license license:expat)))

(define-public expected-lite
  (package
    (name "expected-lite")
    (version "0.9.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/martinmoene/expected-lite")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0j3vwil4qippjmwvyah7c4cjw08ady0vkdkjfnyrlkyhl18z259d"))))
    (build-system cmake-build-system)
    (home-page "https://github.com/martinmoene/expected-lite")
    (synopsis "Expected objects in C++11 and later")
    (description "@i{expected lite} is a single-file header-only library for
objects that either represent a valid value or an error that can be passed by
value.  It is intended for use with C++11 and later.  The library is based on
the @code{std::expected} proposal (@url{http://wg21.link/p0323}).")
    (license license:boost1.0)))

(define-public libzen
  (package
    (name "libzen")
    (version "0.4.41")
    (source (origin
              (method url-fetch)
              ;; Warning: This source has proved unreliable 1 time at least.
              ;; Consider an alternate source or report upstream if this
              ;; happens again.
              (uri (string-append "https://mediaarea.net/download/source/"
                                  "libzen/" version "/"
                                  "libzen_" version ".tar.bz2"))
              (sha256
               (base32
                "0b8yj3rmmcv2fn3b5bnchfkk82fy4w5446c70sxccvfa7myps8zb"))))
    (native-inputs
     (list autoconf automake libtool))
    (build-system gnu-build-system)
    (arguments
     '(#:phases
       ;; The build scripts are not at the root of the archive.
       (modify-phases %standard-phases
         (add-after 'unpack 'pre-configure
           (lambda _
             (chdir "Project/GNU/Library"))))))
    (home-page "https://github.com/MediaArea/ZenLib")
    (synopsis "C++ utility library")
    (description "ZenLib is a C++ utility library.  It includes classes for handling
strings, configuration, bit streams, threading, translation, and cross-platform
operating system functions.")
    (license license:zlib)))

(define-public lunasvg
  (package
    (name "lunasvg")
    (version "3.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sammycage/lunasvg")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1scmm1q35j3r87117p401fg3c1bx2nkiyvc2f3svvr2m2y9ihabr"))))
    (build-system cmake-build-system)
    (inputs (list plutovg))
    (arguments
     '(#:configure-flags '("-DBUILD_SHARED_LIBS=ON -DUSE_SYSTEM_PLUTOVG=ON")
       #:tests? #f)) ;No tests.
    (home-page "https://github.com/sammycage/lunasvg")
    (synopsis "SVG rendering and manipulation library in C++")
    (description
     "LunaSVG is an SVG rendering library in C++, designed to be
lightweight and portable, offering efficient rendering and manipulation of
Scalable Vector Graphics (SVG) files.")
    (license license:expat)))

(define-public rttr
  (package
    (name "rttr")
    (version "0.9.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rttrorg/rttr/")
             (commit (string-append "v" version))))
       (sha256
        (base32 "1yxad8sj40wi75hny8w6imrsx8wjasjmsipnlq559n4b6kl84ijp"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; No check target. Setting test-target to "unit_test" runs it twice.
      #:tests? #f
      #:configure-flags
      #~(list "-DBUILD_DOCUMENTATION=OFF"
              "-DBUILD_EXAMPLES=OFF"
              "-DBUILD_UNIT_TESTS=OFF")
       #:phases
       #~(modify-phases %standard-phases
         ;; library_test fails in chroot.
         (add-after 'unpack 'skip-library-test
           (lambda _
             (substitute* "src/unit_tests/unit_tests.cmake"
               (("misc/library_test.cpp") "")))))))
    (native-inputs (list pkg-config))
    (home-page "https://github.com/rttrorg/rttr/")
    (synopsis "C++ Reflection Library")
    (description
     "RTTR stands for Run Time Type Reflection.  It describes the ability of a
computer program to introspect and modify an object at runtime.  It is also
the name of the library itself, which is written in C++.")
    (license license:expat)))

(define-public plutovg
  (package
    (name "plutovg")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sammycage/plutovg")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pkil2g9vvnhn7xycha5lwya0kp9h1ndg0lszgh8nkbilnavwig9"))))
    (build-system cmake-build-system)
    (arguments
     '(#:configure-flags '("-DBUILD_SHARED_LIBS=ON")
       #:tests? #f)) ;No tests.
    (home-page "https://github.com/sammycage/plutovg")
    (synopsis "Tiny 2D vector graphics library in C")
    (description "PlutoVG is a standalone 2D vector graphics library in C.")
    (license license:expat)))

(define-public plutosvg
  (package
    (name "plutosvg")
    (version "0.0.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sammycage/plutosvg")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vj21y4sr98mb337sr2yrgzs8ipgrnhd23qk3c1gykdxwgiy94p0"))))
    (build-system cmake-build-system)
    (native-inputs (list plutovg))
    (arguments
     '(#:configure-flags '("-DBUILD_SHARED_LIBS=ON")
       #:tests? #f)) ;No tests.
    (home-page "https://github.com/sammycage/plutovg")
    (synopsis "Tiny SVG rendering library in C")
    (description
     "PlutoSVG is a compact and efficient SVG rendering library written in C.
It is specifically designed for parsing and rendering SVG documents embedded
in OpenType fonts, providing an optimal balance between speed and minimal
memory usage. It is also suitable for rendering scalable icons.")
    (license license:expat)))

(define-public pystring
  (package
    (name "pystring")
    (version "1.1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/imageworks/pystring")
             (commit (string-append "v" version))))
       (sha256
        (base32 "0h12x24skrlx4fv0k5vl8wnar8gi6bq091yp93awkwsbnm8qwkzd"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               ;; The install phase doesn't install the header
               (add-after 'install 'install-header
                 (lambda _
                   (mkdir-p (string-append #$output "/include"))
                   (copy-file
                    (string-append #$(package-source this-package)
                                   "/pystring.h")
                    (string-append #$output
                                   "/include/pystring.h")))))))
    (native-inputs (list pkg-config))
    (home-page "https://github.com/imageworks/pystring")
    (synopsis "C++ functions matching the Python string methods")
    (description
     "Pystring is a collection of C++ functions which match the interface and
behavior of Python's string class methods using std::string.  Implemented in
C++, it does not require or make use of a python interpreter.  It provides
convenience and familiarity for common string operations not included in the
standard C++ library.  It's also useful in environments where both C++ and
Python are used.")
    (license license:bsd-3)))

(define-public dashel
  (package
    (name "dashel")
    (version "1.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aseba-community/dashel")
             (commit version)))
       (sha256
        (base32 "0anks2l2i2qp0wlzqck1qgpq15a3l6dg8lw2h8s4nsj7f61lffwy"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments '(#:tests? #f))          ; no tests
    (native-inputs (list pkg-config))
    (home-page "https://github.com/aseba-community/dashel")
    (synopsis "Data stream helper encapsulation library")
    (description
     "Dashel is a data stream helper encapsulation C++ library.  It provides a
unified access to TCP/UDP sockets, serial ports, console, and files streams.
It also allows a server application to wait for any activity on any
combination of these streams.")
    (license license:bsd-3)))

(define-public debug-assert
  (package
    (name "debug-assert")
    (version "1.3.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/foonathan/debug_assert")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0z9wfh9h83rv6khm6s6bym40vgv2igy4yh665ygsdxwamil254b9"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f))    ; no tests
    (home-page "https://github.com/foonathan/debug_assert")
    (synopsis "Assertion macro for C++")
    (description
     "debug_assert is a C++11 header-only library which provides the
@code{DEBUG_ASSERT()} macro, which among other features can be selectively
enabled in different parts of your code.")
      (license license:zlib)))

(define-public docopt-cpp
  (package
    (name "docopt-cpp")
    (version "0.6.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/docopt/docopt.cpp")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cz3vv7g5snfbsqcf3q8bmd6kv5qp84gj3avwkn4vl00krw13bl7"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f))    ; no tests
    (home-page "http://docopt.org/")
    (synopsis "Command-line interface description language for C++")
    (description
     "This library allows the user to define a command-line interface from a
program's help message rather than specifying it programmatically with
command-line parsers like @code{getopt} and @code{argparse}.")
    (license (list license:expat license:boost1.0))))

(define-public xbyak
  (package
    (name "xbyak")
    (version "7.30")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/herumi/xbyak")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32 "0rb0q5i3lj2jfrkmkxcgbczflw05p1x9fdpwrhv7gng7vp2byydw"))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; No tests are registered with CTest; the test/ directory contains
      ;; shell scripts that are not integrated into the CMake build.
      #:tests? #f))
    (native-inputs
     (list pkg-config))
    (synopsis "JIT assembler for x86(IA-32)/x64(AMD64/x86-64) architecture")
    (description "Xbyak is a C++ header-only JIT assembler for x86(IA-32),
x64(AMD64/x86-64) architecture.  It supports MASM/NASM-like syntax and
advanced instruction sets including AVX-512, APX, and AVX10.2.")
    (home-page "https://github.com/herumi/xbyak")
    (license license:bsd-3)))

(define-public xdgpp
  (let ((commit "f01f810714443d0f10c333d4d1d9c0383be41375")
        (revision "0"))
    (package
      (name "xdgpp")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://git.sr.ht/~danyspin97/xdgpp")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1w8da10whrhc7j82jf90814m3blabkl9s0kg8hv8h2fj5y3ji7hw"))))
      (build-system gnu-build-system)
      (native-inputs (list catch2-2))
      (arguments
       (list
        #:test-target "test"
        #:phases
        #~(modify-phases %standard-phases
            (delete 'configure)
            (replace 'install
              (lambda _
                (install-file "xdg.hpp"
                              (string-append #$output "/include")))))))
      (home-page "https://git.sr.ht/~danyspin97/xdgpp")
      (synopsis "C++17 implementation of the XDG Base Directory Specification")
      (description
       "This package provides a header-only library to retrieve the file names
of XDG base directories, such as XDG_CONFIG_HOME.")
      (license license:expat))))

(define-public xsimd
  (package
    (name "xsimd")
    (version "13.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/xtensor-stack/xsimd")
             (commit version)))
       (sha256
        (base32 "1w3hffv5yr1xdl3f46dnnza3kixfgj13450181qf7spq2cknv2rg"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DBUILD_TESTS=ON")))
    (native-inputs
     (list doctest
           googletest))
    (home-page "https://github.com/xtensor-stack/xsimd")
    (synopsis "C++ wrappers for SIMD intrinsics and math implementations")
    (description
     "xsimd provides a unified means for using @acronym{SIMD, single
instruction multiple data} features for library authors.  Namely, it enables
manipulation of batches of numbers with the same arithmetic operators as for
single values.  It also provides accelerated implementation of common
mathematical functions operating on batches.")
    (license license:bsd-3)))

(define-public icecream-cpp
  (package
    (name "icecream-cpp")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/renatoGarcia/icecream-cpp")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pl3qibxa9m7qkfpxszablwyhlnn9qz0cgms8kr2wwvxdzipr1p0"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DCMAKE_CXX_STANDARD=17")))
    (native-inputs (list boost catch2-2))
    (home-page "https://github.com/renatoGarcia/icecream-cpp")
    (synopsis "C++ library for @code{printf} debugging")
    (description
     "IceCream-Cpp is a C++ library for @code{printf} debugging.  It is
inspired by the @url{https://github.com/gruns/icecream, Python library} of the
same name.")
    (license license:expat)))

(define-public tinyformat
  (package
    (name "tinyformat")
    (version "2.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/c42f/tinyformat")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0j8bxrg7i4rn98iqpfh03krshgcbwh8hq8nm0p3sfdqpira3vi3y"))))
    (build-system cmake-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (replace 'install
                 (lambda _
                   (install-file "../source/tinyformat.h"
                                 (string-append #$output "/include")))))))
    (home-page "https://github.com/c42f/tinyformat")
    (synopsis "Minimal, type-safe printf replacement library for C++")
    (description "@code{tinyformat} is a type-safe @code{printf} replacement
library in a single C++ header file.  Design goals include:

@itemize
@item Type-safety and extensibility for user defined types
@item C99 @code{printf} compatibility, to the extent possible using
@code{std::ostream}
@item POSIX extension for positional arguments
@item Simplicity and minimalism; a single header file to include and
distribute with your projects
@item Augment rather than replace the standard stream formatting mechanism
@item C++98 support, with optional C++11 niceties
@end itemize")
    (license license:boost1.0)))

(define-public splice
  (package
    (name "splice")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/FloofyPlasma/splice")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11g3g8zjq612lfxnk8yfyv5rm7s7cvhrjq5prqyix1lsdrfkq5r8"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DSPLICE_BUILD_TESTS=ON")))
    (native-inputs (list catch2 gcc-16))
    (home-page "https://github.com/FloofyPlasma/splice")
    (synopsis "Header-only C++26 reflection-based hook and mixin library")
    (description
     "Splice is a header-only C++26 hook and mixin library powered by static
reflection.  Splice lets you register before, after, and return hooks on
annotated class methods at runtime, with zero overhead for unannotated code.")
    (license license:expat)))

(define-public google-highway
  (package
    (name "google-highway")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/highway")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bl576f3zlygxfmjqs5rrk3sag411hlhx2210lpq461plvvs80zi"))))
    (build-system cmake-build-system)
    (arguments
     `(#:configure-flags (list "-DHWY_SYSTEM_GTEST=on"
                               "-DBUILD_SHARED_LIBS=ON")
       ,@(if (string-prefix? "i686-linux" (or (%current-system)
                                              (%current-target-system)))
             '(#:phases
               (modify-phases %standard-phases
                 (add-after 'unpack 'really-skip-precision-tests
                   (lambda _
                     (substitute* "hwy/contrib/math/math_test.cc"
                       (("Skipping math_test due to GCC issue with excess precision.*" m)
                        (string-append m "return;\n")))))))
             '())))
    (native-inputs
     (list googletest))
    (home-page "https://github.com/google/highway")
    (synopsis "SIMD library with runtime dispatch")
    (description "Highway is a performance-portable, length-agnostic C++
library for SIMD (Single Instruction, Multiple Data) with runtime dispatch.")
    (license license:asl2.0)))

(define-public hyprgraphics
  (package
    (name "hyprgraphics")
    (version "0.5.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hyprwm/hyprgraphics")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (modules '((guix build utils)))
              (snippet #~(substitute* "CMakeLists.txt" (("libjxl_cms") "")))
              (sha256
               (base32
                "06nqbz3vw55vd2a57ayigyfqb9g54bcb094rp3gz1w7ijrnyxh73"))))
    (build-system cmake-build-system)
    (native-inputs (list gcc-15 pkg-config))
    (inputs (list cairo
                  file ;; Provides libmagic.
                  hyprutils
                  libdrm
                  libpng
                  libjpeg-turbo
                  libjxl
                  ;; Note: The current librsvg-2.40 for non-Rust architectures
                  ;; is too old.
                  (librsvg-for-system)
                  libwebp
                  mesa
                  pango
                  pixman
                  spng))
    (home-page "https://wiki.hypr.land/Hypr-Ecosystem/hyprgraphics/")
    (synopsis "Hyprland graphics/resource utilities")
    (description
     "Hyprgraphics is a small C++ library with graphics/resource related
utilities used across the hypr* ecosystem.")
    (license license:bsd-3)))

(define-public hyprlang
  (package
    (name "hyprlang")
    (version "0.6.8")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hyprwm/hyprlang")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "06wiizy73f0x6zj1ar878gm1w9zam1gmgjw0ybixj3qag0gxqv34"))))
    (build-system cmake-build-system)
    (native-inputs (list gcc-15 pkg-config))
    (inputs (list hyprutils))
    (home-page "https://wiki.hypr.land/Hypr-Ecosystem/hyprlang/")
    (synopsis "Official implementation library for hypr config language")
    (description
     "This package provides the official implementation for hypr configuration
language used in Hyprland.")
    (license license:lgpl3)))

(define-public hyprutils
  (package
    (name "hyprutils")
    (version "0.13.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hyprwm/hyprutils")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1qa5plbfhqdxlxs4ar9fl81642ckfcb5y7yk9zbwfn3h0si2q1wc"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f)) ; No tests in Release build type
    (native-inputs (list gcc-15 pkg-config))
    (inputs (list pixman))
    (home-page "https://github.com/hyprwm/hyprutils")
    (synopsis "C++ library for utilities used across Hyprland ecosystem")
    (description
     "This package provides a C++ library for utilities used across Hyprland
ecosystem.")
    (license license:bsd-3)))

(define-public hyprtoolkit
  (package
    (name "hyprtoolkit")
    (version "0.5.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hyprwm/hyprtoolkit")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1gihwav0k1jb4f7gq1d15njwr80ylbxa62hh25kyzqfxhf7q3540"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f)) ; No tests in Release build type
    (native-inputs (list pkg-config hyprwayland-scanner gcc-15))
    (inputs
      (list aquamarine
            cairo
            googletest
            hyprgraphics
            hyprlang
            hyprutils
            iniparser
            libglvnd
            libxkbcommon
            mesa
            pango
            pixman
            wayland
            wayland-protocols))
    (home-page "https://github.com/hyprwm/hyprtoolkit")
    (synopsis "Modern C++ Wayland-native GUI toolkit")
    (description "This package provides a C++ toolkit for making wayland GUI
apps.")
    (license license:bsd-3)))

(define-public hyprwire
  (package
    (name "hyprwire")
    (version "0.3.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hyprwm/hyprwire")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1y1aazvv081mn7cfipbs4pn5fjs6gcs5ygqr8hbl9jy3w8lxm8q0"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f)) ; There are no tests
    (native-inputs (list pkg-config gcc-15))
    (inputs
      (list hyprutils
            libffi
            pugixml))
    (home-page "https://github.com/hyprwm/hyprwire")
    (synopsis "Fast and consistent wire protocol for IPC")
    (description "This package provides a fast and consistent wire protocol,
and its implementation.  This is essentially a method for processes to talk to
each other.")
    (license license:bsd-3)))

(define-public hyprland-guiutils
  (package
    (name "hyprland-guiutils")
    (version "0.2.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/hyprwm/hyprland-guiutils")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0x5757ch8rvgbph66fkf5cg39r37isvfy450429746xmajsy0qa7"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f)) ; There are no tests
    (native-inputs (list pkg-config gcc-15))
    (inputs
      (list aquamarine
            cairo
            hyprgraphics
            hyprlang
            hyprtoolkit
            hyprutils
            mesa
            libxkbcommon
            pixman))
    (home-page "https://github.com/hyprwm/hyprland-guiutils")
    (synopsis "Hyprland GUI utilities")
    (description "This package provides GUI utilities for hyprland.  It is the
successor of hyprland-qtutils.")
    (license license:bsd-3)))

(define-public xsimd-benchmark
  (package
    (inherit xsimd)
    (name "xsimd-benchmark")
    (arguments
     `(#:configure-flags (list "-DBUILD_BENCHMARK=ON" "-DBUILD_EXAMPLES=ON")
       #:tests? #f
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'remove-march=native
                    (lambda _
                      (substitute* "benchmark/CMakeLists.txt"
                        (("-march=native") ""))))
                  (replace 'install
                    (lambda* (#:key outputs #:allow-other-keys)
                      ;; Install nothing but the executables.
                      (let ((out (assoc-ref outputs "out")))
                        (install-file "benchmark/benchmark_xsimd"
                                      (string-append out "/bin"))
                        (install-file "examples/mandelbrot"
                                      (string-append out "/bin"))))))))
    (synopsis "Benchmark of the xsimd library")

    ;; Mark as tunable to take advantage of SIMD code in xsimd/xtensor.
    (properties '((tunable? . #t)))))

(define-public chaiscript
  (package
    (name "chaiscript")
    (version "6.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ChaiScript/ChaiScript")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0i1c88rn1wwz8nf3dpapcdkk4w623m3nksfy5yjai10k9irkzy3c"))
       (modules '((guix build utils)))
       ;; It's bundled catch2 fails to build.
       (snippet '(begin
                   (delete-file "unittests/catch.hpp")
                   (substitute* "unittests/compiled_tests.cpp"
                     (("catch[.]hpp") "catch2/catch.hpp"))
                   (substitute* "unittests/type_info_test.cpp"
                     (("catch[.]hpp") "catch2/catch.hpp"))))))
    (build-system cmake-build-system)
    (inputs (list catch2-2))
    (home-page "https://chaiscript.com/")
    (synopsis "Embedded scripting language designed for C++")
    (description
     "ChaiScript is one of the only embedded scripting language designed from
the ground up to directly target C++ and take advantage of modern C++
development techniques.  Being a native C++ application, it has some advantages
over existing embedded scripting languages:

@enumerate
@item Uses a header-only approach, which makes it easy to integrate with
existing projects.
@item Maintains type safety between your C++ application and the user scripts.
@item Supports a variety of C++ techniques including callbacks, overloaded
functions, class methods, and stl containers.
@end enumerate\n")
    (license license:bsd-3)))

(define-public fifo-map
  (package
    (name "fifo-map")
    (version "1.0.0")
    (home-page "https://github.com/nlohmann/fifo_map")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url home-page)
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "0y59fk6ycrgjln9liwcja3l5j1vxpa5i671bynpbsjlyq5f2560q"))
              (patches (search-patches "fifo-map-remove-catch.hpp.patch"
                                       "fifo-map-fix-flags-for-gcc.patch"))
              (file-name (git-file-name name version))
              (modules '((guix build utils)))
              (snippet '(delete-file-recursively "./test/thirdparty"))))
    (inputs
     (list catch2-1))
    (build-system cmake-build-system)
    (arguments
     '(#:phases
       (modify-phases %standard-phases
         (replace 'check
           (lambda* (#:key tests? #:allow-other-keys)
             (when tests? (invoke "./unit"))))
         (replace 'install
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (inc (string-append out "/include/fifo_map")))
               (with-directory-excursion "../source"
                 (install-file "src/fifo_map.hpp" inc))))))))
    (synopsis "FIFO-ordered associative container for C++")
    (description "Fifo_map is a C++ header only library for associative
container which uses the order in which keys were inserted to the container
as ordering relation.")
    (license license:expat)))

(define-public frozen
  ;; The test suite fails to compile with the latest 1.1.1 release; use a
  ;; newer commit (see:
  ;; https://github.com/serge-sans-paille/frozen/issues/163).
  (let ((commit "dd1f58c5f6c97fbf0832cc4e84676663839b913e")
        (revision "0"))
    (package
      (name "frozen")
      (version (git-version "1.1.1" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/serge-sans-paille/frozen")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "06i307a7v6alxfy24d47b1sjkz5f4mrqwl2vb4j8zx7wlgnrf08b"))))
      (build-system cmake-build-system)
      (home-page "https://github.com/serge-sans-paille/frozen")
      (synopsis "C++ constexpr alternative header-only library")
      (description "@code{frozen} is a header-only library that provides zero
cost initialization for immutable containers, fixed-size containers, and
various algorithms.  It provides features such as:
@itemize
@item
immutable (also known as frozen), @code{constexpr}-compatible versions of
{std::set}, {std::unordered_set}, {std::map} and {std::unordered_map}
@item
fixed-capacity, @code{constinit}-compatible versions of @code{std::map} and
@code{std::unordered_map} with immutable, compile-time selected keys mapped to
mutable values.
@item
zero cost initialization version of @code{std::search} for frozen needles
using Boyer-Moore or Knuth-Morris-Pratt algorithms.
@end itemize
The @code{unordered_*} containers are guaranteed perfect (no hash
collision) and the extra storage is linear with respect to the number of
keys.")
      (license license:asl2.0))))

(define-public glaze
  (package
    (name "glaze")
    (version "7.0.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/stephenberry/glaze")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1plzxrpk470yqm0pzdw5ghc39jvcafn2xj90hk4gpy7r82wvwfhs"))))
    (build-system cmake-build-system)
    (arguments
      (list #:tests? #f
            #:configure-flags
            ;; Building tests require fetching external libraries
            #~(list "-DBUILD_TESTING=OFF")))
    (home-page "https://github.com/stephenberry/glaze")
    (synopsis "Fast, in memory, JSON and reflection library for modern C++")
    (description "Glaze is an in-memory JSON and reflection library for modern
C++.  It also provides support for BEVE, CBOR, CSV, MessagePack, TOML, YAML,
and EETF.")
    (license license:expat)))

(define-public json-dto
  (package
    (name "json-dto")
    (version "0.3.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Stiffstream/json_dto")
                    (commit (string-append "v." version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0wr1srp08fr2mv4fmnqr626pwiw60svn6wkvy2xg7j080mgwb3ml"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DJSON_DTO_INSTALL_SAMPLES=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'change-directory
            (lambda _
              (chdir "dev"))))))
    (native-inputs (list catch2-2))
    (propagated-inputs (list rapidjson))    ;#include'd
    (home-page "https://github.com/Stiffstream/json_dto")
    (synopsis "JSON to C++ structures conversion library")
    (description "@code{json_dto} library is a small header-only helper for
converting data between JSON representation and C++ structs.  DTO stands for
data transfer object.")
    (license license:bsd-3)))

(define-public nlohmann-json
  (package
    (name "nlohmann-json")
    ;; XXX: Merge related package `nlohmann-json-no-char8-t' back into here when
    ;; updating from 3.12.0, as the unique patch it applies will already be
    ;; incorporated in.
    (version "3.12.0")
    (home-page "https://github.com/nlohmann/json")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference (url home-page)
                           (commit (string-append "v" version))))
       (sha256
        (base32 "09nqq56ighr3lghhn3fs399lkllghz717j0xyp87x0giw86ayh3h"))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Delete bundled software.  Preserve doctest_compatibility.h, which
            ;; is a wrapper library added by this package.
            (install-file "./tests/thirdparty/doctest/doctest_compatibility.h"
                          "/tmp")
            (delete-file-recursively "./tests/thirdparty")
            (install-file "/tmp/doctest_compatibility.h"
                          "./tests/thirdparty/doctest")

            ;; Adjust for the unbundled fifo_map and doctest.
            (substitute* (find-files "./tests/" "\\.h(pp)?")
              (("#include \"doctest\\.h\"") "#include <doctest/doctest.h>")
              (("#include <doctest\\.h>") "#include <doctest/doctest.h>"))
            (with-directory-excursion "tests/src"
              (let ((files (find-files "." "\\.cpp$")))
                (substitute* files
                  (("#include ?\"(fifo_map.hpp)\"" all fifo-map-hpp)
                   (string-append
                    "#include <fifo_map/" fifo-map-hpp ">")))))))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DJSON_MultipleHeaders=ON" ; For json_fwd.hpp.
              (string-append "-DJSON_TestDataDirectory="
                             (dirname
                              (search-input-directory %build-inputs
                                                      "json_nlohmann_tests"))))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? parallel-tests? #:allow-other-keys)
              (if tests?
                  ;; Some tests need git and a full checkout, skip those.
                  (invoke "ctest" "-LE" "git_required"
                          "-j" (if parallel-tests?
                                   (number->string (parallel-job-count))
                                   "1"))
                  (format #t "test suite not run~%")))))))
    (native-inputs
     (list amalgamate
           (let ((version "3.1.0"))
             (origin
               (method git-fetch)
               (uri (git-reference
                     (url "https://github.com/nlohmann/json_test_data")
                     (commit (string-append "v" version))))
               (file-name (git-file-name "json_test_data" version))
               (sha256
                (base32
                 "0nbirc428qx0lpi940p7y24fzdjbwl6xig3h5rdbihyymmdzhvbc"))))))
    (inputs
     (list doctest fifo-map))
    (synopsis "JSON parser and printer library for C++")
    (description "@code{nlohmann::json} is a C++ JSON library that provides
intuitive syntax and trivial integration.")
    (license license:expat)))

(define-public nlohmann-json-no-char8-t
  (package
    ;; XXX: Version 3.12.0 does not work without char8_t support.
    ;; OpenRCT2 compiles with -fno-char8_t, and thus requires this patch.
    ;; See https://github.com/nlohmann/json/pull/4736
    (inherit nlohmann-json)
    (name "nlohmann-json-no-char8-t")
    (version "3.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference (url "https://github.com/nlohmann/json")
                           (commit (string-append "v" version))))
       (sha256
        (base32 "09nqq56ighr3lghhn3fs399lkllghz717j0xyp87x0giw86ayh3h"))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Delete bundled software.  Preserve doctest_compatibility.h, which
            ;; is a wrapper library added by this package.
            (install-file "./tests/thirdparty/doctest/doctest_compatibility.h"
                          "/tmp")
            (delete-file-recursively "./tests/thirdparty")
            (install-file "/tmp/doctest_compatibility.h"
                          "./tests/thirdparty/doctest")

            ;; Adjust for the unbundled fifo_map and doctest.
            (substitute* (find-files "./tests/" "\\.h(pp)?")
              (("#include \"doctest\\.h\"") "#include <doctest/doctest.h>")
              (("#include <doctest\\.h>") "#include <doctest/doctest.h>"))
            (with-directory-excursion "tests/src"
              (let ((files (find-files "." "\\.cpp$")))
                (substitute* files
                  (("#include ?\"(fifo_map.hpp)\"" all fifo-map-hpp)
                   (string-append
                    "#include <fifo_map/" fifo-map-hpp ">")))))))
       (patches
        (search-patches "nlohmann_json_fix_char8_t.patch"))))))

(define-public jthread
  (let ((commit "0fa8d394254886c555d6faccd0a3de819b7d47f8")
        (revision "0"))
    (package
      (name "jthread")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/josuttis/jthread")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "11cq4zh7pv86c62ah5im00gxr4cw6d396dp9117z8s271j4lrp6f"))
         (snippet
          ;; NOTE: remove precompiled PDFs.
          #~(begin
              (use-modules (guix build utils))
              (for-each (lambda (file)
                          (delete-file file))
                        (find-files "." ".pdf"))
              (delete-file-recursively "doc")))))
      (outputs '("out" "doc"))
      (build-system cmake-build-system)
      (arguments
       (list
        #:phases
        #~(modify-phases %standard-phases
            (delete 'configure)
            (delete 'build)
            (add-after 'unpack 'cd-and-generate-makefile
              (lambda _
                (call-with-output-file "source/Makefile.h"
                  (lambda (port)
                    ;; GCC 2.95 fails to deal with anonymous unions in glibc's
                    ;; 'struct_rusage.h', so skip that.
                    (display "CXX17 := c++ -std=c++17 -pthread\n" port)))))
            (replace 'check
              (lambda* (#:key tests? #:allow-other-keys)
                (when tests?
                  (invoke "make" "-C" "source"))))
            (add-after 'check 'build-docs
              (lambda _
                (with-directory-excursion "tex"
                  ;; NOTE: remove strict versioning.
                  (substitute* "styles.tex"
                    (("lst@CheckVersion\\{1.6\\}")
                     "lst@CheckVersion{1.10c}"))
                  (invoke "pdflatex" "std")
                  (invoke "pdflatex" "std")))) ;Rerun to update references.
            (replace 'install
              (lambda _
                (for-each (lambda (file)
                            (install-file file
                                          (string-append #$output "/include")))
                          '("source/condition_variable_any2.hpp"
                            "source/stop_token.hpp" "source/jthread.hpp"))))
            (add-after 'install 'install-doc
              (lambda _
                (let ((out (string-append #$output:doc "/share/doc/")))
                  (mkdir-p out)
                  (copy-file "tex/std.pdf"
                             (string-append out
                                            #$name "-"
                                            #$version ".pdf"))))))))
      (native-inputs
       (list perl
             (texlive-local-tree
              (list texlive-booktabs
                    texlive-caption
                    texlive-enumitem
                    texlive-etoolbox
                    texlive-extract
                    texlive-isodate
                    texlive-jknapltx
                    texlive-listings
                    texlive-memoir
                    texlive-microtype
                    texlive-relsize
                    texlive-rsfs
                    texlive-substr
                    texlive-ulem
                    texlive-underscore
                    texlive-xcolor
                    texlive-xkeyval
                    texlive-xpatch))))
      (home-page "https://github.com/josuttis/jthread")
      (synopsis "C++ class for a joining and cooperative interruptible thread")
      (description
       "This package provides a reference implementation of @code{std::jthread},
a cooperatively interruptible thread that is joined upon destruction.")
      (license license:cc-by4.0))))

(define-public toml11
  (package
    (name "toml11")
    (version "4.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ToruNiina/toml11")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d15b50cf9jgvh3w99xh6crh03bn2dmv9bdyvzq6knsk2diql1dj"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f))
    (home-page "https://github.com/ToruNiina/toml11")
    (synopsis "TOML for modern C++")
    (description
     "@code{toml11} is a C++11 (or later) header-only toml parser/encoder
depending only on C++ standard library.

@itemize
@item It is compatible to the latest version of TOML v1.0.0.
@item It is one of the most TOML standard compliant libraries, tested with
a language agnostic test suite for TOML parsers.
@item It shows highly informative error messages.
@item It has configurable container.  You can use any random-access containers
and key-value maps as backend containers.
@item It optionally preserves comments without any overhead.
@item It has configurable serializer that supports comments, inline tables,
literal strings and multiline strings.
@item It supports user-defined type conversion from/into toml values.
@item It correctly handles UTF-8 sequences, with or without BOM.
@end itemize")
    (license license:expat)))

(define-public tomlplusplus
  (package
   (name "tomlplusplus")
   (version "3.4.0")
   (source (origin
            (method git-fetch)
            (uri (git-reference
                  (url "https://github.com/marzer/tomlplusplus")
                  (commit (string-append "v" version))))
            (file-name (git-file-name name version))
            (sha256
             (base32
              "1hvbifzcc97r9jwjzpnq31ynqnj5y93cjz4frmgddnkg8hxmp6w7"))))
   (build-system meson-build-system)
   (arguments
    (list #:configure-flags
          #~(list "-Dbuild_tests=true")
          #:phases
          #~(modify-phases %standard-phases
              (add-after 'unpack 'set-test-locales
                (lambda _
                  (substitute* "tests/meson.build"
                    (("foreach locale : test_locales" all)
                     (format #f "test_locales = [~{'~a.utf8', ~}]~%~a"
                             ;; %default-utf8-locales in (gnu packages base).
                             '("C" "de_DE" "el_GR" "en_US" "fr_FR" "tr_TR")
                             all))))))))
   ;; Tests require locales.
   (native-inputs (list cmake-minimal (libc-utf8-locales-for-target)))
   (home-page "https://marzer.github.io/tomlplusplus/")
   (synopsis "Header-only TOML config file parser and serializer for C++17")
   (description
    "This package provides header-only TOML config file parser and serializer
for C++17.")
   (license license:expat)))

(define-public xtl
  (package
    (name "xtl")
    (version "0.7.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/xtensor-stack/xtl")
             (commit version)))
       (sha256
        (base32 "1b42mjxchinsf2ylbvhyypfysg5sfphxqby53vlg82wvr23rijkz"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DBUILD_TESTS=ON")))
    (native-inputs
     (list doctest
           googletest
           nlohmann-json))
    (home-page "https://github.com/xtensor-stack/xtl")
    (synopsis "C++ template library providing some basic tools")
    (description "xtl is a C++ header-only template library providing basic
tools (containers, algorithms) used by other QuantStack packages.")
    (license license:bsd-3)))

(define-public ccls
  (package
    (name "ccls")
    (version "0.20250815.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/MaskRay/ccls")
             (commit version)))
       (sha256
        (base32 "1jl4jv1z8vxjfmkv2mvii68aqqx2nrcbd6bhzjs5dd65r23bqs6x"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     '(#:tests? #f))                    ; no check target
    (inputs
     (list rapidjson))
    (native-inputs
     (list clang-21 llvm-21))
    (home-page "https://github.com/MaskRay/ccls")
    (synopsis "C/C++/Objective-C language server")
    (description
     "@code{ccls} is a server implementing the Language Server Protocol (LSP)
for C, C++ and Objective-C languages.  It uses @code{clang} to perform static
code analysis and supports cross references, hierarchies, completion and
syntax highlighting.  @code{ccls} is derived from @code{cquery} which is not
maintained anymore.")
    (license license:asl2.0)))

(define-public concurrentqueue
  (package
    (name "concurrentqueue")
    (version "1.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cameron314/concurrentqueue/")
             (commit "3747268264d0fa113e981658a99ceeae4dad05b7")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1n5v7n27llzg7khg1jvi35jrcf9v6adw8gaic9ndxn65dp723ssy"))))
    (build-system cmake-build-system)
    (arguments '(#:tests? #false)) ;no check target
    (home-page "https://github.com/cameron314/concurrentqueue/")
    (synopsis "Multi-producer, multi-consumer lock-free concurrent queue for C++11")
    (description
     "This package provides a fast multi-producer, multi-consumer lock-free
concurrent queue for C++11.")
    (license license:bsd-2)))

(define-public ringbuffer
  (package
    (name "ringbuffer")
    (version "0.9.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/JohannesLorenz/ringbuffer")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1c57hj6zyvcjpcbwrq8c1hj5brk1bnh69ayd88ny1p0gx031sjpk"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DCMAKE_CXX_FLAGS=-Wno-error=array-bounds"
                   (string-append "-DINSTALL_LIB_DIR=" #$output "/lib"))
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'install 'install-export-header
                 (lambda _
                   (install-file "src/lib/ringbuffer_export.h"
                                 (string-append #$output
                                                "/include/ringbuffer")))))))
    (home-page "https://github.com/JohannesLorenz/ringbuffer")
    (synopsis "Lock-free multi-reader ringbuffer")
    (description
     "@code{ringbuffer} is a library containing a ringbuffer.  It is lock-free
(using atomics only), and allows multiple readers, but only one writer.")
    (license license:gpl3+)))

(define-public spscqueue
  (package
    (name "spscqueue")
    (version "1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rigtorp/SPSCQueue/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1428cj9x318afvnvnkhg0711iy4czqn86fi7ysgfhw91asa316rc"))))
    (build-system cmake-build-system)
    (home-page "https://github.com/rigtorp/SPSCQueue/")
    (synopsis "Single producer single consumer queue written in C++11")
    (description
     "This package provides a single producer single consumer wait-free and
lock-free fixed size queue written in C++11.")
    (license license:expat)))

(define-public syscmdline
  (let ((commit "0c9f3de8b11bd2f33b03bea5521bf446af4ead69")
        (revision "0"))
    (package
      (name "syscmdline")
      ;; The version string is taken from
      ;; <https://raw.githubusercontent.com/SineStriker/syscmdline/refs/heads/main/CMakeLists.txt>.
      (version (git-version "1.0.0.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url "https://github.com/SineStriker/syscmdline")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "168dij7p2kjl0qs3k5lzrnbzf2s2mbfpm83jimk028whx8cbv4jh"))))
      (build-system cmake-build-system)
      (arguments
       (list #:configure-flags
             #~(list "-DSYSCMDLINE_BUILD_STATIC=OFF" ;build a shared library
                     "-DSYSCMDLINE_BUILD_TESTS=ON")
             #:phases #~(modify-phases %standard-phases
                          (replace 'check
                            ;; There isn't currently any exposed test target.
                            (lambda* (#:key tests? #:allow-other-keys)
                              (when tests?
                                (invoke "bin/tst_basic")))))))
      (home-page "https://github.com/SineStriker/syscmdline")
      (synopsis "C++ advanced command line parser")
      (description "SysCmdLine is a C++ command line parser that is inspired by
@code{QCommandLineParser} from Qt and @code{System.CommandLine} from C#.  It
has features such as:
@itemize
@item Support sub-commands
@item Support case-insensitive parsing
@item Support global options
@item Support mutually exclusive options
@item Support short options and group flags
@item Support help text customization
@item Support localization
@item Simple tips for typo correction
@item Highly configurable
@item Friendly interface
@end itemize")
      (license license:expat))))

(define-public gperftools
  (package
    (name "gperftools")
    (version "2.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gperftools/gperftools")
             (commit (string-append "gperftools-" version))))
       (sha256
        (base32 "1mwsa4y696m8zjya0k7xzr9vsgb24dq4aq13m21hb5ygy7nh47id"))
       (file-name (git-file-name name version))))
    (build-system gnu-build-system)
    (arguments
     ;; The tests are flaky when run in parallel. For more info:
     ;; https://bugs.gnu.org/46562
     `(#:parallel-tests? #f
       ,@(if (target-riscv64?)
             `(#:make-flags (list "LDFLAGS=-latomic"))
             '())))
    (native-inputs
     (list autoconf automake libtool
           ;; For tests.
           perl))
    (home-page "https://github.com/gperftools/gperftools")
    (synopsis "Multi-threaded malloc() and performance analysis tools for C++")
    (description
     "@code{gperftools} is a collection of a high-performance multi-threaded
malloc() implementation plus some thread-friendly performance analysis
tools:

@itemize
@item tcmalloc,
@item heap profiler,
@item heap checker,
@item CPU checker.
@end itemize\n")
    (license license:bsd-3)))

(define-public gperftools-for-friction
  (let ((commit "b97c293c812c7ec3cdeccd50a89769e746c01377")
        (revision "0")
        (base-version "0.9.6"))
    (package
      (inherit gperftools)
      (name "gperftools")
      (version (git-version base-version revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/friction2d/gperftools")
               (commit (string-append "friction-" base-version))))
         (sha256
          (base32 "1ffkzlsdpcjjq8md21kr7a1q10bia77xriga6far2608rplmwsk8"))
         (file-name (git-file-name name version)))))))

(define-public cpp-httplib
  ;; this package is not graftable, as everything is implemented in a single
  ;; header
  (package
    (name "cpp-httplib")
    (version "0.20.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/yhirose/cpp-httplib")
             (commit (string-append "v" version))))
       (sha256
        (base32 "0w5klyfsaws793xb0cbkjxg7lwrdm6f3m4z4v7pzkwl957f9q70m"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     `(#:parallel-tests? #f
       #:configure-flags
       '("-DBUILD_SHARED_LIBS=ON"
         "-DHTTPLIB_TEST=ON"
         "-DHTTPLIB_COMPILE=ON"
         "-DHTTPLIB_REQUIRE_BROTLI=ON"
         "-DHTTPLIB_REQUIRE_OPENSSL=ON"
         "-DHTTPLIB_REQUIRE_ZLIB=ON")
       #:make-flags
       '(,(string-append "CXX=" (cxx-for-target)))
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'disable-network-tests
           (lambda _
             (for-each
              (lambda (test)
                (substitute* "test/test.cc"
                  (((string-append "\\(" test))
                   (string-append "(DISABLED_" test))))
              ;; There are tests requiring network access, disable them
              '("AbsoluteRedirectTest" "BaseAuthTest" "CancelTest"
                "ConnectionErrorTest"
                "ChunkedEncodingTest" "ChunkedEncodingTest"
                "ClientDefaultHeadersTest"
                "DecodeWithChunkedEncoding" "DefaultHeadersTest"
                "DigestAuthTest" "HttpsToHttpRedirectTest"
                "HostnameToIPConversionTest"
                "RangeTest" "RedirectTest" "RelativeRedirectTest"
                "SSLClientTest" "SendAPI"
                "SpecifyServerIPAddressTest"
                "TooManyRedirectTest" "UrlWithSpace"
                "YahooRedirectTest" "YahooRedirectTest")))))))
    (native-inputs
     (list curl googletest python))
    (inputs
     (list brotli openssl zlib))
    (home-page "https://github.com/yhirose/cpp-httplib")
    (synopsis "C++ HTTP/HTTPS server and client library")
    (description "cpp-httplib is a C++11 single-file cross platform blocking
HTTP/HTTPS library, easy to setup.  It can also be used as a single-header
library.")
    (license license:expat)))

(define-public rapidfuzz-cpp
  (package
    (name "rapidfuzz-cpp")
    (version "3.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/rapidfuzz/rapidfuzz-cpp")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ma2hpp4c53fwjb8yi7rpkgivhsw7bkd8agw3sw5zwdlwsks88xv"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DRAPIDFUZZ_BUILD_TESTING=ON")))
    (native-inputs (list catch2-2))
    (home-page "https://github.com/rapidfuzz/rapidfuzz-cpp")
    (synopsis "Rapid fuzzy string matching using the Levenshtein Distance")
    (description
     "RapidFuzz is a fast string matching library for Python and C++, which is
using the string similarity calculations from FuzzyWuzzy.")
    (license license:expat)))

(define-public cpplint
  (package
    (name "cpplint")
    (version "2.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cpplint/cpplint")
              (commit version)))
       (sha256
        (base32 "0n9v4zayxp2r6lhmsi4xpk5lnjs4x6h6p7isr86xyhm7mjxd7jp1"))
       (file-name (git-file-name name version))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 222 passed
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (substitute* "pyproject.toml"
                (("\"pytest-cov\", ") "")))))))
    (native-inputs
     (list python-pytest
           python-pytest-timeout
           python-setuptools
           python-testfixtures))
    (home-page "https://github.com/cpplint/cpplint")
    (synopsis "Static code checker for C++")
    (description "@code{cpplint} is a command-line tool to check C/C++ files
for style issues following Google’s C++ style guide.  While Google maintains
its own version of the tool, this is a fork that aims to be more responsive
and make @code{cpplint} usable in wider contexts.")
    (license license:bsd-3)))

(define-public readerwriterqueue
  (package
    (name "readerwriterqueue")
    (version "1.0.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cameron314/readerwriterqueue")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0dy77avwfcidxhzj249b1qfg0m86fzz624gi62ddpvm0dmds0h0m"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f                       ;no make instructions
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'keep-license-out-of-include-dir
            (lambda _
              (substitute* "CMakeLists.txt"
                (("(readerwritercircularbuffer\\.h )LICENSE.md" _ f) f)))))))
    (home-page "https://github.com/cameron314/readerwriterqueue")
    (synopsis "Fast single-producer single-consumer lock free queue")
    (description "readerwriterqueue provides a lock free queue supporting
a two-thread use case (one consuming, one producing).  Features include:
@itemize
@item compatible with C++11 (supports moving objects instead of making copies)
@item fully generic (templated container of any type); just like
@code{std::queue}, you never need to allocate memory for elements yourself
@item allocates memory up front, in contiguous blocks
@item provides a @code{try_enqueue} method which is guaranteed never to allocate
memory
@item provides an enqueue method which can dynamically grow the size of the
queue as needed
@item Completely wait-free (no compare-and-swap loop).  Enqueue and dequeue are
always O(1) (not counting memory allocation)
@item On x86, the memory barriers compile down to no-ops
@end itemize")
    (license (list license:bsd-2
                   license:zlib))))     ;embedded in atomicops.h

(define-public reproc
  (package
    (name "reproc")
    (version "14.2.5")
    (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/DaanDeMeyer/reproc")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "07h11rzhvplgmd420v650h8abyvwcbws4w1xlq8x18nxbp4nnqn1"))))
   (build-system cmake-build-system)
   (arguments
    (list #:tests? #f     ; No tests.
          #:configure-flags #~(list "-DBUILD_SHARED_LIBS=ON"
                                    "-DREPROC++=ON")))
   (native-inputs
    (list pkg-config))
   (synopsis "Process IO library")
   (description "reproc (Redirected Process) is a C/C++ library that
simplifies starting, stopping and communicating with external programs.  The
main use case is executing command line applications directly from C or C++
code and retrieving their output.")
   (home-page "https://github.com/DaanDeMeyer/reproc")
   (license license:expat)))

(define-public scn
  (package
    (name "scn")
    (version "4.0.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/eliaskosunen/scnlib")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (patches (search-patches "scn-fast-float-compat.patch"))
              (sha256
               (base32 "0lnb9r004y75n4s4pd3k58cdcjpcylhdgr5phwja713g3dd40im8"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags #~(list "-DSCN_USE_EXTERNAL_GTEST=yes"
                                     "-DSCN_USE_EXTERNAL_BENCHMARK=yes"
                                     "-DSCN_USE_EXTERNAL_FAST_FLOAT=yes"
                                     "-DBUILD_SHARED_LIBS=yes")))
    (propagated-inputs (list fast-float))
    (native-inputs (list googletest googlebenchmark))
    (home-page "https://scnlib.dev/")
    (synopsis "Type-safe text parsing library")
    (description "@code{scn} is a text parsing library for C++.  It can
be used as a safe alternative to @code{scanf} or as a fast alternative to
@code{IOStreams}, analogous to @code{fmt}.")
    (license license:asl2.0)))

(define-public sobjectizer
  (package
    (name "sobjectizer")
    (version "5.8.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Stiffstream/sobjectizer")
             (commit (string-append "v." version))))
       (sha256
        (base32 "0ya5xlgm3arvzvcnsajw03kc3cibbdbap9p7kgpxn00byqbxixr7"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     `(#:tests? #f
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'change-directory
           (lambda _
             (chdir "dev"))))))
    (home-page "https://stiffstream.com/en/products/sobjectizer.html")
    (synopsis "Cross-platform actor framework for C++")
    (description
     "SObjectizer is a cross-platform \"actor frameworks\" for C++.
SObjectizer supports not only the Actor Model but also the Publish-Subscribe
Model and CSP-like channels.  The goal of SObjectizer is to simplify
development of concurrent and multithreaded applications in C++.")
    (license license:bsd-3)))

(define-public taskflow
  (package
    (name "taskflow")
    (version "3.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/taskflow/taskflow")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08z7vif8lk4jri9m77j9gqyyv7nwza5qfgab0bk5gl9akb63qh5k"))))
    (build-system cmake-build-system)
    (home-page "https://taskflow.github.io/")
    (synopsis
     "General-purpose parallel and heterogeneous task programming system")
    (description
     "Taskflow is a C++ library for writing parallel and heterogeneous task
programs.")
    (license license:expat)))

(define-public kokkos
  (package
    (name "kokkos")
    (version "4.6.02")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kokkos/kokkos")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pfrxqjirm8qccb9k1krlw9fh0qlva62q6gyc6j7yz0zvdrdyi59"))
       (modules '((guix build utils)))
       (snippet
        ;; Remove bundled googletest.
        #~(delete-file-recursively "tpls/gtest"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           ;; deal.II uses only the serial backend, so do not enable the
           ;; others yet.
           #~(list "-DBUILD_SHARED_LIBS=ON"
                   "-DKokkos_ENABLE_SERIAL=ON"
                   "-DKokkos_ENABLE_TESTS=ON"
                   "-DKokkos_ENABLE_EXAMPLES=ON"
                   "-DKokkos_ENABLE_HWLOC=ON"
                   "-DKokkos_ENABLE_MEMKIND=ON")
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'install-license-files 'remove-cruft
                 (lambda _
                   (delete-file
                    (string-append #$output "/share/doc/"
                                   #$name "-" #$version
                                   "/LICENSE_FILE_HEADER")))))))
    (native-inputs
     (list googletest python))
    (inputs
     (list `(,hwloc "lib") memkind))
    (home-page "https://github.com/kokkos/kokkos")
    (synopsis "C++ abstractions for parallel execution and data management")
    (description
     "Kokkos Core implements a programming model in C++ for writing performance
portable applications targeting all major HPC platforms.  For that purpose it
provides abstractions for both parallel execution of code and data management.
Kokkos is designed to target complex node architectures with N-level memory
hierarchies and multiple types of execution resources.")

    ;; Code exhibits integer size mismatches when compiled on 32-bit systems.
    (supported-systems %64bit-supported-systems)

    ;; This code can benefit from SIMD optimizations; tuning gives an effect
    ;; equivalent to setting the 'KOKKOS_ARCH_NATIVE' CMake flag, except for
    ;; the configuration metadata recorded in 'Kokkos_Core.cpp'.
    (properties '((tunable? . #t)))

    (license license:asl2.0))) ; With LLVM exception

(define-public kokkos-kernels
  (package
    (name "kokkos-kernels")
    ;; Synchronize with Kokkos version.
    (version (package-version kokkos))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/kokkos/kokkos-kernels")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        ;; Version 4.6.02.
        (base32 "05g4dp1359rsx0y2wrg2yv4zx3aq5anxr8jgb2c5f1ay3nq3639s"))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f
           #:configure-flags
           #~(list "-DBUILD_SHARED_LIBS=ON")))
    (inputs
     (list kokkos
           openblas))
    (properties '((tunable? . #t)))
    (home-page "https://kokkos.org")
    (synopsis
     "Math kernels for Kokkos")
    (description "KokkosKernels implements local computational kernels for
linear algebra and graph operations, using the Kokkos shared-memory parallel
programming model.  \"Local\" means not using MPI, or running within a
single MPI process without knowing about MPI.")
    (license license:asl2.0))) ;with LLVM exception

(define-public kokkos-fft
  (package
    (name "kokkos-fft")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/kokkos/kokkos-fft")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256 (base32 "0skajkzkrmlsfzrzkvspzqf6z9wqvs529cmknzhk4mhn917pykh6"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DKokkosFFT_DEPENDENCY_POLICIES=INSTALLED"
                   "-DKokkosFFT_ENABLE_TESTS=ON")))
    (inputs
     (list kokkos
           fftw
           fftwf))
    (native-inputs
     (list googletest))
    (home-page "https://kokkosfft.readthedocs.io/")
    (synopsis "Shared-memory FFT for the Kokkos ecosystem")
    (description "Kokkos-fft is an experimental FFT interface for the
Kokkos C++ environment.  It implements local interfaces between Kokkos
and FFT libraries such as FFTW, cufft, hipfft (rocfft), and oneMKL.
\"Local\" means not using MPI, or running within a single MPI process
without knowing about MPI.")
    ;; dual licensed, asl2.0 with LLVM exception
    (license (list license:expat license:asl2.0))))

(define-public tweeny
  (package
    (name "tweeny")
    (version "3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mobius3/tweeny")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1adm4c17pi7xf3kf6sjyxibz5rdg1ka236p72xsm6js4j9gzlbp4"))))
    (arguments
     '(#:tests? #f))                    ;no check target
    (build-system cmake-build-system)
    (home-page "https://mobius3.github.io/tweeny/")
    (synopsis "Modern C++ tweening library")
    (description "@code{Tweeny} is an inbetweening library designed for the
creation of complex animations for games and other beautiful interactive
software.  It leverages features of modern @code{C++} to empower developers with
an intuitive API for declaring tweenings of any type of value, as long as they
support arithmetic operations.  The goal of @code{Tweeny} is to provide means to
create fluid interpolations when animating position, scale, rotation, frames or
other values of screen objects, by setting their values as the tween starting
point and then, after each tween step, plugging back the result.")
    (license license:expat)))

(define-public abseil-cpp-20220623
  (package
    (name "abseil-cpp")
    (version "20220623.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/abseil/abseil-cpp")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1cmchfcqp85yp5hc3i47xv3i14v0f2wd5h2jblvcjjmjyhji1bwr"))
              (patches
               (search-patches "abseil-cpp-20220623.1-no-kepsilon-i686.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
       #:configure-flags
       (if (%current-target-system)
          #~'("-DBUILD_SHARED_LIBS=ON")
          ;; The following convoluted expression has been crafted to avoid
          ;; changing the derivation when removing inheritance from
          ;; abseil-cpp-20200923.3.
          ;; TODO: Simplify and try to remove CMAKE_EXE_LINKER_FLAGS for
          ;; next world-rebuild.
          #~(cons*
              "-DABSL_BUILD_TESTING=ON"
              (delete
                "-DABSL_RUN_TESTS=ON"
                (list "-DBUILD_SHARED_LIBS=ON"
                      "-DABSL_RUN_TESTS=ON"
                      "-DABSL_USE_EXTERNAL_GOOGLETEST=ON"
                       ;; Needed, else we get errors like:
                       ;; ld: CMakeFiles/absl_periodic_sampler_test.dir/internal/periodic_sampler_test.cc.o:
                       ;;   undefined reference to symbol '_ZN7testing4Mock16UnregisterLockedEPNS_8internal25UntypedFunctionMockerBaseE'
                       ;; ld: /gnu/store/...-googletest-1.10.0/lib/libgmock.so:
                       ;;   error adding symbols: DSO missing from command line
                       ;; collect2: error: ld returned 1 exit status
                       "-DCMAKE_EXE_LINKER_FLAGS=-lgtest -lpthread -lgmock"))))
       #:phases
       #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-max
            (lambda _
              (substitute* "absl/debugging/failure_signal_handler.cc"
                (("std::max\\(SIGSTKSZ, 65536\\)")
                 "std::max<size_t>(SIGSTKSZ, 65536)"))))
          ;; TODO: Remove phase unconditionally for next world-rebuild.
          #$@(if (%current-target-system)
                 #~()
                 #~((add-before 'configure 'remove-gtest-check
                      (lambda _
                        (substitute* "CMakeLists.txt"
                          (("check_target\\(gtest\\)") "")
                          (("check_target\\(gtest_main\\)") "")
                          (("check_target\\(gmock\\)") "")))))))))
    (native-inputs
     (list googletest-1.12))
    (home-page "https://abseil.io")
    (synopsis "Augmented C++ standard library")
    (description "Abseil is a collection of C++ library code designed to
augment the C++ standard library.  The Abseil library code is collected from
Google's C++ code base.")
    (license license:asl2.0)))

(define-public abseil-cpp
  (let ((base abseil-cpp-20220623))
    (package
      (inherit base)
      (name "abseil-cpp")
      (version "20250814.1")
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/abseil/abseil-cpp")
                      (commit version)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1wm2271hwy2pnfv9b5iy0y9xvbhiwffdf9i6s3dn89k630wh6928"))
                (patches
                 (search-patches "abseil-cpp-20220623.1-no-kepsilon-i686.patch"))))
      (arguments
       (substitute-keyword-arguments arguments
         ((#:configure-flags flags #~'())
          (if (target-riscv64?)
              #~(cons* "-DCMAKE_SHARED_LINKER_FLAGS=-latomic"
                       #$flags)
              flags))
         ((#:phases phases)
          #~(modify-phases #$phases
              (add-before 'check 'set-env-vars
                (lambda* (#:key inputs #:allow-other-keys)
                 ;; absl_time_test requires this environment variable.
                 (setenv "TZDIR" (string-append #$(package-source this-package)
                                                "/absl/time/internal/cctz/testdata/zoneinfo"))))
              #$@(cond
                  ((target-riscv64?)
                   #~((replace 'check
                        (lambda* (#:key tests? #:allow-other-keys)
                          (when tests?
                            (setenv "CTEST_OUTPUT_ON_FAILURE" "1")
                            (invoke
                             "ctest" "-E"
                             "absl_symbolize_test|absl_log_format_test"))))))
                  ((target-32bit?)
                   #~((replace 'check
                        (lambda* (#:key tests? #:allow-other-keys)
                          (when tests?
                            (setenv "CTEST_OUTPUT_ON_FAILURE" "1")
                            (invoke
                             "ctest" "-E"
                             ;; This test was fixed on 2026-08-26 by commit
                             ;; c521584590af5291ca576e625525c3b16ba05c8b.
                             "absl_kernel_timeout_internal_test"))))))
                  (else #~()))))))
      (native-inputs
       (modify-inputs native-inputs
         (replace "googletest" googletest))))))

(define-public abseil-cpp-20250127
  (let ((base abseil-cpp))
    (package
      (inherit base)
      (name "abseil-cpp")
      (version "20250127.1")
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/abseil/abseil-cpp")
                      (commit version)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0r2j360csym12jlgmcy92rgwdmng63shchxvfmln3j5402lv0g21"))
                (patches
                 (search-patches "abseil-cpp-20220623.1-no-kepsilon-i686.patch")))))))

(define (abseil-cpp-for-c++-standard base version)
  (hidden-package
   (package/inherit base
     (arguments
      (substitute-keyword-arguments arguments
        ((#:configure-flags flags)
         #~(cons* #$(string-append "-DCMAKE_CXX_STANDARD="
                                   (number->string version))
                  #$flags)))))))

(define (make-static-abseil-cpp version)
  (let ((base abseil-cpp))
    (hidden-package
     (package/inherit base
       (arguments
        (substitute-keyword-arguments arguments
          ((#:configure-flags flags)
           #~(cons* "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
                    (delete "-DBUILD_SHARED_LIBS=ON" #$flags)))))))))

(define-public abseil-cpp-cxxstd17
  (abseil-cpp-for-c++-standard abseil-cpp 17))  ;XXX: the default with GCC 11?

(define-public abseil-cpp-cxxstd11
  (abseil-cpp-for-c++-standard abseil-cpp-20220623 11)) ;last version on C++11

(define-public static-abseil-cpp
  (make-static-abseil-cpp abseil-cpp))

(define-public miniaudio
  (package
    (name "miniaudio")
    (version "0.11.25")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mackron/miniaudio")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0v5pk1kfs7gyfsh4n7ypamyd26vckkyx0dm6dm7q6y7fkzlzhkfs"))
       (patches (search-patches "miniaudio-CVE-2026-32837.patch"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (delete 'configure)
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-directory-excursion "tests/_build"
                  (let ((tests '("conversion" "filtering" "generation")))
                    (mkdir "bin")
                    ;; Compile tests
                    (for-each (lambda (test)
                                (invoke "gcc"
                                        (string-append "../" test "/" test
                                                       ".c")
                                        "-o"
                                        (string-append "bin/" test)
                                        "-ldl"
                                        "-lm"
                                        "-lpthread"
                                        "-Wall"
                                        "-Wextra"
                                        "-Wpedantic")
                                (let ((bin (string-append "./bin/" test)))
                                  (if (string= test "filtering")
                                      ;; NOTE: the 'filtering' test
                                      ;; requires an input file.
                                      (invoke bin bin)
                                      (invoke bin))))
                              tests))))))
          (replace 'install
            (lambda _
              (install-file "miniaudio.h"
                            (string-append #$output "/include"))
              (copy-recursively "extras"
                                (string-append #$output
                                               "/include/extras/")))))))
    (home-page "https://miniaud.io")
    (synopsis "Audio playback and capture library for C and C++")
    (description
     "Miniaudio is an audio playback and capture library for C and C++.  It is
made up of a single source file and has no external dependencies.")
    (properties '((lint-hidden-cve "CVE-2026-32837")))
    (license license:expat)))

;; Deprecated on 2026-07-08.
(define-deprecated/public-alias lexy
  (@ (gnu packages compiler-tools) lexy))

;; Deprecated on 2026-07-08.
(define-deprecated/public-alias pegtl
  (@ (gnu packages compiler-tools) pegtl))

(define-public psascan
  (package
    (name "psascan")
    (version "0.1.0")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://www.cs.helsinki.fi/group"
                                  "/pads/software/pSAscan"
                                  "/pSAscan-" version ".tar.bz2"))
              (sha256
               (base32
                "1cphk4gf202nzkxz6jdjzls4zy27055gwpm0r8cn99gr6c8548cy"))
              (modules '((guix build utils)))
              (snippet '(begin (substitute* '("src/Makefile"
                                              "tools/delete-bytes-255/Makefile")
                                 (("-march=native") ""))))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #false ;there are none
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir (lambda _ (chdir "src")))
          (delete 'configure)
          (replace 'install
            (lambda _
              (install-file "psascan"
                            (string-append #$output "/bin")))))))
    (inputs (list libdivsufsort))
    (properties '((tunable? . #t)))
    (home-page "https://www.cs.helsinki.fi/group/pads/pSAscan.html")
    (synopsis "Parallel external memory suffix array construction")
    (description "This package contains an implementation of the parallel
external-memory suffix array construction algorithm called pSAscan.  The
algorithm is based on the sequential external-memory suffix array construction
algorithm called SAscan.")
    ;; Code exhibits integer size mismatches when compiled on 32-bit systems.
    (supported-systems %64bit-supported-systems)
    (license license:expat)))

(define-public cxxopts
  (package
    (name "cxxopts")
    (version "3.2.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/jarro2783/cxxopts")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0cvpgp4p4nfwnivv0399hnm311xlrkwx0n5jnrw8aj7v1jipgqb8"))))
    (build-system cmake-build-system)
    (synopsis "Lightweight C++ command line option parser")
    (description
     "A lightweight header-only C++ option parser library, supporting the
standard GNU style syntax for options.")
    (home-page "https://github.com/jarro2783/cxxopts/wiki")
    (license license:expat)))

(define-public folly
  (package
    (name "folly")
    (version "2025.11.10.00")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/facebook/folly")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "11gdrc2jhb9dzjgpq6h3p5453f8gyvv4ngsnrqi4rylfil8a3b3i"))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; Tests must be explicitly enabled
      ;;#:configure-flags #~(list "-DBUILD_TESTS=ON")
      ;; Leave tests disabled; see https://github.com/facebook/folly/issues/2246
      #:tests? #f))
    (propagated-inputs
     (list boost gflags glog liburing))
    (inputs
     (list bzip2
           double-conversion
           fast-float
           fmt
           libaio
           libevent
           libiberty
           libsodium
           libunwind
           lz4
           openssl
           snappy
           zlib
           `(,zstd "lib")))
    (native-inputs
     (list googletest))
    (synopsis "Collection of C++ components complementing the standard library")
    (description
     "Folly (acronymed loosely after Facebook Open Source Library) is a library
of C++14 components that complements @code{std} and Boost.")
    (home-page "https://github.com/facebook/folly/wiki")
    ;; 32-bit is not supported: https://github.com/facebook/folly/issues/103
    (supported-systems '("aarch64-linux" "x86_64-linux"))
    (license license:asl2.0)))

(define-public poco
  (package
    (name "poco")
    (version "1.15.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/pocoproject/poco")
                    (commit (string-append "poco-" version "-release"))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0fzf46y7rga233nsg7d1jc6xa83i6qajxil6rak1z2z2bmhk5xa8"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DENABLE_TESTS=ON" "-DENABLE_CRYPTO=ON"
                                "-DENABLE_NETSSL=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'check-setenv
            (lambda _
              (setenv "HOME" "/tmp")
              (setenv "TMPDIR" "/tmp")))
          (add-after 'unpack 'disable-problematic-tests
            (lambda _
              (substitute* (list "Foundation/CMakeLists.txt" ; XXX: fails.
                                 ;; Require network access.
                                 "Net/CMakeLists.txt"
                                 "MongoDB/CMakeLists.txt"
                                 "Redis/CMakeLists.txt"
                                 ;; Requires network access and uses certificates
                                 ;; that will expire.
                                 "NetSSL_OpenSSL/CMakeLists.txt")
                (("ENABLE_TESTS") "FALSE")))))))
    (inputs (list openssl))
    (home-page "https://pocoproject.org/")
    (synopsis "Portable C++ components")
    (description "This package provides a collection of C++ libraries intended
to be useful for building network-based applications.")
    (license license:boost1.0)))

(define-public aws-crt-cpp
  (package
    (name "aws-crt-cpp")
    ;; Update only when updating aws-sdk-cpp, and when updating also update
    ;; versions of library dependencies linked from from
    ;; https://github.com/awslabs/aws-crt-cpp/tree/{aws-crt-cpp commit}/crt
    (version "0.32.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/awslabs/aws-crt-cpp")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0hl62qngg3qcm4dykv89bm2sn5wn8p1ik0vb79d7djq3r1bblzks"))))
    (build-system cmake-build-system)
    (arguments
     '(#:configure-flags
       (list "-DBUILD_DEPS=OFF"
             "-DBUILD_SHARED_LIBS=ON"
             (string-append "-DCMAKE_PREFIX_PATH="
                          (assoc-ref %build-inputs "aws-c-common"))
             "-DENABLE_NET_TESTS=OFF")))
    (propagated-inputs
     (list aws-c-auth
           aws-c-cal
           aws-c-event-stream
           aws-c-http
           aws-c-mqtt
           aws-c-s3))
    (synopsis "C++ wrapper for Amazon Web Services C libraries")
    (description "The AWS Common Runtime (CRT) library provides a C++ wrapper
implementation for the following @acronym{AWS,Amazon Web Services} C libraries:
aws-c-auth, aws-c-cal, aws-c-common, aws-c-compression, aws-c-event-stream,
aws-c-http, aws-c-io, aws-c-mqtt, aws-checksums, and s2n.")
    (home-page "https://github.com/awslabs/aws-crt-cpp")
    (license license:asl2.0)))

(define-public aws-sdk-cpp
  (package
    (name "aws-sdk-cpp")
    ; When updating also check for a tagged update to aws-crt-cpp from
    ; https://github.com/aws/aws-sdk-cpp/tree/main/crt
    (version "1.11.541")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/aws/aws-sdk-cpp")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0lvsskwpniip1m75w00aqa3ic1337r2c6a6brvgs6ff2qqi27cdg"))))
    (build-system cmake-build-system)
    (arguments
     '(;; Tests are run during the build phase.
       #:tests? #f
       #:configure-flags
       (list "-DBUILD_DEPS=OFF"
             "-DBUILD_SHARED_LIBS=ON"
             (string-append "-DCMAKE_PREFIX_PATH="
                            (assoc-ref %build-inputs "aws-c-common")))))
    (propagated-inputs
     (list aws-crt-cpp))
    (inputs
     (list curl pulseaudio zlib))
    (synopsis "Amazon Web Services SDK for C++")
    (description
     "The AWS SDK for C++ provides a C++11 interface to the @acronym{AWS,Amazon
Web Services} API.  AWS provides on-demand computing infrastructure and software
services including database, analytic, and machine learning technologies.")
    (home-page "https://github.com/aws/aws-sdk-cpp")
    (license license:asl2.0)))

(define-public libexpected
  (package
    (name "libexpected")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/TartanLlama/expected")
             (commit (string-append "v" version))
             ;; NOTE: Requires TL_CMAKE from custom
             ;; repository. Should not affect reproducibility.
             (recursive? #t)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "119jhawkw33gb41pmki5di3vk7pki6pj6a1i394r6saqwvxkblzv"))
       (patches (search-patches "libexpected-use-provided-catch2.patch"))))
    (build-system cmake-build-system)
    (native-inputs
     (list catch2-2))
    (synopsis "C++11/14/17 std::expected with functional-style extensions")
    (description "@code{std::expected} is proposed as the preferred way to
represent objects which will either have an expected value, or an unexpected
value giving information about why something failed.  Unfortunately, chaining
together many computations which may fail can be verbose, as error-checking
code will be mixed in with the actual programming logic.  This implementation
provides a number of utilities to make coding with expected cleaner.")
    (home-page "https://tl.tartanllama.xyz/")
    (license license:cc0)))

(define-public libfccp
  ;; Header-only library without any official release versions available.
  (let ((commit "4ade42d5f8c454c6c57b3dce9c51c6dd02182a66")
        (revision "0"))
    (package
      (name "libfccp")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/ben-strasser/fast-cpp-csv-parser")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1y7ads97gkrjg1jc532n8gmjry0qhqxginw1gq7b4lk9s0pyl540"))))
      (build-system copy-build-system)
      (arguments
       (list
        #:install-plan
        #~`(("csv.h" "include/libfccp/"))))
      (synopsis "Fast header-only library for reading CSV files")
      (description
       "This is a small, easy-to-use and fast header-only library for reading
comma separated value (CSV) files.")
      (home-page "https://github.com/ben-strasser/fast-cpp-csv-parser")
      (license license:bsd-3))))

(define-public immer
  (package
    (name "immer")
    (version "0.9.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/arximboldi/immer")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32 "04ckvmi391pspqiglzgi8h57gwr8822xhlrg5qdxf5yg6scgkfj2"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:modules `((guix build cmake-build-system)
                  ((guix build gnu-build-system) #:prefix gnu:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check (assoc-ref gnu:%standard-phases 'check)))))
    (inputs (list boost libgc c-rrb))
    (native-inputs (list catch2-3.5 doctest fmt pkg-config))
    (home-page "https://sinusoid.es/immer")
    (synopsis "Immutable data structures")
    (description "Immer is a library of persistent and immutable data structures
written in C++.")
    (properties '((lint-hidden-cpe-vendors . ("immer_project"))))
    (license license:boost1.0)))

(define-public zug
  (package
   (name "zug")
   (version "0.1.2")
   (source (origin
            (method git-fetch)
            (uri (git-reference
                  (url "https://github.com/arximboldi/zug")
                  (commit (string-append "v" version))))
            (file-name (git-file-name name version))
            (sha256
             (base32 "1fy6wvvlp1253lzh66zcq5sp656jxvanxf7iq8pi37ymjq5fyynh"))
            (modules '((guix build utils)))
            (snippet #~(delete-file-recursively "tools"))))
   (build-system cmake-build-system)
   (arguments
    (list
     #:modules `((guix build cmake-build-system)
                 ((guix build gnu-build-system) #:prefix gnu:)
                 (guix build utils))
     #:phases
     #~(modify-phases %standard-phases
         (replace 'check (assoc-ref gnu:%standard-phases 'check)))))
   (native-inputs (list boost catch2-2))
   (home-page "https://sinusoid.es/zug")
   (synopsis "Higher-order sequence transformers")
   (description "Zug is a C++ library providing transducers, that is,
composable sequential transformations.")
   (license license:boost1.0)))

(define-public lager
  (package
   (name "lager")
   (version "0.1.3")
   (source (origin
            (method git-fetch)
            (uri (git-reference
                  (url "https://github.com/arximboldi/lager")
                  (commit (string-append "v" version))))
            (file-name (git-file-name name version))
            (sha256
             (base32 "123a75qklhiyic3yaj74h4p8jav2m92x9ssjnfsdiilhycp4p764"))))
   (build-system cmake-build-system)
   (arguments (list #:configure-flags #~(list "-Dlager_BUILD_EXAMPLES=no")
                    #:modules `((guix build cmake-build-system)
                                ((guix build gnu-build-system) #:prefix gnu:)
                                (guix build utils))
                    #:phases
                    #~(modify-phases %standard-phases
                        (add-after 'unpack 'delete-failing-tests
                          (lambda _
                            (delete-file-recursively "test/event_loop")))
                        (replace 'check (assoc-ref gnu:%standard-phases 'check)))))
   (inputs (list boost-1.83 immer zug))
   (native-inputs (list catch2-2 cereal))
   (home-page "https://sinusoid.es/lager")
   (synopsis "Library for value-oriented design")
   (description "Lager is a library for value-oriented design implementing
the unidirectional data-flow architecture.  Apart from a store and various
event loops it also provides lenses and cursors.")
   (license license:expat)))

(define-public atomic-queue
  (package
    (name "atomic-queue")
    (version "1.6.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/max0x7ba/atomic_queue")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1qr9wi017pb62cfga91prxgqjsz4y2jr8fyp4dvfccwr2pynwrnh"))))
    (build-system meson-build-system)
    (arguments
     `(#:configure-flags '("-Dbenchmarks=false")
       #:phases
       (modify-phases %standard-phases
         ,@(if (%current-target-system)
               `(;; boost is a test dependency. We don't run tests when
                 ;; cross-compiling. Disable all targets that depend on it.
                 (add-after 'unpack 'do-not-check-for-boost
                   (lambda _
                     (substitute* "meson.build"
                       (("unit_test_framework = [^\n]*" all)
                        "unit_test_framework = disabler()")))))
               '())
         (replace 'check
           (lambda* (#:key tests? #:allow-other-keys)
             (when tests?
               (invoke "./tests"))))
         (replace 'install
           (lambda* (#:key outputs #:allow-other-keys)
             (copy-recursively "../source/include/atomic_queue"
                               (string-append (assoc-ref outputs "out")
                                              "/include/atomic_queue")))))))
     (native-inputs
      (list boost
            pkg-config))
    (home-page "https://github.com/max0x7ba/atomic_queue")
    (synopsis "C++ lockless queue")
    (description
     "This package contains a C++11 multiple-producer-multiple-consumer lockless
queues header library based on circular buffer with @code{std::atomic}.")
    (license license:expat)))

(define-public magic-enum
  (package
    (name "magic-enum")
    (version "0.9.6")
    (home-page "https://github.com/Neargye/magic_enum")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url home-page)
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "15lxn4sjwygxyq4am3jbwl0m7lb0fw8w39fghgm7a8klcwavv4yn"))))
    (build-system cmake-build-system)
    (synopsis "C++17 header only library for compile time reflection of enums")
    (description "Magic Enum offers static reflection of enums, with
conversions to and from strings, iteration and related functionality.")
    (license license:expat)))

(define-public mcpp
  (package
    (name "mcpp")
    (version "2.7.2")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://sourceforge/mcpp/mcpp/"
                                  "V." version "/mcpp-" version ".tar.gz"))
              (sha256
               (base32
                "0r48rfghjm90pkdyr4khxg783g9v98rdx2n69xn8f6c5i0hl96rv"))))
    (build-system gnu-build-system)
    (arguments
     (list #:configure-flags
           #~(list "--enable-mcpplib"
                   "--disable-static"
                   (string-append "CFLAGS=-g -O2"
                                  " -Wno-error=incompatible-pointer-types"
                                  " -Wno-error=implicit-function-declaration"))))
    (home-page "https://mcpp.sourceforge.net/")
    (synopsis "C/C++ preprocessor")
    (description
     "@code{mcpp} is Matsui's CPP implementation precisely conformed to
standards.")
    (license license:bsd-2)))

(define-public merve
  (package
    (name "merve")
    (version "1.2.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/nodejs/merve")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "13ck2dd1wykkiskbh4z27mp71jl8v04121cjsxj5yv8l00s51dqa"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:imported-modules (append %cmake-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '((guix build cmake-build-system)
                  ((guix build pyproject-build-system) #:prefix py:)
                  (guix build utils))
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS=ON"
              "-DGit_FOUND=TRUE"  ;<https://github.com/nodejs/merve/issues/58>
              "-DMERVE_USE_SIMDUTF=ON")
      #:phases
      #~(modify-phases %standard-phases
          ;; The Zip format does not support timestamps before 1980.
          (add-after 'unpack 'ensure-no-mtimes-pre-1980
            (assoc-ref py:%standard-phases 'ensure-no-mtimes-pre-1980)))))
    (native-inputs (list googletest pkg-config python))
    (inputs (list simdutf))
    (home-page "https://github.com/nodejs/merve")
    (synopsis "Lexer for extracting named exports from CommonJS modules")
    (description "Merve is a fast C++ lexer for extracting named exports from
CommonJS modules.  This library performs static analysis to detect CommonJS
export patterns without executing the code.")
    (license (list license:asl2.0 license:expat)))) ;dual-licensed

(define-public nbytes
  (package
    (name "nbytes")
    (version "0.1.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/nodejs/nbytes")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0022x040hzl98wkwizx7z73xg88gs8g439fjx65x5vm46rd93l3s"))))
    (build-system cmake-build-system)
    (arguments (list #:configure-flags #~(list "-DBUILD_SHARED_LIBS=ON")))
    (native-inputs (list googletest))
    (home-page "https://github.com/nodejs/nbytes")
    (synopsis "C++ library for manipulating bytes")
    (description "The @code{nbytes} library contains various functions for
manipulating bytes.  It is extracted from the Node.js core.")
    (license license:expat)))

(define-public cli11
  (package
    (name "cli11")
    (version "2.7.2")
    (source
      (origin
        (method git-fetch)
        (uri (git-reference
              (url "https://github.com/CLIUtils/CLI11")
              (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "0s4jin8w42nnprrpgxmp03yq8kv2j1zb8g9v8sjzy6pzc7njylwl"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DCLI11_SINGLE_FILE=OFF"
                   "-DCLI11_BUILD_EXAMPLES=OFF")))
    (native-inputs
     (list catch2 doxygen googletest))
    (synopsis "Command line parser for C++11")
    (description
     "CLI11 is a command line parser for C++11 and beyond that provides a rich
feature set with a simple and intuitive interface.")
    (home-page "https://cliutils.github.io/CLI11/")
    (license license:bsd-3)))

(define-public caf
  (package
    (name "caf")
    (version "1.0.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/actor-framework/actor-framework")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1za7yja76csa0jnvkyavg2hc5zcc00za46c4x2fq42skh1apqcnl"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DCAF_ENABLE_EXAMPLES=OFF")))
    (inputs
     (list openssl))
    (synopsis "C++ implementation of the actor model")
    (description "The C++ Actor Framework (CAF) offers a high-level C++17
programming environment using the actor model for concurrent, distributed
computation.")
    (home-page "https://www.actor-framework.org/")
    (license license:bsd-3)))

(define-public clipper
  (package
    (name "clipper")
    (version "6.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://sourceforge/polyclipping"
                           "/clipper_ver" version ".zip"))
       (sha256
        (base32 "09q6jc5k7p9y5d75qr2na5d1gm0wly5cjnffh127r04l47c20hx1"))))
    (build-system cmake-build-system)
    (arguments
     `(#:tests? #f                      ;no check target
       #:phases (modify-phases %standard-phases
                  (replace 'unpack
                    (lambda* (#:key source #:allow-other-keys)
                      (and (invoke "unzip" source)
                           (chdir "cpp")))))))
    (native-inputs
     `(("unzip" ,unzip)))
    (home-page "https://sourceforge.net/projects/polyclipping")
    (synopsis "Polygon and line clipping and offsetting library")
    (description
     "The Clipper library performs line & polygon clipping - intersection,
union, difference & exclusive-or, and line & polygon offsetting.
The library is based on Vatti's clipping algorithm.")
    (license license:boost1.0)))

(define-public clipper2
  (package
    (inherit clipper)
    (name "clipper2")
    (version "1.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/AngusJohnson/Clipper2")
             (commit (string-append "Clipper2_" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1w8cmx712k45cb8gh9dakmbmybiwdx8c0b45mwpcldywx2lwxi2j"))
       (modules '((guix build utils)))
       (snippet #~(for-each
                   delete-file-recursively
                   '("CSharp" "DLL" "Delphi")))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DUSE_EXTERNAL_GTEST=ON"
              "-DCLIPPER2_EXAMPLES=OFF")
      #:phases #~(modify-phases %standard-phases
                   (add-after 'unpack 'chdir
                     (lambda _
                       (chdir "CPP"))))))
    (native-inputs (list googletest))
    (home-page "https://github.com/AngusJohnson/Clipper2")
    (description
     (string-append (package-description clipper) "\
Note: This package is a major update of the original clipper library."))))

(define-public pcg-cpp
  (let ((commit "428802d1a5634f96bcd0705fab379ff0113bcf13")
        (revision "3"))
    (package
      (name "pcg-cpp")
      (version (git-version "0.98.1" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/imneme/pcg-cpp")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0w4xb52b6glldkz1wnjc4r4m750m59yxp8jky71j3l4pvfbbj2m5"))))
      (build-system gnu-build-system)
      (arguments
       `(#:test-target "test"
         #:phases
          (modify-phases %standard-phases
            (delete 'configure))
         #:make-flags (list (string-append "PREFIX=" (assoc-ref %outputs "out")))))
      (synopsis "C++11 header only library for random number generation")
      (description "The Permuted Congruential Generator (PCG) extends the
Linear Congruential Generator (LCG) with a permutation function to increase
output randomness while retaining speed, simplicity, and conciseness.")
      (home-page "https://www.pcg-random.org")
      (license (list license:expat license:asl2.0))))) ; dual licensed

(define-public libconfini
  (package
    (name "libconfini")
    (version "1.16.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/madmurphy/libconfini")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "002lmf1b2phmc6s348k00yx5shrcc7psn3pgqvraxvr6n8g747jx"))))
    (build-system gnu-build-system)
    (arguments
     `(#:configure-flags
       (list "--disable-static")
       #:phases
       (modify-phases %standard-phases
         (replace 'bootstrap
           (lambda _ (invoke "sh" "bootstrap" "--noconfigure"))))))
    (native-inputs
     (list autoconf automake libtool))
    (home-page "https://madmurphy.github.io/libconfini/html/index.html")
    (synopsis "INI file parser")
    (description "@code{libconfini} is an INI file parser library written in
C.  It focuses on standardization and parsing exactness and is at ease with
almost every type of file containing key/value pairs.")
    (license license:gpl3+)))

(define-public libcppgenerate
  ;; dbus-cxx requires an unreleased fix.
  (let ((commit "930c5503f76c877b72b9ff8546353d6f422bd010")
        (revision "0"))
    (package
      (name "libcppgenerate")
      (version (git-version "0.2" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/rm5248/libcppgenerate")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0csdg9b406i85aqgivjmvqjdnqbyiyjh3s0xsfsxppv7wlh7j85r"))))
      (build-system cmake-build-system)
      (arguments (list #:configure-flags #~'("-DENABLE_TESTS=ON")))
      (home-page "https://github.com/rm5248/libcppgenerate")
      (synopsis "C++ code generator library for C++")
      (description "@code{libcppgenerate} is a library for generating C++ code
from C++.")
      (license license:asl2.0))))

(define-public libcutl
  (package
    (name "libcutl")
    (version "1.10.0")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://www.codesynthesis.com/download/libcutl/"
                    (version-major+minor version)
                    "/libcutl-" version ".tar.bz2"))
              (sha256
               (base32
                "070j2x02m4gm1fn7gnymrkbdxflgzxwl7m96aryv8wp3f3366l8j"))
              (modules '((guix build utils)))
              (snippet
               '(begin
                  ;; Remove bundled sources.
                  (with-directory-excursion "cutl/details"
                    (for-each delete-file-recursively
                              ;; FIXME: Boost_RegEx isn't being detected.
                              (list
                               ;;"boost"
                               "expat")))))))
    (build-system gnu-build-system)
    (arguments
     `(#:configure-flags (list "--disable-static"
                               ;;"--with-external-boost"
                               "--with-external-expat")
       #:make-flags (list "CXXFLAGS=-std=c++11 -O2 -g")))
    (inputs
     (list ;;("boost ,boost)
           expat))
    (home-page "https://www.codesynthesis.com/projects/libcutl/")
    (synopsis "C++ utility library with generic and independent components")
    (description "libcutl is a C++ utility library.  It contains a collection
of generic and independent components such as meta-programming tests, smart
pointers, containers, compiler building blocks, etc.")
    (license (list license:expat        ;everything except...
                   license:boost1.0)))) ;...the files under cutl/details/boost

(define-public libxsd-frontend
  (package
    (name "libxsd-frontend")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.codesynthesis.com/download/"
                           "libxsd-frontend/" (version-major+minor version)
                           "/libxsd-frontend-" version ".tar.bz2"))
       (sha256
        (base32 "1nmzchsvwvn66jpmcx18anzyl1a3l309x1ld4zllrg37ijc31fim"))))
    (build-system gnu-build-system)
    (arguments
     `(#:test-target "test"
       #:imported-modules ((guix build copy-build-system)
                           ,@%default-gnu-imported-modules)
       #:modules (((guix build copy-build-system) #:prefix copy:)
                  (guix build gnu-build-system)
                  (guix build utils))
       #:make-flags (list (string-append "--include-dir="
                                         (assoc-ref %build-inputs "build")
                                         "/include/")
                          "cxx_options=-std=c++11 -O2 -g")
       #:phases
       (modify-phases %standard-phases
         (delete 'configure)
         (replace 'install
           (lambda args
             (apply (assoc-ref copy:%standard-phases 'install)
                    #:install-plan
                    '(("xsd-frontend" "include/xsd-frontend"
                       #:include-regexp ("\\.?xx$"))
                      ("xsd-frontend" "lib"
                       #:include-regexp ("\\.so$")))
                    args))))))
    (native-inputs
     (list build))
    (inputs
     (list libcutl xerces-c))
    (synopsis "XSD Front-end")
    (description "@code{libxsd-frontend} is a compiler frontend for the W3C
XML Schema definition language.  It includes a parser, semantic graph types
and a traversal mechanism.")
    (home-page "https://www.codesynthesis.com/projects/libxsd-frontend/")
    (license license:gpl2+)))

(define-public cli
  (package
    (name "cli")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.codesynthesis.com/download/"
                           "cli/" (version-major+minor version)
                           "/cli-" version ".tar.bz2"))
       (sha256
        (base32 "0bg0nsai2q4h3mldpnj0jz4iy4svs0bcfvmq0v0c9cdyknny606g"))))
    (build-system gnu-build-system)
    (arguments
     `(#:test-target "test"
       #:make-flags (list (string-append "--include-dir="
                                         (assoc-ref %build-inputs "build")
                                         "/include")
                          (string-append "install_prefix="
                                         (assoc-ref %outputs "out"))
                          "cxx_options=-std=c++11 -O2 -g")
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'patch
           (lambda _
             (substitute* (find-files "." "\\.make$")
               (("build-0\\.3")
                (string-append (assoc-ref %build-inputs "build")
                               "/include/build-0.3")))
             ;; Add the namespace prefix, to avoid errors such as "error:
             ;; ‘iterate_and_dispatch’ was not declared in this scope".
             (substitute* (find-files "." "\\.?xx$")
               (("add \\(typeid \\(type\\), \\*this\\);" all)
                (string-append "traverser_map<B>::" all))
               (("iterate_and_dispatch \\(s\\.names_begin.*;" all)
                (string-append "edge_dispatcher::" all)))))
         (delete 'configure))))
    (native-inputs
     (list build))
    (inputs
     (list libcutl))
    (synopsis "C++ Command Line Interface (CLI) definition language")
    (description "@code{cli} is a domain-specific language (DSL) for defining
command line interfaces of C++ programs.  It allows you to describe the
options that your program supports, their types, default values, and
documentation.")
    (home-page "https://codesynthesis.com/projects/cli/")
    (properties `((lint-hidden-cpe-vendors . ("github" "snyk"))))
    (license license:expat)))

(define-public xsd
  (package
    (name "xsd")
    (version "4.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.codesynthesis.com/download/"
                           "xsd/" (version-major+minor version)
                           "/xsd-" version ".tar.bz2"))
       (sha256
        (base32 "1hi9ppxd34np8ydv1h0vgc2qpdmgcd1cdzgk30aidv670xjg91fx"))))
    (build-system gnu-build-system)
    (outputs '("out" "doc"))            ;3.8 MiB of doc and examples
    (arguments
     `(#:test-target "test"
       #:make-flags (list (string-append "--include-dir="
                                         (assoc-ref %build-inputs "build")
                                         "/include/")
                          (string-append "install_prefix="
                                         (assoc-ref %outputs "out"))
                          "cxx_options=-std=c++11 -O2 -g")
       #:phases (modify-phases %standard-phases
                  (add-after 'install 'move-doc
                    (lambda* (#:key outputs #:allow-other-keys)
                      (let ((out (assoc-ref outputs "out"))
                            (doc (assoc-ref outputs "doc")))
                        (mkdir-p (string-append doc "/share/doc"))
                        (rename-file (string-append out "/share/doc/xsd")
                                     (string-append doc "/share/doc/xsd-"
                                                    ,version)))))
                  (delete 'configure))))
    (native-inputs
     (list build cli))
    (inputs
     (list libcutl libnsl libxsd-frontend))
    (propagated-inputs
     ;; The code XSD generates requires the following library at run time;
     ;; propagate it for convenience.
     (list xerces-c))
    (synopsis "XML Data Binding for C++")
    (description "CodeSynthesis XSD (also known as libxsd or xsdcxx) is an XML
Schema to C++ data binding compiler.  Provided with an XML instance
specification (XML Schema), it generates C++ classes that represent the given
vocabulary as well as XML parsing and serialization code.  The data stored in
XML can then be accessed using types and functions that semantically
correspond to an application domain rather than dealing with the intricacies
of reading and writing XML.")
    (home-page "https://codesynthesis.com/projects/xsd/")
    ;; Exceptions are made to allow using the generated source files as well
    ;; as the libxsd library in free software projects whose license is
    ;; incompatible with the GPL v2.  Refer to the file named FLOSSE for the
    ;; details.
    (license license:gpl2+)))

(define-public jsonnet
  (package
    (name "jsonnet")
    (version "0.17.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/jsonnet")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ddz14699v5lqx3dh0mb7hfffr6fk5zhmzn3z8yxkqqvriqnciim"))
       (modules '((guix build utils)))
       (patches (search-patches "jsonnet-include-cstdint-for-gcc-13-builds.patch"))
       (snippet
        #~(begin
            (rename-file "third_party/md5" ".md5")
            (delete-file-recursively "third_party")
            (delete-file-recursively "doc/third_party")
            (substitute* '("core/vm.cpp")
              (("#include \"json.hpp\"") "#include <nlohmann/json.hpp>"))
            (mkdir "third_party")
            (rename-file ".md5" "third_party/md5")))))
    (build-system cmake-build-system)
    (arguments
     `(#:configure-flags '("-DUSE_SYSTEM_GTEST=ON" "-DUSE_SYSTEM_JSON=ON"
                           "-DBUILD_STATIC_LIBS=OFF")))
    (native-inputs
     (list googletest pkg-config))
    (inputs
     (list nlohmann-json))
    (home-page "https://jsonnet.org/")
    (synopsis "Data templating language")
    (description "Jsonnet is a templating language extending JSON
syntax with variables, conditions, functions and more.")
    (license license:asl2.0)))

(define-public python-jsonnet
  (package
    (inherit jsonnet)
    (name "python-jsonnet")
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags #~(list "--ignore=case_studies/")))
    (native-inputs (modify-inputs native-inputs
                     (append python-pyyaml python-pytest python-setuptools)))
    (synopsis "Python bindings for Jsonnet, the data templating language")
    (description "This package provides a Python library named @code{_jsonnet}
which can evaluate Jsonnet files and expressions.")))

(define-public signals
  ;; No tags.
  (let ((commit "17881fb92ec314bb43549cc2cc8acfac24916f91")
        (revision "0"))
    (package
      (name "signals")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/pbhogan/Signals")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "140f6mmrrsv7988asx4y2c9jy2qvxkdzik651jjld1pm9h9ldiqn"))))
      (build-system copy-build-system)
      (home-page "https://github.com/pbhogan/Signals")
      (synopsis "Lightweight signals and slots implementation")
      (description
       "Lightweight signals and slots implementation using fast delegates.")
      (license (list license:expat
                     ;; "Delegate.h" is under public domain.
                     license:public-domain)))))

(define-public simdjson
  (package
    (name "simdjson")
    (version "4.6.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/simdjson/simdjson")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0729mxnc2wjb94gr4znwlzfmgw5w2v9kd8glvn3vnjhkdnd87zry"))))
    (build-system cmake-build-system)
    (arguments
     '(#:tests? #f                      ; tests require downloading dependencies
       #:configure-flags
       '("-DBUILD_SHARED_LIBS=ON")))
    (synopsis "JSON parser for C++ using SIMD instructions")
    (description
     "The simdjson library uses commonly available SIMD instructions and
microparallel algorithms to implement a strict JSON parser with UTF-8
validation.")
    (home-page "https://github.com/simdjson/simdjson")
    (license license:asl2.0)))

(define-public simplelogger
  (package
    (name "simplelogger")
    (version "2.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/juzzlin/SimpleLogger")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lw2lci1gwxi1v56zpr4b30lsgi0kw5njm8j3k4bvdciphs5wdd8"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'delete-static-archive
            (lambda _
              (delete-file
               (in-vicinity #$output "lib/libSimpleLogger_static.a")))))))
    (home-page "https://github.com/juzzlin/SimpleLogger")
    (synopsis "Simple logging library")
    (description "SimpleLogger is a thread-safe C++ logging library with
configurable log-levels and support for various timestamp formats.  It can
batch and cache log messages as well as collapse repeated messages.")
    (license license:expat)))

(define-public bloomberg-bde-tools
  (package
    (name "bloomberg-bde-tools")
    (version "4.27.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/bloomberg/bde-tools")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0zkf6vdvzp73h6bai6kmd062k0wyqwrrdv2z9m416kgxr6qickl2"))
              (patches
               (search-patches
                "bloomberg-bde-tools-fix-install-path.patch"))))
    (build-system copy-build-system)
    ;; Unable to be an inline dependency of bloomberg-bde due to patch.
    (properties '((hidden? . #t)))
    (synopsis "Tools for developing and building libraries modeled on BDE")
    (description
     "This package provides the cmake imports needed to build bloomberg-bde.")
    (home-page "https://github.com/bloomberg/bde-tools")
    (license license:asl2.0)))

(define-public bloomberg-bde
    (package
    (name "bloomberg-bde")
    (version "4.27.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/bloomberg/bde")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "17315r9j20pvv4ccnd59m85miq96hp07pysfr64glb7r4f4zjkfs"))
              ;;(modules '((guix build utils)))
              (snippet
               `(begin
                  ;; FIXME: Delete bundled software. The third-party packages
                  ;; may be patched or modified from upstream sources.
                  ;;(for-each delete-file-recursively
                  ;; (list "thirdparty"))
                  ))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; Set UFID to build shared libraries. Flag descriptions can be found at
      ;; https://bloomberg.github.io/bde-tools/bbs/reference/bbs_build_configuration.html#ufid
      #:configure-flags #~(list "-DUFID=opt_dbg_exc_mt_64_shr_cpp20")
      #:test-exclude (string-join (list "balcl_commandline.t"
                                        "balst_stacktraceprintutil.t"
                                        "bslalg_numericformatterutil.t"
                                        "bslh_hash.t"
                                        "bslstl_deque.0[1345].t"
                                        "bslstl_queue.t"
                                        "bslstl_stack.t"
                                        "bslstl_string_test.t")
                                  "|")
      #:modules '((guix build cmake-build-system)
                  ((guix build gnu-build-system) #:prefix gnu:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          ;; Explicitly build tests after the main build.
          (add-after 'build 'build-tests
            (lambda* (#:key make-flags #:allow-other-keys #:rest args)
              (apply (assoc-ref gnu:%standard-phases 'build)
                     (list #:make-flags (list "all.t"))))))))
    (native-inputs
     (list bloomberg-bde-tools pkg-config python))
    (synopsis "Foundational C++ libraries used at Bloomberg")
    (description
     "The BDE Development Environment libraries provide an enhanced
implementation of STL containers, vocabulary types for representing common
concepts (like dates and times), and building blocks for developing
multi-threaded applications and network applications.")
    (home-page "https://github.com/bloomberg/bde")
    ;; Out-of-memory on i686-linux, compile errors with non-x86.
    (supported-systems '("x86_64-linux"))
    (license license:asl2.0)))

(define-public gulrak-filesystem
  (package
    (name "gulrak-filesystem")
    (version "1.5.12")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/gulrak/filesystem")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1qg10akvhp801xirkj4mqcpvcxj90z81ygpyg752xv110zj4914g"))))
    (build-system cmake-build-system)
    (synopsis "Header only C++ std::filesystem compatible library")
    (description "This package provides a header-only single-file
std::filesystem compatible helper library, based on the C++17 and C++20 specs,
but implemented for C++11, C++14, C++17 or C++20.")
    (home-page "https://github.com/gulrak/filesystem")
    (license license:expat)))

(define-public bitsery
  (package
    (name "bitsery")
    (version "5.2.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/fraillt/bitsery")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0s628p6qayajan4v8arsmbvzsml8zhc56k01zhmnlakbl7v0vwip"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DBITSERY_BUILD_TESTS=ON"
                   "-DCMAKE_CXX_FLAGS=-Wno-error=maybe-uninitialized")))
    (native-inputs (list googletest))
    (synopsis "Header only C++ binary serialization library")
    (description "This package provides header only C++ binary serialization
library.  It is designed around the networking requirements for real-time data
delivery, especially for games.")
    (home-page "https://github.com/fraillt/bitsery")
    (license license:expat)))

(define-public function2
  (package
    (name "function2")
    (version "4.2.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Naios/function2")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0sn760zk79hfbf21v9qvf67mrrlnmw6a2rhrp5l440b6f4f3xbzr"))
              (modules '((guix build utils)))
              (snippet
               ;; Unbundle googletest.
               '(begin
                  (delete-file-recursively "test")
                  (substitute* "CMakeLists.txt"
                    (("add_subdirectory\\(test\\)") ""))))))
    (build-system cmake-build-system)
    ;; The test size_match_layout fails on i586/i686. For more info:
    ;; https://github.com/Naios/function2/issues/57
    (arguments
     (list #:tests? #f))
    (synopsis "Improved implementations of std::function")
    (description "This package provides the following implementations of
std::function:
@itemize
@item copyable @code{fu2::function}
@item move-only @code{fu2::unique_function} (capable of holding move only
 types)
@item non-owning @code{fu2::function_view} (capable of referencing callables in
 a non owning way)
@end itemize")
    (home-page "https://naios.github.io/function2/")
    (license license:boost1.0)))

(define-public cpp-mmaplib
  ;; No tags.
  (let ((commit "8cc85510a86294288115f0412d3e2862aa4e857c")
        (revision "0"))
    (package
      (name "cpp-mmaplib")
      (version (git-version "0.0.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url "https://github.com/yhirose/cpp-mmaplib")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0qh4j02kqijy57z1s6sw8v9fzbswqn0bzfsgcr2lsl84a29irpkx"))))
      (arguments
       (list
        #:phases #~(modify-phases %standard-phases
                     (replace 'install
                       (lambda _
                         (install-file "mmaplib.h"
                                       (string-append #$output
                                                      "/include/")))))))
      (build-system copy-build-system)
      (home-page "https://github.com/yhirose/cpp-mmaplib")
      (synopsis "Single file header-only memory mapped file library")
      (description "@code{cpp-mmaplib} is a single file C++11 header-only
memory mapped file library.")
      (license license:expat))))

(define-public cpp-mustache
  (package
    (name "cpp-mustache")
    (version "5.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/kainjow/Mustache")
                    (commit "4ed8c0b5a2a43d59394bd6900dc04e738dbf8c02")))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0qwrg35gby851viwd6dgrc346712701a0gll8a0m4xs8invxavrh"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list
              (string-append "-DCMAKE_CXX_FLAGS=-I"
                             #$(this-package-native-input "catch2")
                             "/include/catch2/"))
           #:phases
           #~(modify-phases %standard-phases
               (replace 'check
                 (lambda* (#:key tests? #:allow-other-keys)
                   (when tests?
                     (invoke "./tests/mustache-unit-tests"))))
               (replace 'install
                 (lambda* (#:key outputs #:allow-other-keys)
                   (install-file "../source/mustache.hpp"
                                 (string-append (assoc-ref outputs "out")
                                                "/include")))))))
    (native-inputs (list catch2-2))
    (home-page "https://github.com/kainjow/Mustache")
    (synopsis "Mustache text templates for modern C++")
    (description "@code{cpp-mustache} is a Mustache implementation for C++ 11
and above.  It is header only and has zero dependencies.  It provides a
templated string type for compatibility with any STL-like string (std::string,
std::wstring, etc).")
    (license license:boost1.0)))

(define fast-float-test-files
  (let ((name "fast-float-test-files")
        (version "1.0.0"))
   (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/fastfloat/supplemental_test_files")
          (commit version)))
    (file-name (git-file-name name version))
    (sha256
     (base32
      "0z0z7qy3pxv6bhg2apvs8gp3mnixbxk92a9f7vby01p26zq1lnwl")))))

(define-public fast-float
  (package
    (name "fast-float")
    (version "8.2.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/fastfloat/fast_float")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1l13nsl4sgq71m7aifrmmmfyl14vp48vqdh7pb50hxqq6f8bq2b5"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DFASTFLOAT_TEST=ON"
                                "-DSYSTEM_DOCTEST=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-cmake-tests
            (lambda* (#:key inputs native-inputs #:allow-other-keys)
              (substitute* "tests/CMakeLists.txt"
                (("FetchContent_MakeAvailable\\(supplemental_test_files.*")
                 (string-append
                  "set(supplemental_test_files_BINARY_DIR "
                  #$fast-float-test-files ")\n"))))))))
    (native-inputs (list doctest fast-float-test-files))
    (home-page "https://github.com/fastfloat/fast_float")
    (synopsis "Floating point number parser for C++")
    (description "@code{fast_float} is a header-only C++ library for parsing
floating point numbers from strings.  It implements the C++ from_chars
functions for the float and double types.")
    (license (list license:asl2.0 license:boost1.0 license:expat)))) ; triple licensed

(define-public pocketfft-cpp
  (let ((commit "daa8bb18327bc5c7d22c69428c25cf5dc64167d3")
        (revision "0"))
    (package
      (name "pocketfft-cpp")
      (version (git-version "0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/mreineck/pocketfft")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1dbkkqkmkxgmz1qjpsqzic5ig3qw1pqndbb3dvjc7xq5f2rdzyq1"))
                (patches (search-patches
                          "pocketfft-cpp-prefer-preprocessor-if.patch"))))
      (build-system copy-build-system)
      (arguments
       (list
        #:install-plan #~'(("pocketfft_hdronly.h" "include/"))))
      (home-page "https://github.com/mreineck/pocketfft")
      (synopsis "C++11 header-only Fast Fourier Transform library")
      (description "This package provides a single-header C++11 library for
computing Fast Fourier transformations.  It supports multidimensional arrays,
different floating point sizes and complex transformations.")
      (license license:bsd-3))))

(define-public ppqsort
  (package
    (name "ppqsort")
    (version "1.0.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/GabTux/PPQSort")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0h3py4g3d4vwk6k4w79nnq7cbhpr06hmazy90fyd0xq6cjkkw0qy"))))
    ;; The cmake files (standalone, tests) include a meddling cmake helper which
    ;; manages installing!  In addition, the cmake appears to be boilerplate,
    ;; adding source/*.cpp, compiling, etc.; mostly no-ops because this is
    ;; header only.
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan #~'(("./include" "/include"))))
    (home-page "https://gabtux.github.io/PPQSort/")
    (synopsis "Parallel quicksort library")
    (description "@acronym{PPQSort, Parallel Pattern Quicksort} is an
implementation of the parallel quicksort algorithm written only using C++20
features, without external libraries.  It focuses on ease-of-use, a
header-only implementation, and a user-friendly API.")
    (license license:expat)))

(define-public libbinio
  ;; The latest tagged version does not support CMake build.  This commit has
  ;; builds with CMake and has updated CMake version support.
  (let ((commit "e88dad086265e179ab6aef7f479e19f3917c7a98")
        (revision "0"))
    (package
      (name "libbinio")
      (version (git-version "1.5" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/adplug/libbinio")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0rb33jl6gpxb88zymzl996m43b7r6wyw4lq0ib3626kna3baqnha"))))
      (native-inputs
       (list autoconf automake libtool texinfo))
      (build-system cmake-build-system)
      (arguments
       (list #:tests? #f ;no tests
             #:configure-flags
             #~(list "-DBUILD_SHARED_LIBS=ON")))
      (home-page "http://adplug.github.io/libbinio/")
      (synopsis "Binary I/O stream class library")
      (description
       "This binary I/O stream class library presents a platform-independent
way to access binary data streams in C++.  The library is hardware independent
in the form that it transparently converts between the different forms of
machine-internal binary data representation.")
      (license license:lgpl2.1+))))

(define-public priocpp
  ;; Latest release is from 2022-08-14.
  (let ((commit "ea15402adcd0d9191dc29ca6f7e4dd0bff67b9b5")
        (revision "1"))
    (package
      (name "priocpp")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/Grumbel/priocpp")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0x4cgivaprj5c74yyyzny5dsg288w9y8sf21h79sl9r303ins867"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags
        #~(list "-DBUILD_TESTS=ON")))
      (inputs (list fmt-10 logmich))
      (native-inputs (list googletest pkg-config tinycmmc))
      ;; TODO: cmake-built dependents currently require propagation -- why?
      (propagated-inputs (list jsoncpp sexp-cpp))
      (home-page "https://github.com/Grumbel/priocpp")
      (synopsis "Property input/output for C++")
      (description
       "This package provides simple property input/output utilities for C++.")
      (license license:gpl3+))))

(define-public sajson
  (let ((commit "ec644013e34f9984a3cc9ba568cab97a391db9cd")
        (revision "0"))
    (package
      (name "sajson")
      (version (git-version "1.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/chadaustin/sajson")
                      (commit commit)))
                (file-name (git-file-name name version))
                (patches
                 (search-patches "sajson-build-with-gcc10.patch"))
                (sha256
                 (base32
                  "0fjag27w7gvkc5pdhq3ad7yc09rabpzahndw1sgsg04ipznidmmq"))
                (modules '((guix build utils)))
                (snippet '(delete-file-recursively "third-party"))))
      (build-system scons-build-system)
      (arguments
       (list
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'disable-other-builds
              (lambda _
                (substitute* "SConstruct"
                  (("for name, tools in builds:")
                   "for name, tools in [('opt', [gcc, opt])]:"))))
            (add-after 'unpack 'use-external-unittest-cpp
              (lambda _
                (substitute* "SConscript"
                  (("unittestpp_env\\.Library") "_dummy = ")
                  (("test_env = env.Clone\\(tools=\\[unittestpp, sajson\\]\\)")
                   (string-append
                    "test_env = env.Clone(tools=[sajson])\n"
                    "test_env.Append(CPPPATH='"
                    (search-input-directory %build-inputs "/include/UnitTest++")
                    "', LIBPATH='"
                    (string-append #$(this-package-native-input "unittest-cpp")
                                   "/lib")
                    "', LIBS=['UnitTest++'])")))))
            (add-after 'unpack 'fix-example
              (lambda _
                (substitute* "example/main.cpp"
                  (("fclose\\(file\\);")
                   "if (file != nullptr) {fclose(file); file = nullptr;}"))))
            (replace 'build
              (lambda* (#:key tests? #:allow-other-keys #:rest args)
                (when tests?
                  (apply (assoc-ref %standard-phases 'build)
                         args))))
            (replace 'check
              (lambda* (#:key tests? #:allow-other-keys)
                (when tests?
                  (invoke "build/opt/test")
                  (invoke "build/opt/test_unsorted"))))
            (replace 'install
              (lambda _
                (let ((out (string-append #$output "/include")))
                  (install-file "include/sajson.h" out)
                  (install-file "include/sajson_ostream.h" out)))))))
      (native-inputs (list unittest-cpp))
      (home-page "https://github.com/chadaustin/sajson")
      (synopsis "C++11 header-only, in-place JSON parser")
      (description "@code{sajson} is an in-place JSON parser with support for
parsing with only a single memory allocation.")
      (license license:expat))))

(define-public sajson-for-gemmi
  (package/inherit sajson
    (name "sajson-for-gemmi")
    (source (origin
              (inherit (package-source sajson))
              (patches (cons
                        (search-patch
                         "sajson-for-gemmi-numbers-as-strings.patch")
                        (origin-patches (package-source sajson))))))
    (arguments
     (substitute-keyword-arguments arguments
       ;; This is a modified version used in gemmi, in which numbers are kept
       ;; as strings. Building the tests fails with the modification.
       ((#:tests? _ #f) #f)))
    (properties '((hidden? . #t)))))

(define-public optional-lite
  (package
    (name "optional-lite")
    (version "3.5.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/martinmoene/optional-lite")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
                (base32
                 "0jpsm94kp1504yk9s2km86zv8xrszz30qanmhz2ljmvsdblz2l47"))))
    (build-system cmake-build-system)
    (home-page "https://github.com/martinmoene/optional-lite")
    (synopsis "Nullable object for C++98, C++11 and later")
    (description
     "Optional lite is a single-file header-only library to represent optional
(nullable) objects and pass them by value.  The library aims to provide a
C++17-like optional for use with C++98 and later.  If available,
@code{std::optional} is used.")
    (license license:boost1.0)))

(define-public optionparser
  (package
    (name "optionparser")
    (version "1.7")
    (source (origin
              (method url-fetch)
              (uri
               (string-append "mirror://sourceforge/optionparser/"
                              "optionparser-" version ".tar.gz"))
              (sha256
               (base32
                "04gfxrdzwacaynb8scsz6rr7nh64n6yk6w9dh2qdhrxw4caqr0dk"))))
    (outputs '("out" "doc"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-before 'build 'chdir
            (lambda _ (chdir "src")))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (begin
                  (invoke "./example_arg")
                  (invoke "./testparse")
                  (invoke "./testprintusage")
                  (invoke "./testodr")
                  (invoke "./example")))))
          (replace 'install
            (lambda _
              (install-file "optionparser.h"
                            (string-append #$output "/include"))))
          (add-after 'install 'install-doc
            (lambda _
              (copy-recursively
               "../html"
               (string-append #$output:doc "/share/doc/optionparser/html")))))))
    (native-inputs (list doxygen))
    (home-page "https://optionparser.sourceforge.net/")
    (synopsis "Header-only C++ library to parse command line options")
    (description "This package provides a header-only C++ library to parse
command line options.  It supports the short and long option formats of
getopt(), getopt_long() and getopt_long_only().")
    (license license:expat)))

(define-public safeint
  (package
    (name "safeint")
    (version "3.0.28")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dcleblanc/SafeInt")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bgqvyz5zp4mqzkm9545r3564n52bcdnq8bjn6azhxdsmap26g56"))
       (patches
        (search-patches "safeint-disable-tests.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'install
            (lambda _
              (let ((include-dir (string-append #$output "/include")))
                (with-directory-excursion "../source"
                  (install-file "SafeInt.hpp" include-dir)
                  (install-file "safe_math.h" include-dir)
                  (install-file "safe_math_impl.h" include-dir)))))
          (add-after 'install 'install-doc
            (lambda _
              (let ((doc-dir (string-append #$output "/share/doc/safeint")))
                (with-directory-excursion "../source"
                  (install-file "helpfile.md" doc-dir))))))))
    (home-page "https://github.com/dcleblanc/SafeInt")
    (synopsis "C and C++ library for managing integer overflows")
    (description
     "SafeInt is a class library for C++ that manages integer overflows.  It
also includes a C library that checks casting, multiplication, division,
addition and subtraction for all combinations of signed and unsigned 32-bit and
64-bit integers.")
    (license license:expat)))

(define-public wide-integer
  (let ((commit "22b8428746248e682d5276f8e8b7fb52af73ea47")
        (revision "1314"))              ; commit count
   (package
    (name "wide-integer")
    (version (git-version "0" revision commit))
    (source (origin
             (method git-fetch)
             (uri (git-reference
                   (url "https://github.com/ckormanyos/wide-integer")
                   (commit commit)))
             (file-name (git-file-name name version))
             (sha256
              (base32 "0bhjnbdcphv5kddddh8kpwjpjix23m12vmfsz0r6wjc5d27md33z"))
             (modules '((guix build utils)))
             (snippet #~(substitute* "CMakeLists.txt"
                          (("WideIntegerTargets") "wide-integer-targets")
                          (("WideIntegerConfig") "wide-integer-config")
                          (("WideInteger") "wide-integer")))))
    (build-system cmake-build-system)
    (native-inputs (list boost))
    (home-page "https://github.com/ckormanyos/wide-integer")
    (synopsis "C++ template for arbitrary-precision integers")
    (description "This package implements a generic template for extended
width signed and unsigned integral types.  Up to 63 limbs of any built-in
integer type are supported, and can be used to build powers of two like
int128_t, uint256_t, but also somewhat esoteric types such as int24_t,
uint80_t, or uint1536_t.  The provided types can be used in much the same
way as basic integer types.")
    (license license:boost1.0))))

(define-public swell
  (let ((commit "599228ffee6ad8d02122a171e0e79271b24abbd3")
        (revision "1"))
    (package
      (name "swell")
      (version (git-version "0" revision commit)) ;no tags
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/justinfrankel/WDL")
               (commit commit)))
         (file-name (git-file-name "wdl" version))
         (sha256
          (base32
           "0nfnapl520k9ls16km3yh0jrh4jvxg1x06gm4rq8zgcm02pxbbrd"))
         (modules '((guix build utils)))
         (snippet
          '(with-directory-excursion "WDL"
             ;; Delete 3rd party libraries and sample projects.
             (for-each delete-file-recursively
                       (list "cmath"
                             "giflib"
                             "jpeglib"
                             "libpng"
                             "zlib"))
             ;; Fix including headers from the system.
             (substitute* (find-files "." "\\.(h|cpp)")
               (("\\\".*giflib\\/gif_lib\\.h\\\"") "<gif_lib.h>")
               (("\\\".*jpeglib\\/jpeglib\\.h\\\"") "<jpeglib.h>")
               (("\\\".*jnetlib\\/asyncdns\\.h\\\"") "<jnetlib/asyncdns.h>")
               (("\\\".*jnetlib\\/connection\\.h\\\"")
                "<jnetlib/connection.h>")
               (("\\\".*jnetlib\\/httpget\\.h\\\"") "<jnetlib/httpget.h>")
               (("\\\".*jnetlib\\/jnetlib\\.h\\\"") "<jnetlib/jnetlib.h>")
               (("\\\".*jnetlib\\/netinc\\.h\\\"") "<jnetlib/netinc.h>")
               (("\\\".*libpng\\/png\\.h\\\"") "<png.h>")
               (("\\\"\\.\\.\\/plush2\\/plush\\.h\\\"") "<plush2/plush.h>")
               (("\\\".*zlib\\.h\\\"") "<zlib.h>"))
             ;; Fix building jnetlib.
             (substitute* "jnetlib/Makefile"
               ;; Link the missing library.
               (("-pthread") "-pthread -lstdc++")
               ;; Remove the unavailable object.
               ((" sercon\\.o") "")
               ;; Add webserver.
               (("util\\.o") "util.o webserver.o "))
             ;; Fix building eel2.
             (substitute* "eel2/Makefile"
               ;; Do not build swell objects.
               ((" \\$\\(SWELL_OBJS\\)") "")
               ;; Do not depend again on the dependencies of swell.
               (("(-lX11 -lXi|\\$\\(shell pkg-config.*\\))") "")
               ;; Link swell.
               (("-lGL") "-lGL -lSwell"))))))
      (build-system gnu-build-system)
      (arguments
       (list #:tests? #f ;test object does not exist
             #:test-target "test"
             #:make-flags #~'("SWELL_SUPPORT_GTK=1")
             #:phases
             #~(modify-phases %standard-phases
                 (delete 'configure) ;no configure script
                 (add-after 'unpack 'change-directory
                   (lambda _ (chdir "WDL/swell")))
                 ;; No install rule.
                 (replace 'install
                   (lambda _
                     (install-file "libSwell.so"
                                   (string-append #$output "/lib"))
                     (for-each
                      (lambda (file)
                        (when (not (string-contains file "/sample_project"))
                              (install-file file
                                            (string-append #$output
                                                           "/include/SWELL"))))
                      (find-files "." "\\.h$")))))))
      (native-inputs (list perl pkg-config))
      (inputs
       (list cairo
             fontconfig
             freetype
             gdk-pixbuf
             glib
             gtk+
             libxi
             libx11
             mesa
             zlib))
      (home-page "https://www.cockos.com/wdl/")
      (synopsis "Windows emulation layer")
      (description
       "SWELL is a Windows emulation Layer.  It provides a set of common APIs,
common controls and win32-style extensions.")
    (license license:zlib))))

(define-public swell-colortheme
  (package
    (inherit swell)
    (name "swell-colortheme")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:make-flags flags)
        #~(append #$flags '("libSwell.colortheme")))
       ((#:phases phases)
        #~(modify-phases #$phases
            (replace 'install
              (lambda _
                (install-file "libSwell.colortheme"
                                   (string-append #$output
                                                  "/share/SWELL"))))))))
    (native-inputs
     (list pkg-config
           gtk+)) ;only for compilation
    (inputs '())
    (synopsis "SWELL colortheme sample")
    (description
     "This package provides the default @code{libSwell.colortheme} file for
programs that use @code{swell}.")))

(define-public jnetlib
  (package
    (inherit swell)
    (name "jnetlib")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #t)
       ((#:phases phases)
        #~(modify-phases #$phases
               (replace 'change-directory
                 (lambda _ (chdir "WDL/jnetlib")))
               (replace 'install
                 (lambda _
                   (install-file "jnl.a" (string-append #$output "/lib"))
                   (for-each (lambda (file)
                               (install-file file (string-append #$output
                                                                 "/include"
                                                                 "/jnetlib")))
                             (find-files "." "\\.h"))))))))
    (native-inputs '())
    (inputs '())
    (synopsis "C++ asynchronous network abstraction layer")
    (description
     "JNetLib is a portable C++ asynchronous network abstraction layer.  It
features:
@itemize
@item TCP connections support,
@item listening sockets support,
@item asynchronous DNS support,
@item HTTP serving and getting support,
@item Completely asynchronous love for single threaded apps.
@end itemize")))

(define-public eel2
  (package
    (inherit swell)
    (name "eel2")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f) ;no tests
       ;; FIXME: Remove this flag when this issue will be fixed:
       ;; https://github.com/justinfrankel/WDL/issues/32.
       ((#:make-flags _ '()) #~'("NO_GFX=1"))
       ((#:phases phases)
        #~(modify-phases #$phases
            (replace 'change-directory
              (lambda _ (chdir "WDL/eel2")))
            (replace 'install
              (lambda _
                ;; Install executable files.
                (for-each (lambda (file)
                            (install-file file
                                          (string-append #$output "/bin")))
                          '("eel_pp" "loose_eel"))
                ;; Install headers.
                (for-each (lambda (file)
                            (install-file file
                                          (string-append #$output
                                                         "/include/EEL2")))
                            (find-files "." "\\.h$"))
                ;; Install scripts.
                (copy-recursively "scripts"
                                  (string-append #$output
                                                 "/share/EEL2/scripts"))))))))
    (native-inputs (list nasm))
    (inputs (list jnetlib))
    (home-page "https://www.cockos.com/EEL2/")
    (synopsis "Expression evaluation library")
    (description
     "EEL2 is an expression evaluation library and realtime compiler based on
@uref{http://1014.org/code/nullsoft/avs/, AVS's EEL}.")))

(define-public juce
  (package
    (name "juce")
    (version "8.0.12")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/juce-framework/JUCE")
                     (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0m4kbpwg2gblnilly0h2a3rr7f7lb13gsx4fvs2mnvyvy6jfbbls"))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f                  ;no test suite
           #:configure-flags #~(list "-DJUCE_TOOL_INSTALL_DIR=bin")
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'patch-paths
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute*
                       (find-files "." "juce_Fonts_linux.cpp$")
                     (("fonts\\.conf\" };")
                      (string-append
                       "fonts.conf\",\n\""
                       (search-input-file inputs "/etc/fonts/fonts.conf")
                       "\"\n};"))))))))
    (native-inputs
     (list alsa-lib
           curl
           jack-2
           ladspa
           libx11
           pkg-config
           webkitgtk-for-gtk3))
    (inputs (list fontconfig freetype libjpeg-turbo libpng))
    (home-page "https://juce.com")
    (synopsis "C++ application framework for audio plugins and plugin hosts")
    (description
     "JUCE is a C++ application framework for creating applications including
VST, VST3, AU, AUv3, AAX and LV2 audio plug-ins and plug-in hosts.")
    (license
     (list license:asl2.0  ;for Oboe and AudioUnitSDK
           license:bsd-3   ;for FLAC, Ogg Vorbis and OpenGL Extension Wrangler
           license:expat   ;for Mesa 3-D graphics and jucer icons
           license:gpl3    ;for JUCE and VST3 SDK
           license:ijg     ;for jpeglib
           license:isc     ;for LV2 SDK
           license:zlib)))) ;for pngLib, zlib and Box2D

(define-public ftxui
  (package
    (name "ftxui")
    (version "6.1.9")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/ArthurSonzogni/FTXUI")
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "1sbgp1b5v0z8dcfwmgincd759brc1bz64vifdfp4r1afp1672lm6"))
              (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (native-inputs (list googletest benchmark))
    (arguments
     (list #:configure-flags
           #~(list (string-append "-DFTXUI_BUILD_TESTS:BOOL="
                                  #$(if (%current-target-system)
                                        "OFF"
                                        "ON"))
                   "-DFTXUI_BUILD_TESTS_FUZZER:BOOL=OFF"
                   "-DBUILD_SHARED_LIBS=ON")))
    (home-page "https://github.com/ArthurSonzogni/FTXUI")
    (synopsis "C++ Functional Terminal User Interface")
    (description
     "Functional Terminal (X) User interface (FTXUI) is a simple C++ library for
terminal based user interfaces.

Main features:
@itemize
@item Functional style.
@item Keyboard & mouse navigation.
@item Support for UTF8 and fullwidth chars.
@item Support for animations.
@item Support for drawing.
@item No dependencies.
@end itemize")
    (license license:expat)))

(define-public mapbox-variant
  (package
    (name "mapbox-variant")
    (version "1.2.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/mapbox/variant")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32 "03cmxm34ralh8y07bs80gz3v4pql51206dn5h7lcnm7vishkk241"))
              (modules '((guix build utils)))
              (snippet #~(begin
                           (delete-file "test/include/catch.hpp")
                           (substitute* (find-files "test" "\\.[ch]pp")
                             (("\"catch.hpp\"") "<catch/catch.hpp>"))))))
    (build-system gnu-build-system)
    (arguments
     (list #:test-target "test"
           #:phases
           #~(modify-phases %standard-phases
               (delete 'bootstrap)
               (delete 'configure)
               (delete 'build)
               (replace 'install
                 (lambda* (#:key outputs #:allow-other-keys)
                   (copy-recursively "include"
                                     (string-append (assoc-ref outputs "out")
                                                    "/include")))))))
    (native-inputs (list catch2-1))
    (home-page "https://github.com/mapbox/variant")
    (synopsis "Implementation of std::variant for C++11/14")
    (description "This package provides a header-only implementation of
std::variant (formerly boost::variant) for C++11/14.")
    (license license:bsd-3)))

(define-public mpark-variant
  (package
    (name "mpark-variant")
    (version "1.4.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/mpark/variant")
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "0gz8d5qprlfqb42cfyyc4nbwhgarhw027a9nr52h3gbdn560j0j4"))
              (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags #~(list "-DMPARK_VARIANT_INCLUDE_TESTS=mpark")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'find-googletest
            (lambda _
              (substitute* "test/CMakeLists.txt"
                (("add_subdirectory.*3rdparty/googletest.*\n")
                 "find_package(GTest REQUIRED)\n")
                ((".*3rdparty/googletest.*\n") "")
                ((".*config_compiler_and_linker.*\n") "")
                (("gtest_main") "gtest gtest_main")))))))
    (native-inputs (list googletest))
    (home-page "https://github.com/mpark/variant")
    (synopsis "Implementation of std::variant for C++11/14/17")
    (description
     "MPark.Variant provides the C++17 std::variant for C++11/14/17.  It is
based on the implementation of std::variant in libc++.")
    (license license:boost1.0)))

(define-public nativefiledialog-extended
  (package
    (name "nativefiledialog-extended")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/btzy/nativefiledialog-extended")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k4dm45l4mdg7lnywpz5wm6yxll9a9533b1ygx9nv8qcwsqw6ias"))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; Builds a folder of test binaries, not an automated test suite.
      ;; Pass "-DNFD_BUILD_TESTS=ON" or enable sdl tests.
      #:tests? #f
      #:configure-flags #~'("-DBUILD_SHARED_LIBS=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'find-unbundled-wayland-protocols
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "src/CMakeLists.txt"
                (("\\$\\{CMAKE_CURRENT_SOURCE_DIR\\}/.*/wayland-protocols")
                 (search-input-directory
                  inputs "share/wayland-protocols"))))))))
    (native-inputs (list pkg-config wayland-protocols))
    (inputs (list gtk+))
    (home-page "https://github.com/btzy/nativefiledialog-extended")
    (synopsis "Native file dialog library with C and C++ bindings")
    (description
     "This package provides a library that portably invokes native file open,
folder select and file save dialogs.  It allows the specification of a default
file name and location, as well as filters with friendly names (such as
\"source files\" or \"image files\") where supported.")
    (license license:zlib)))

(define-public sexp-cpp
  ;; XXX: Does not release anymore.
  (let ((commit "4d8096c223d2f469ca6e407e793d20980f6aba76")
        (revision "0"))
    (package
      (name "sexp-cpp")
      (version (git-version "0.1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/lispparser/sexp-cpp")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1c79mp0d0b52k7bk0xlh9xmczd60v3f5jv5b240mm8r9z7gyk1vz"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags
        #~(list "-DBUILD_TESTS=ON")))
      (native-inputs (list googletest tinycmmc))
      (home-page "https://github.com/lispparser/sexp-cpp")
      (synopsis "S-Expression parser for C++")
      (description
       "This package provides a simple S-Expression parser for C++.")
      (license license:gpl3+))))

(define-public sfl-library
  (package
    (name "sfl-library")
    (version "2.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/slavenf/sfl-library")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ngy86b9y1b8a4j37c14m1jrg0q5b12jj8b0gdnpl5sjb1r2fljk"))))
    (build-system cmake-build-system)
    (arguments (list #:tests? #f))              ;no tests
    (home-page "https://github.com/slavenf/sfl-library")
    (synopsis "Header-only C++11/20 container library")
    (description "sfl-library provides many STL-like (Standard Template Library)
containers including vectors, associative containers, and unordered containers
based on hash tables.  These containers are designed for C++11 and C++20
constant expression usage.")
    (license license:zlib)))

(define-public stduuid
  (package
    (name "stduuid")
    (version "1.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mariusbancila/stduuid")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1y7jgf45dydq0jlac5clnanwcc22la4y8c83d5i0rp87x2zll6ij"))))
    (build-system cmake-build-system)
    (home-page "https://github.com/mariusbancila/stduuid")
    (synopsis
     "C++17 implementation of @acronym{UUID, universally unique identifiers}")
    (description "This library is a C++17 cross-platform, single-header
implementation of UUID, a 128-bit number used to uniquely identify information
in computer systems, such as database table keys, COM interfaces, classes and
type libraries, and many others.")
    (license license:expat)))

(define-public string-view-lite
  (package
    (name "string-view-lite")
    (version "1.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/martinmoene/string-view-lite")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mfp3lmqx7ac0545akxd2v05rrapa3byz8q4gb9rqy94pcqbfyc5"))))
    (build-system cmake-build-system)
    (home-page "https://github.com/martinmoene/string-view-lite")
    (synopsis "C++17 string-view for older C++")
    (description "This package provides a compatibility header-only library
for C++17 string-view.")
    (license license:boost1.0)))

(define-public strutcpp
  ;; XXX: No releases.
  (let ((commit "108ac9bb4993d661187ac7add0863abc7ff2531f")
        (revision "0"))
    (package
      (name "strutcpp")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/Grumbel/strutcpp")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0m344qq3d57balzvc26fjx985nj2xwnfb1a7prkv3njj5lfcf127"))
         (patches (search-patches "strutcpp-fix-includes.patch"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags
        #~(list "-DBUILD_TESTS=ON")))
      (native-inputs (list googletest tinycmmc))
      (home-page "https://github.com/Grumbel/strutcpp")
      (synopsis "Collection of string utilities for C++")
      (description "This package provides simple string utilities for C++.")
      (license license:gpl3+))))

(define-public tfel
  (package
    (name "tfel")
    (version "4.2.2") ;Keep in sync with compatible version of mgis
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/thelfer/tfel")
             (commit (string-append "TFEL-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14br7n76qfh651hvmn1i0ma5lr5ayhvj4ay2182isx26m1j15cfz"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-Denable-portable-build=ON")
      #:phases
      #~(modify-phases %standard-phases
          ;; Test targets are not build by default. By building these
          ;; additional targets the majority of tests (over 6000) can
          ;; be run.
          (add-after 'build 'build-test-targets
            (lambda* (#:key tests? parallel-build? #:allow-other-keys)
              (if tests?
                  (invoke "make"
                          "MFrontGenericBehaviours"
                          "MFrontGenericBehaviours2"
                          "MFrontGenericBehaviours3"
                          "-j"
                          (if parallel-build?
                              (number->string (parallel-job-count)) "1"))
                  (format #t "test suite not run~%"))))
          (replace 'check
            (lambda* (#:key tests? parallel-tests? #:allow-other-keys)
              (if tests?
                  (invoke "ctest"
                          "-R"
                          "generic"
                          "-E"
                          "brick"
                          "-j"
                          (if parallel-tests?
                              (number->string (parallel-job-count)) "1"))
                  (format #t "test suite not run~%")))))))
    (home-page "https://thelfer.github.io/tfel/web/index.html")
    (synopsis "TFEL library and MFront code generator")
    (description
     "MFront is a code generator which translates a set of closely
related domain specific languages into plain C++ on top of the TFEL library.")
    ;; TFEL/MFront is released under either the GNU GPL licence with linking
    ;; exception or the CECILL-A licence:
    (license (list license:gpl3+ license:cecill))))

(define-public mgis
  (package
    (name "mgis")
    (version "2.2") ;Keep in sync with compatible version of tfel
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/thelfer/MFrontGenericInterfaceSupport")
             (commit (string-append "MFrontGenericInterfaceSupport-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00ij7gaqrzakvc3n6irq5z5b5nd08kik5i87prvnp9604ssa6h8k"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-Denable-doxygen-doc=OFF" "-Denable-portable-build=ON")
      #:phases
      #~(modify-phases %standard-phases
          ;; Test targets are not build by default. By building these
          ;; additional targets some tests can be run.
          (add-after 'build 'build-test-targets
            (lambda* (#:key tests? parallel-build? #:allow-other-keys)
              (if tests?
                  (invoke "make"
                          "BehaviourTest"
                          "MFrontGenericBehaviourInterfaceTest"
                          "MFrontGenericBehaviourInterfaceTest2"
                          "MFrontGenericBehaviourInterfaceTest3"
                          "-j"
                          (if parallel-build?
                              (number->string (parallel-job-count)) "1"))
                  (format #t "test suite not run~%"))))
          (replace 'check
            (lambda* (#:key tests? parallel-tests? #:allow-other-keys)
              (if tests?
                  (invoke "ctest" "-R" "MFrontGenericBehaviourInterfaceTest"
                          "-j"
                          (if parallel-tests?
                              (number->string (parallel-job-count)) "1"))
                  (format #t "test suite not run~%")))))))
    (inputs (list tfel))
    (home-page "https://thelfer.github.io/mgis/web/index.html")
    (synopsis
     "MFrontGenericInterfaceSupport provides tools to handle MFront behaviours")
    (description
     "Those tools are meant to be used by solver developers to e.g. load
MFront behaviours from external shared libraries and retrieve all relevant
meta data function.")
    ;; MFrontGenericInterfaceSupport is released under either the GNU LGPL license
    ;; or the CECILL-C license:
    (license (list license:lgpl3 license:cecill-c))))

(define-public tcbrindle-span
  (let ((commit "836dc6a0efd9849cb194e88e4aa2387436bb079b")
        (revision "0"))
    (package
      (name "tcbrindle-span")
      (version (git-version "0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/tcbrindle/span")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1v3x1mj4if8jrr7cmrcbhv8n8ygla0liqb0dic6g6ji7px2pr6jf"))
         (patches (search-patches "tcbrindle-span-include-exception.patch"))
         (modules '((guix build utils)))
         ;; Unbundle catch.
         (snippet
          '(with-directory-excursion "test"
             (delete-file "catch.hpp")
             (substitute* (find-files "." "\\.cpp$")
               (("\"catch\\.hpp\"") "<catch.hpp>"))))))
      (build-system cmake-build-system)
      (inputs (list catch-framework))   ;in inputs for cross-compilation
      (arguments
       (list
        #:phases
        #~(modify-phases %standard-phases
            (replace 'install
              (lambda _
                (mkdir-p (string-append #$output))
                (copy-recursively "../source/include"
                                  (string-append #$output "/include")))))))
      (home-page "https://github.com/tcbrindle/span")
      (synopsis "Implementation of C++20's @code{std::span} for older compilers")
      (description
       "This package provides a single-header implementation of C++20's
@code{std::span}, conforming to the C++20 committee draft.  It is compatible
with C++11, but will use newer language features if they are available.")
    (license license:boost1.0))))

;; XXX: Deprecated since 2026-08-31.
(define-deprecated-package span
  tcbrindle-span)

(define-public tsl-hopscotch-map
  (package
    (name "tsl-hopscotch-map")
    (version "2.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Tessil/hopscotch-map")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "012pw37w000pdxdvps0wsqrw6597cm6i6kr5rpl303qmiwqicb2p"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-cmake-test
            (lambda _
              (let ((file (open-file "CMakeLists.txt" "a")))
                (display "\nenable_testing()\nadd_subdirectory(tests)" file)
                (close-port file))
              (substitute* "tests/CMakeLists.txt"
                (("set\\(Boost_USE_STATIC_LIBS.*") "")
                (("add_subdirectory\\(\\.\\..*")
                 "add_test(tsl_hopscotch_map_tests tsl_hopscotch_map_tests)\n")))))))
    (native-inputs (list boost))
    (home-page "https://github.com/Tessil/hopscotch-map")
    (synopsis "Hash maps and hash sets using hopscotch hashing")
    (description "This package provides a C++ implementation of several hash
map and a hash set variants using open addressing and hopscotch hashing to
resolve collisions.  It is intended to be fast and provides additional
features, such as heterogeneous lookups and different growth policies.")
    (license license:expat)))

(define-public tsl-sparse-map
  (package
    (name "tsl-sparse-map")
    (version "0.6.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Tessil/sparse-map")
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "0rb7w0hzsj4qbm0dff1niaf75aag9lj0xqhgb3vg5h9hfic62ic2"))
              (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-cmake-test
            (lambda _
              (let ((file (open-file "CMakeLists.txt" "a")))
                (display "\nenable_testing()\nadd_subdirectory(tests)" file)
                (close-port file))
              (substitute* "tests/CMakeLists.txt"
                (("set\\(Boost_USE_STATIC_LIBS.*") "")
                (("add_subdirectory\\(\\.\\..*")
                 "add_test(tsl_sparse_map_tests tsl_sparse_map_tests)\n")))))))
    (native-inputs (list boost))
    (home-page "https://github.com/Tessil/sparse-map")
    (synopsis "Sparse hash map")
    (description "This package provides a C++ implementation of a hash map and
a hash set with open addressing and sparse quadratic probing.  It is intended
to be memory efficient and provides additional features, such as heterogeneous
lookups and different growth policies.")
    (license license:expat)))

(define-public tsl-ordered-map
  (package
    (name "tsl-ordered-map")
    (version "1.1.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/Tessil/ordered-map")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0bz5zgabalb7z0j9scng4zmi95hy7iasry5gz15x6y6dsdz0qf3j"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-cmake-test
            (lambda _
              (let ((file (open-file "CMakeLists.txt" "a")))
                (display "\nenable_testing()\nadd_subdirectory(tests)" file)
                (close-port file))
              (substitute* "tests/CMakeLists.txt"
                (("set\\(Boost_USE_STATIC_LIBS.*") "")
                (("add_subdirectory\\(\\.\\..*")
                 "add_test(tsl_ordered_map_tests tsl_ordered_map_tests)\n")))))))
    (native-inputs (list boost))
    (home-page "https://github.com/Tessil/ordered-map")
    (synopsis "Order-preserving hash map and hash set")
    (description "This package provides a C++ implementation of a hash map and
a hash set which preserve the order of insertion.  It is intended for
efficient ordered insertions and lookup, while sacrifing performance for
ordered erase operations.")
    (license license:expat)))

(define-public tinygettext
  ;; XXX: Does not release anymore.
  (let ((commit "ef4164639004d7de5bf8ab28ed0e85ea521b7c5e")
        (revision "0"))
    (package
      (name "tinygettext")
      (version (git-version "0.2.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/tinygettext/tinygettext")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0a8l92nba33f3j2hk6ckrn9javmy2xbnsfkks1z740y3bj4sxzw9"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags
        #~(list "-DBUILD_TESTS=ON")
        #:phases
        #~(modify-phases %standard-phases
            (replace 'check
              (lambda _
                (substitute* "../source/test/test.sh"
                  (("^\\.")
                   (getcwd)))
                (with-directory-excursion "../source/test"
                  (invoke "bash" "test.sh")))))))
      (native-inputs (list tinycmmc))
      (home-page "https://github.com/tinygettext/tinygettext")
      (synopsis "Simple gettext replacement")
      (description
       "This package provides a simple gettext replacement that works directly
on @code{.po} files and doesn't need @code{.mo} files pre-generated.")
      (license license:expat))))

(define-public tinygettext-with-sdl2
  (package/inherit tinygettext
    (arguments
     (substitute-keyword-arguments arguments
       ((#:configure-flags flags)
        #~(list "-DTINYGETTEXT_WITH_SDL=ON" "-DBUILD_TESTS=ON"))))
    (native-inputs (list pkg-config tinycmmc))
    (inputs (list sdl2))))

(define-public tl-optional
  (package
    (name "tl-optional")
    (version "1.1.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/TartanLlama/optional")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0qkjplmhilbi1iqxx3pz0grcx5355ymk6wwd4h4309mk156xgx2q"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-cmake-test
            (lambda _
              (substitute* "CMakeLists.txt"
                (("FetchContent_Declare.*") "")
                ((".*http.*catchorg/Catch2.*") "")
                (("FetchContent_MakeAvailable\\(Catch2\\)")
                 "find_package(Catch2 REQUIRED)")))))))
    (native-inputs (list catch2-2))
    (home-page "https://github.com/TartanLlama/optional")
    (synopsis "Implementation of std::optional with extensions for C++11/14/17")
    (description "@code{tl::optional} provides a single-header implementation of
the std::optional for C++11/14/17, with support for monadic operations added in
C++23.")
    (license license:cc0)))

(define-public type-safe
  (package
    (name "type-safe")
    (version "0.2.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/foonathan/type_safe")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qb4g9x22m8w9d7n9793cbig5a06wlhzqwlr276yxvz5yyzsxjfg"))
       (modules '((guix build utils)))
       ;; Remove bundled debug_assert.
       ;; Keep external/external.cmake because it enables
       ;; TYPE_SAFE_HAS_IMPORTED_TARGETS, required for installing the CMake
       ;; config files.
       (snippet #~(delete-file-recursively "external/debug_assert"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags
           #~(list "-DTYPE_SAFE_BUILD_TEST_EXAMPLE=ON"
                   "-DTYPE_SAFE_BUILD_DOC=OFF") ; needs standardese
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'fix-dependencies
                 (lambda _
                   (substitute*
                       (list "include/type_safe/detail/assert.hpp"
                             "include/type_safe/detail/force_inline.hpp")
                     (("#include <debug_assert.hpp>")
                      (string-append "#include <"
                                     #$(this-package-input "debug-assert")
                                     "/include/debug_assert.hpp>")))
                   (substitute* "test/CMakeLists.txt"
                     (("^if\\(NOT EXISTS .*/catch\\.hpp\\)") "if(FALSE)")
                     (("^(target_include_directories\\(type_safe_test) .*"
                       all prefix)
                      (string-append all prefix " PRIVATE \""
                                     #$(this-package-native-input "catch2")
                                     "/include/catch2\")\n")))))
               (add-after 'install 'fix-cmake-config
                 (lambda _
                   (substitute* (string-append
                                 #$output
                                 "/lib/cmake/type_safe/type_safe-config.cmake")
                     (("^(find_dependency\\(debug_assert)\\)" _ prefix)
                      (string-append prefix " PATHS \""
                                     #$(this-package-input "debug-assert")
                                     "/lib/cmake/debug_assert\")"))))))))
    (native-inputs (list catch2-2))
    (inputs (list debug-assert))
    (home-page "https://github.com/foonathan/type_safe")
    (synopsis "C++ abstractions for preventing bugs via the type system")
    (description "type_safe is a C++ header-only library which provides
abstractions for defining more appropriate types, thus allowing C++'s type
system to prevent more bugs.")
    (license license:expat)))

(define-public cpp-ada-url-parser
  (package
    (name "cpp-ada-url-parser")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ada-url/ada")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hlhga3dz4hdaj0n8jdz6cnw3skg9c4wm9ar9chfdnwf88nyiy2f"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "-DADA_TESTING="
                             #$(if (%current-target-system)
                                   "OFF"
                                   "ON"))
              "-DCPM_LOCAL_PACKAGES_ONLY=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-deps
            (lambda _
              (substitute* "CMakeLists.txt"
                (("cmake/CPM.cmake")
                 (string-append #$(this-package-native-input
                                   "cpm-cmake")
                                "/lib/cmake/CPM.cmake"))
                ;; We force CPM to find system packages rather than using git
                ;; to download them.
                (("Git_FOUND") "TRUE")
                (("(simdjson@)[0-9.]*" _ simdjson)
                 (string-append simdjson
                                #$(package-version (this-package-native-input
                                                    "simdjson")))))
              (substitute* "tools/cli/CMakeLists.txt"
                (("(VERSION\\s)[0-9.]*" _ a)
                 (string-append a
                                #$(package-version (this-package-native-input
                                                    "cxxopts")))))))
          (add-after 'patch-deps 'python-zipfile-disable-strict-timestamps
            (lambda _
              (substitute* "singleheader/amalgamate.py"
                (("zipfile.ZIP_DEFLATED")
                 "zipfile.ZIP_DEFLATED, strict_timestamps=False")))))))
    (native-inputs (list cpm-cmake
                         cxxopts
                         fmt
                         googletest
                         python
                         simdjson))
    (home-page "https://github.com/ada-url/ada")
    (synopsis "WHATWG-compliant URL parser")
    (description "Ada (not to be confused with the programming language) is a
fast and specification-compliant URL parser written in C++.  It conforms to
the @url{https://url.spec.whatwg.org/#url-parsing, WHATWG specification} and fully
supports the relevant @url{https://www.unicode.org/reports/tr46/#ToUnicode,
Unicode Technical Standard}.")
    (license license:gpl3+)))

(define-public tclap
  (package
    (name "tclap")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/DAarno/tclap")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0psfndg6nxgp9ps2dbisf1bhiqvfwb4zf9mhscmirc59vvv0q1gz"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases #~(modify-phases %standard-phases
                   (replace 'check
                     (lambda* (#:key tests? parallel-tests? #:allow-other-keys)
                       (if tests?
                           (invoke "ctest" "-j"
                                   (if parallel-tests?
                                       (number->string (parallel-job-count))
                                       "1"))
                           (format #t "test suite not run~%")))))))
    (native-inputs (list python))
    (home-page "https://sourceforge.net/p/tclap/discussion/")
    (synopsis "Templatized Command Line Argument Parser")
    (description
     "This is a simple C++ library that facilitates parsing command line
arguments in a type independent manner.")
    (license license:expat)))

(define-public aklomp-base64
  (package
    (name "aklomp-base64")
    (version "0.5.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/aklomp/base64.git")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0xc541vhq44d9i1vf5hyrznqd1kyad9qbvsghcfr17pk1xyqv1kl"))))
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #t
           #:phases
           #~(modify-phases %standard-phases
               (replace 'check
                 (lambda* (#:key tests? parallel-tests? #:allow-other-keys)
                   (if tests?
                       (invoke "ctest" "-VV" "--build-config" "Release" "--output-on-failure")
                       (format #t "test suite not run~%")))))

           #:configure-flags
           #~(append
              (list "-DBASE64_BUILD_TESTS=ON"
                    "-DCMAKE_BUILD_TYPE=Release")
              (let ((system #$(or (%current-target-system)
                                  (%current-system))))
                (cond
                 ;; ARM 64-bit (aarch64)
                 ((string-prefix? "aarch64-" system)
                  (list
                   "-DCMAKE_C_FLAGS=-march=armv8-a"
                   "-DNEON64_CFLAGS= "
                   "-DBASE64_WITH_NEON64=ON"
                   "-DBASE64_WITH_AVX2=OFF"
                   "-DBASE64_WITH_SSSE3=OFF"
                   "-DBASE64_WITH_SSE41=OFF"
                   "-DBASE64_WITH_SSE42=OFF"
                   "-DBASE64_WITH_AVX=OFF"
                   "-DBASE64_WITH_AVX512=OFF"))
                 ;; ARM 32-bit (armhf)
                 ((string-prefix? "armhf-" system)
                  (list
                   "-DCMAKE_C_FLAGS=-march=armv7 -mfpu=neon"
                   "-DNEON32_CFLAGS=-march=armv7 -mfpu=neon"
                   "-DBASE64_WITH_NEON32=ON"
                   "-DBASE64_WITH_AVX2=OFF"
                   "-DBASE64_WITH_SSSE3=OFF"
                   "-DBASE64_WITH_SSE41=OFF"
                   "-DBASE64_WITH_SSE42=OFF"
                   "-DBASE64_WITH_AVX=OFF"
                   "-DBASE64_WITH_AVX512=OFF"))
                 ;; x86_64 (with all extensions except AVX512).
                 ((string-prefix? "x86_64-" system)
                  (list
                   "-DAVX2_CFLAGS=-mavx2"
                   "-DSSSE3_CFLAGS=-mssse3"
                   "-DSSE41_CFLAGS=-msse4.1"
                   "-DSSE42_CFLAGS=-msse4.2"
                   "-DAVX_CFLAGS=-mavx"
                   "-DBASE64_WITH_AVX512=OFF"))
                 ;; i686 (32-bit x86, limited extensions)
                 ((string-prefix? "i686-" system)
                  (list
                   "-DSSE41_CFLAGS=-msse4.1"
                   "-DSSE42_CFLAGS=-msse4.2"
                   "-DBASE64_WITH_AVX=OFF"
                   "-DBASE64_WITH_AVX2=OFF"
                   "-DBASE64_WITH_AVX512=OFF"))
                 (else
                  (list
                   "-DBASE64_WITH_AVX2=OFF"
                   "-DBASE64_WITH_SSSE3=OFF"
                   "-DBASE64_WITH_SSE41=OFF"
                   "-DBASE64_WITH_SSE42=OFF"
                   "-DBASE64_WITH_AVX=OFF"
                   "-DBASE64_WITH_AVX512=OFF"
                   "-DBASE64_WITH_NEON32=OFF"
                   "-DBASE64_WITH_NEON64=OFF")))))))
    (synopsis "Fast base64 stream encoder/decoder")
    (description "This package provides a base64 stream encoder/decoder
written in C99.")
    (properties `((tunable? . #t)))
    (home-page "https://github.com/aklomp/base64")
    (license license:bsd-2)))

(define-public unordered-dense
  (package
    (name "unordered-dense")
    (version "4.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/martinus/unordered_dense")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02a86p2abrjkjw6kxd2gcxhknn50mcb1shrch8fhg72n534yblr5"))))
    ;; This library uses CMake as build system to distribute the package, but
    ;; uses Meson to build and launch tests. Hence, the phase 'check is replaced
    ;; to mimic what is defined for meson-build-system.
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (substitute* "../source/test/app/doctest.h"
                  (("#include <doctest\\.h>")
                   "#include <doctest/doctest.h>"))
                (setenv "FUZZ_CORPUS_BASE_DIR"
                        (string-append (getcwd) "/../source/data/fuzz/"))
                (invoke "meson" "setup" "../source/")
                (invoke "ninja" "--verbose" "-j"
                        (number->string (parallel-job-count)))
                (setenv "MESON_TESTTHREADS"
                        (number->string (parallel-job-count)))
                (invoke "meson" "test")))))))
    (native-inputs (list meson pkg-config))
    (inputs (list doctest fmt boost))
    (home-page "https://github.com/martinus/unordered_dense")
    (synopsis "C++17 fast and densely stored hashmap and hashset library")
    (description
     "A fast & densely stored hashmap and hashset based on robin-hood backward
shift deletion for C++17 and later.

The classes @code{ankerl::unordered_dense::map} and
@code{ankerl::unordered_dense::set} are (almost) drop-in replacements of
@code{std::unordered_map} and @code{std::unordered_set.} While they don't have
as strong iterator / reference stability guarantees, they are typically much
faster.  Additionally, there are @code{ankerl::unordered_dense::segmented_map}
and @code{ankerl::unordered_dense::segmented_set} with lower peak memory usage,
and stable references (iterators are NOT stable) on insert.")
    (license license:expat)))

(define-public zpp-serializer
  (package
    (name "zpp-serializer")
    (version "0.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/eyalz800/serializer")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0cmk3xx9885zgg3g96ka6cdaibi10fbpf1bi7q8lqsli6z07x4zj"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan #~'(("serializer.h" "include/zpp/"))))
    (home-page "https://github.com/eyalz800/serializer")
    (synopsis "Single header standard C++ serialization framework")
    (description "This package provides a single-header C++14 library for
saving and loading C++ objects using a binary format.")
    (license license:expat)))

(define-public libdivide
  (package
    (name "libdivide")
    (version "5.2.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/ridiculousfish/libdivide")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "18gpi9z9kimidkijpbrbf9vxg9s2md3nhyx9yh3n17cdj6aabgq2"))))
    (build-system cmake-build-system)
    (home-page "https://libdivide.com/")
    (synopsis "Header-only library for optimized integer division")
    (description "This package provides a header-only C and C++ library for
calculating integer division by using shift, add and multiply instructions.")
    ;; dual licensed
    (license (list license:zlib license:boost1.0))))

(define-public functionalplus
  (package
    (name "functionalplus")
    (version "0.2.27")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/Dobiasd/FunctionalPlus")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1my5npxj9fnm1lxpqnx5jpp7s278zjb9l06wdzjbg4f52z7rsm9f"))))
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              (chdir "test"))))))
    (build-system cmake-build-system)
    (native-inputs (list doctest-next))
    (home-page "https://github.com/Dobiasd/FunctionalPlus")
    (synopsis "Functional Programming Library for C++")
    (description "@code{FunctionalPlus} is a header-only library for
simplifying functional programming in C++.")
    (license license:boost1.0)))

(define-public yato
  (let ((commit "68ee8e6bf79bd4cd7cadd1579da6549e6d11f450")
        (revision "0"))
    (package
      (name "yato")
      (version (git-version "1.1" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                       (url "https://github.com/agruzdev/Yato")
                       (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "14rf4nizzk9mw8vv2g7jq5hk6vhmh68xg0n5qyl3fvkrnnwr57fy"))))
      (build-system cmake-build-system)
      (native-inputs (list googletest))
      (home-page "https://github.com/agruzdev/Yato")
      (synopsis "STL-styled and STL-compatible C++ utility library")
      (description "This package provides a collection of abstractions for C++
development, including containers, ranges, iterators, type traits and other
tools.")
      (license license:asl2.0))))
