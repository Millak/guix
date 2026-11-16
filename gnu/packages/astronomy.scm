;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2016 John Darrington <jmd@gnu.org>
;;; Copyright © 2018–2023 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2018-2023 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2019 by Amar Singh <nly@disroot.org>
;;; Copyright © 2020 R Veera Kumar <vkor@vkten.in>
;;; Copyright © 2020, 2021 Guillaume Le Vaillant <glv@posteo.net>
;;; Copyright © 2021-2026 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2021, 2022 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2021 Greg Hogan <code@greghogan.com>
;;; Copyright © 2021 Foo Chuan Wei <chuanwei.foo@hotmail.com>
;;; Copyright © 2023-2024 Iliya Tikhonenko <tikhonenko@mpe.mpg.de>
;;; Copyright © 2023 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2023, 2025 Simon Tournier <zimon.toutoune@gmail.com>
;;; Copyright © 2024-2025 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2024 Andy Tai <lichengtai@gmail.com>
;;; Copyright © 2024-2025 Artyom V. Poptsov <poptsov.artyom@gmail.com>
;;; Copyright © 2025 Vasilii Smirnov <vasilii.smirnov@mailbox.org>
;;; Copyright © 2025 Daniel Ziltener <dziltener@lyrion.ch>
;;; Copyright © 2025-2026 Hugo Buddelmeijer <hugo@buddelmeijer.nl>
;;; Copyright © 2025, 2026 Brendan Tildesley <mail@brendan.scot>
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

(define-module (gnu packages astronomy)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system ant)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system go)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system qt)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (gnu packages)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages c)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages fortran-xyz)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages geo)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages ghostscript)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages golang-maths)
  #:use-module (gnu packages golang-xyz)
  #:use-module (gnu packages gperf)
  #:use-module (gnu packages gps)
  #:use-module (gnu packages graph)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu packages jupyter)
  #:use-module (gnu packages libevent)
  #:use-module (gnu packages libusb)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages lua)
  #:use-module (gnu packages machine-learning)
  #:use-module (gnu packages markup)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages multiprecision)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages netpbm)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages onc-rpc)
  #:use-module (gnu packages parallel)
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages photo)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages plotutils)
  #:use-module (gnu packages popt)
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-graphics)
  #:use-module (gnu packages python-science)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages specifications)
  #:use-module (gnu packages sphinx)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages statistics)
  #:use-module (gnu packages swig)
  #:use-module (gnu packages textutils)
  #:use-module (gnu packages time)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages video)
  #:use-module (gnu packages vim)
  #:use-module (gnu packages web)
  #:use-module (gnu packages wxwidgets)
  #:use-module (gnu packages xiph)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (ice-9 match)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1))

(define-public alfa
  (package
    (name "alfa")
    (version "2.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/rwesson/ALFA")
                    (commit (string-append "v" version))))
              (sha256
               (base32
                "1wi7pjra49qyyz8qz2qcgjcjck16ld0zczavxqn2xksdx1p99ajs"))
              (file-name (git-file-name name version))))
    (build-system gnu-build-system)
    (arguments
     (list #:parallel-build? #f
           #:make-flags #~(list (string-append "PREFIX="
                                               #$output)
                                (string-append "VERSION="
                                               #$version))
           #:tests? (not (or (%current-target-system)
                             ;; The test suite consumes all disk space
                             (target-riscv64?)))
           #:test-target "fittest"
           #:phases #~(modify-phases %standard-phases
                        (delete 'configure)
                        (delete 'check)
                        (add-after 'install 'post-install-check
                          (assoc-ref %standard-phases 'check)))))
    (inputs (list cfitsio gfortran))
    (home-page "https://nebulousresearch.org/codes/alfa/")
    (synopsis "Automated line fitting algorithm")
    (description
     "This package provides @acronym{ALFA, Automatic line fitting algorithm},
which can identify and fit hundreds of lines in emission line spectra in just a
few seconds with following features:
@itemize

@item A population of synthetic spectra is generated using a reference line
catalogue.

@item The goodness of fit for each synthetic spectrum is calculated.  The best
sets of parameters are retained and the rest discarded.

@item A new population of synthetic spectra is obtained by averaging pairs of
the best performers.

@item A small fraction of the parameters of the lines in the new generation are
randomly altered.

@item The process repeats until a good fit is obtained.
@end itemize")
    (license license:gpl3)))

(define-public aocommon
  (let ((commit "5f3f28099f354cfd4d077ed461c365ba46eb9ffb")
        (revision "4"))
    (package
      (name "aocommon")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://gitlab.com/aroffringa/aocommon")
                (commit commit)))
         (sha256
          (base32 "0a5bmjpx6g0hpr9v9njsmlza0inckcmhfhnkk3lipg32rl6b5398"))
         (file-name (git-file-name name version))))
      (build-system copy-build-system)
      (arguments
       (list #:install-plan
             #~'(("include/aocommon" "include/aocommon")
                 ("CMake" "CMake"))))
      (home-page "https://gitlab.com/aroffringa/aocommon")
      (synopsis "Collection of functionality that is reused in astronomical applications")
      (description
       "This package provides source-only AOCommon collection of functionality that is
reused in several astronomical applications, such as @code{wsclean},
@code{aoflagger}, @code{DP3} and @code{everybeam}.")
      (license license:gpl3+))))

(define-public aoflagger
  (package
    (name "aoflagger")
    (version "3.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.com/aroffringa/aoflagger")
              (commit (string-append "v" version))))
       (sha256
        (base32 "08r36xjw6hf3zc7w6qyk8bm049bzyl264ah0g03shzsci91lp8q9"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; Tests require external files download from
      ;; https://www.astron.nl/citt/ci_data/aoflagger/
      #:tests? #f
      #:configure-flags
      #~(list (string-append "-DCASACORE_ROOT_DIR="
                             #$(this-package-input "casacore")))
      #:phases
      #~(modify-phases %standard-phases
          ;; aocommon and pybind11 are expected to be found as git submodules,
          ;; link them before build.
          (add-after 'unpack 'link-submodule-package
            (lambda _
              (rmdir "external/aocommon")
              (symlink #$(this-package-native-input "aocommon")
                       (string-append (getcwd) "/external/aocommon")))))))
    (native-inputs
     (list aocommon
           boost
           pkg-config
           python
           pybind11))
    (inputs
     (list casacore-for-aoflagger
           cfitsio
           fftw
           gsl
           gtkmm
           hdf5
           libpng
           libsigc++
           libxml2
           lua
           openblas
           zlib))
    (home-page "https://gitlab.com/aroffringa/aoflagger")
    (synopsis "Astronomical tool that can find and remove radio-frequency interference")
    (description
     "AOFlagger is a tool that can find and remove radio-frequency
interference (RFI) in radio astronomical observations.  It can make use of Lua
scripts to make flagging strategies flexible, and the tools are applicable to
a wide set of telescopes.")
    (license license:gpl3+)))

(define-public astroterm
  (package
    (name "astroterm")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/da-luce/astroterm")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p6rxv18gp989fmydbp75mrqxffjlqwp6xkdk18jj322hri0lidv"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'configure 'copy-bsc5
            (lambda _
              (let* ((ybsc-input #+(this-package-native-input "specification-ybsc"))
                     (ybsc-file (string-append ybsc-input "/share/ybsc5")))
                (copy-file ybsc-file "./data/ybsc5"))))
          (add-before 'configure 'fix-embed-sh-ref
            (lambda _
              (substitute* "meson.build"
                (("'../scripts/embed.sh'")
                 "meson.source_root() / 'scripts/embed.sh'")))))))
    (native-inputs
     (list pkg-config python-wrapper specification-ybsc xxd))
    (inputs
     (list ncurses argtable3))
    (home-page "https://github.com/da-luce/astroterm")
    (synopsis "Planetarium for your terminal")
    (description
     "@code{astroterm} is a terminal-based star map written in C.  It displays
the real-time positions of stars, planets, constellations, and more, all
within your terminal - no telescope required!")
    (license license:expat)))

(define-public calceph
  (package
    (name "calceph")
    (version  "5.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.obspm.fr/imcce_calceph/calceph")
             (commit (string-append name "_"
                                    (string-replace-substring version "." "_")))))
       (sha256
        (base32 "0xk1bnd08j7kvlsm7si4c8kj6vijhym3mrmkk2f70vrl7pwyx7ji"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (native-inputs
     (list gfortran))
    (home-page "https://www.imcce.fr/inpop/calceph")
    (synopsis "Astronomical library to access the binary planetary ephemeris files")
    (description
     "The CALCEPH Library is designed to access the binary planetary ephemeris files,
such INPOPxx and JPL DExxx ephemeris files, (called @code{original JPL binary} or
@code{INPOP 2.0 or 3.0 binary} ephemeris files in the next sections) and the SPICE
kernel files (called @code{SPICE} ephemeris files in the next sections).  At the
moment, supported SPICE files are:

@itemize
@item text Planetary Constants Kernel (KPL/PCK) files;
@item binary PCK (DAF/PCK) files;
@item binary SPK (DAF/SPK) files containing segments of type 1, 2, 3, 5, 8, 9,
12, 13, 17, 18, 19, 20, 21, 102, 103 and 120;
@item meta kernel (KPL/MK) files;
@item frame kernel (KPL/FK) files (only basic support).
@end itemize\n")
    (license license:cecill)))

(define-public calcmysky
  (package
    (name "calcmysky")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/10110111/CalcMySky")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yavkxb15j8ylgsk6jbw3ni0vcky2wpmcl12qnv2py4j0cpcgq02"))))
    (build-system qt-build-system)
    (arguments
     (list #:qtbase qtbase
           #:configure-flags
           #~(list "-DQT_VERSION=6"
                   "-DCMAKE_CXX_FLAGS=-fPIC")))
    (inputs
     (list eigen glm qtbase qtwayland))
    (home-page "https://10110111.github.io/CalcMySky/")
    (synopsis "Simulator of light scattering by planetary atmospheres")
    (description
     "CalcMySky is a software package that simulates scattering of light by the
atmosphere to render daytime and twilight skies (without stars).  Its primary
purpose is to enable realistic view of the sky in applications such as
planetaria.  Secondary objective is to make it possible to explore atmospheric
effects such as glories, fogbows etc., as well as simulate unusual environments
such as on Mars or an exoplanet orbiting a star with a non-solar spectrum of
radiation.

This package consists of three parts:

@itemize
@item @code{calcmysky} utility that does the precomputation of the atmosphere
model to enable rendering.

@item @code{libShowMySky} library that lets the applications render the
atmosphere model.

@item @code{ShowMySky} preview GUI that makes it possible to preview the
rendering of the atmosphere model and examine its properties.
@end itemize")
    (license (list license:gpl2
                   license:gpl3))))

(define-public casacore
  (package
    (name "casacore")
    (version "3.8.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/casacore/casacore")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04xwcran7dg5yfribl2kmf69kznsamj0v5qcj08q2q1w3l1x3ikk"))))
    (build-system cmake-build-system)
    (arguments
     (list
      ;; Note: There are multiple failures in
      ;; tests which require additional measures data. They are
      ;; distributed via FTP without any license:
      ;; ftp://ftp.astron.nl/outgoing/Measures/
      ;; TODO: Check how to fix tests.
      #:tests? #f
      #:parallel-build? #t
      #:configure-flags
      #~(list "-DBUILD_PYTHON3=ON"
              "-DBUILD_PYTHON=OFF"
              "-DUSE_HDF5=ON"
              "-DUSE_OPENMP=OFF"
              "-DUSE_THREADS=ON"
              (string-append "-DDATA_DIR=" #$output "/data")
              (string-append "-DPYTHON3_EXECUTABLE="
                             #$(this-package-input "python") "/bin")
              (string-append "-DPYTHON3_INCLUDE_DIR="
                             #$(this-package-input "python") "/include")
              (string-append "-DPYTHON3_LIBRARY="
                             #$(this-package-input "python") "/lib"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-env
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-after 'unpack 'use-absolute-rm
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "casa/OS/test/tFile.run"
                (("/bin/rm")
                 (search-input-file inputs "/bin/rm")))))
          (add-after 'unpack 'use-absolute-python3
            (lambda _
              (substitute* "build-tools/casacore_floatcheck"
                (("#!/usr/bin/env python")
                 (string-append "#!" (which "python3"))))))
          ;; NOTE: (Sharlatan-20220611T200837+0100): Workaround for casacore
          ;; tests stuck with missing "qsub" issue.
          ;; https://github.com/casacore/casacore/issues/1122
          (add-after 'unpack 'patch-pre-test-checks
            (lambda _
              (substitute* "build-tools/casacore_assay"
                (("QSUBP=.*$") "QSUBP=\n")
                (("YODP=.*$") "YODP=\n"))))
          ;; XXX: It fails to find the stdlib types when the gfortran header
          ;; is used.  Remove gfortran from CPLUS_INCLUDE_PATH as a
          ;; workaround.  Taken from <https://issues.guix.gnu.org/73439#45>.
          (add-after 'set-paths 'hide-gfortran
            (lambda _
              (let ((gfortran #$(this-package-input "gfortran")))
                (setenv "CPLUS_INCLUDE_PATH"
                        (string-join
                         (delete (string-append gfortran "/include/c++")
                                 (string-split (getenv "CPLUS_INCLUDE_PATH") #\:))
                         ":"))))))))
    (native-inputs
     (list bison
           boost
           flex
           readline))
    (inputs
     (list cfitsio
           fftw
           fftwf
           gfortran
           gsl
           hdf5
           libdeflate
           ncurses
           openblas
           python
           python-numpy
           wcslib))
    (home-page "https://casacore.github.io/casacore/")
    (synopsis "Suite of C++ libraries for radio astronomy data processing")
    (description
     "The casacore package contains the core libraries of the old
AIPS++/CASA (Common Astronomy Software Application) package.  This split was
made to get a better separation of core libraries and applications.
@url{https://casa.nrao.edu/, CASA} is now built on top of Casacore.")
    (license license:gpl2+)))

(define-public casacore-data
  ;; Meeasures data is updated daily and distributed via Westerbork Synthesis
  ;; Radio Telescope (WSRT) FTP server.
  (package
    (name "casacore-data")
    (version "20260715-160001")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "ftp://ftp.astron.nl/outgoing/Measures/"
                           "WSRT_Measures_" version ".ztar"))
       (sha256
        (base32 "1mrajq3wjnixm0j7lmfjr8pyn3y5ajviisx24r4vib6ybkg7lq7i"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:patch-shebangs? #f
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan
      #~'(("ephemerides" "share/casacore-data/ephemerides")
          ("geodetic" "share/casacore-data/geodetic"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'unpack-measures
            (lambda _
              (invoke "tar" "xvzf"
                      (string-append "WSRT_Measures_" #$version ".ztar"))
              (invoke "rm" "-vf"
                      (string-append "WSRT_Measures_" #$version ".ztar")))))))
    (home-page "https://astron.nl")
    (synopsis "Measures data for Casacore")
    (description "Westerbork Synthesis Radio Telescope (WSRT) measures data.")
    (license license:public-domain)))

(define-public casacore-for-aoflagger
  (hidden-package
   (package
     (inherit casacore)
     (name "casacore")
     (version "3.8.1")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/casacore/casacore")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "13h1vkm64fhmdxyc9nnysj12wk5cjghs5pkmdrar6myqfazis2p0")))))))

(define-public ccfits
  (package
    (name "ccfits")
    (version "2.7")
    ;; Updater struggles to determine the version, check for the latest one on
    ;; <https://heasarc.gsfc.nasa.gov/FTP/software/fitsio/ccfits/> or on the
    ;; home page.
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://heasarc.gsfc.nasa.gov/FTP/software/fitsio/ccfits/v"
             version "/CCfits-" version ".tar.gz"))
       (sha256
        (base32 "06mhvvdsaqvk3cc309gv6zd4lcxm5q5aialaq0n77gzczv94cdgn"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS=ON"
              "-DTESTS=ON")))
    (inputs (list cfitsio zlib))
    (home-page "https://heasarc.gsfc.nasa.gov/docs/software/fitsio/ccfits/")
    (synopsis "C++ interface to the CFITSIO")
    (description
     "CCfits is an object oriented interface to the cfitsio library.  It is
designed to make the capabilities of cfitsio available to programmers working
in C++.  It is written in ANSI C++ and implemented using the C++ Standard
Library with namespaces, exception handling, and member template functions.")
    (license (license:non-copyleft "file://License.txt"
                                   "See License.txt in the distribution."))))

(define-public celestia
  ;; 1.6.4 was placed in 2023 while master migrated to Qt6, use the latest
  ;; commit for now.
  (let ((commit "6de0339a85be38e85e2ad34f58850700be4342c5")
        (revision "1"))
    (package
      (name "celestia")
      (version (git-version "1.6.4" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/celestiaproject/celestia")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0jjcirjnvj670m2xmcsmvqxpk303mb7bf3y41zrr53rgykqd7ypf"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:tests? #f     ;no tests were found
        #:configure-flags
        #~(list "-DENABLE_FFMPEG=ON"
                "-DENABLE_GLES=ON"
                "-DENABLE_LIBAVIF=ON"
                "-DENABLE_QT6=ON"
                "-DENABLE_TOOLS=ON"
                "-DUSE_QT6=ON")
        #:phases
        #~(modify-phases %standard-phases
            ;; TODO: Wrap celestia-content instead of copying it, if possible.
            (add-after 'install 'install-content
              (lambda _
                (copy-recursively
                 (string-append #$(this-package-native-input "celestia-content")
                                "/share")
                 (string-append #$output "/share")))))))
      (native-inputs
       (list boost
             celestia-content
             gettext-minimal
             pkg-config))
      (inputs
       (list eigen
             ffmpeg
             fmt
             freetype
             glu
             gperf
             libavif
             libepoxy
             libjpeg-turbo
             libpng
             mesa
             qtbase
             qtwayland))
      (propagated-inputs
       (list lua
             perl))
      (home-page "https://celestia.space/")
      (synopsis "Real-time 3D visualization of space")
      (description
       "This simulation program lets you explore our universe in three
dimensions.  Celestia simulates many different types of celestial objects.
From planets and moons to star clusters and galaxies, you can visit every
object in the expandable database and view it from any point in space and
time.  The position and movement of solar system objects is calculated
accurately in real time at any rate desired.")
      (license license:gpl2+))))

(define-public celestia-content
  ;; No releases or version tags.
  (let ((commit "eab93932c85fa315f370477ee8c6b7e15f12c327")
        (revision "11"))
    (package
      (name "celestia-content")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/CelestiaProject/CelestiaContent")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "02l00x86v4bd0yfyjk8c5mjhkmnw0xdmzgndkygpls6f6wc7qf38"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:tests? #f))   ;no tests were found
      (native-inputs
       (list gettext-minimal
             imagemagick))
      (home-page "https://celestia.space/")
      (synopsis "Data files for Celestia space simulator")
      (description
       "This package provides data content for Celestia.
@itemize
@item Scientific Data Base
@item Texture maps
@item 3D Models
@end itemize")
      (license license:gpl2+))))

(define-public cext
  (package
    (name "cext")
    (version "1.3.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/cext/"
             "cext-" version ".tar.gz"))
       (sha256
        (base32 "0790f8h5mczbc6whr8rcfajbr5jwh70m25xmdrsjdbb3191k49b2"))))
    (build-system gnu-build-system)
    ;; I could not find actual homepage of the project on
    ;; <https://www.eso.org/public/about-eso/>.
    (home-page "https://www.eso.org/public/")
    (synopsis "ESO's C Library Extensions")
    (description
     "This package provdies @code{libcext} - ESO's C Library Extensions.  It
is a C utility library,which is used to implement ESO's Common Pipeline
Library (CPL).  This package provides the libcext library including the
on-line reference manual.")
    (license license:gpl2+)))

(define-public cfitsio
  (package
    (name "cfitsio")
    (version "4.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              ;; FTP: https://heasarc.gsfc.nasa.gov/FTP/software/fitsio/c/
              (url "https://github.com/HEASARC/cfitsio")
              (commit (string-append name "-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a7fgsvyv3zgi5ni1c3brxrq7ivq63881hdxp8c1pyhzqsa74klk"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "--enable-reentrant"
              (string-append "--with-bzip2=" #$(this-package-input "bzip2")))))
    (native-inputs (list gfortran))
    (inputs (list bzip2 curl zlib))
    (home-page "https://heasarc.gsfc.nasa.gov/fitsio/fitsio.html")
    (synopsis "Library for reading and writing FITS files")
    (description
     "CFITSIO provides simple high-level routines for reading and writing
@acronym{Flexible Image Transport System,FITS} files that insulate the
programmer from the internal complexities of the FITS format.  CFITSIO also
provides many advanced features for manipulating and filtering the information
in FITS files.")
    (license (license:non-copyleft "file://License.txt"
                                   "See License.txt in the distribution."))))

;;; The version is required for gnuastro.  It fails on check phase with a
;;; newer version.
(define-public cfitsio-4.4
  (package
    (inherit cfitsio)
    (version "4.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://heasarc.gsfc.nasa.gov/FTP/software/fitsio/c/"
             "cfitsio-" version ".tar.gz"))
       (sha256
        (base32 "098x1l8ijwsjp2ivp3v7pamrmpgwj5xmgb4yppm9w3w044zxr8b6"))))
    (arguments
     (list
      #:configure-flags
      #~(list "--enable-reentrant"
              (string-append "--with-bzip2=" #$(this-package-input "bzip2")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-paths
            (lambda _
              (substitute* "Makefile.in" (("/bin/") ""))))
          (delete 'check)
          ;; TODO: Testing steps are sourced from docs/fitsio.pdf, implement
          ;; the logic in Guile in the future.
          (add-after 'install 'post-install-check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "make" "testprog")
                (with-output-to-file "testprog.lis" (lambda _(invoke "./testprog")))
                (invoke "diff" "-r" "testprog.lis" "testprog.out")
                (invoke "cmp" "-l" "testprog.fit" "testprog.std")))))))))

(define-public cianna
  (package
    (name "cianna")
    ;; Project does not publish regular releases, see:
    ;; <https://github.com/Deyht/CIANNA/issues/3>.
    (properties '((commit . "7e22ab36c9ee2ad32e22c54772fd40687b8bcd0a")
                  (revision . "1")))
    (version (git-version "1.0.1.4"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Deyht/CIANNA")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0922n0frvvzia5il1jjxs7yzjrlzymn790c6rbyddz9xnxrp99jd"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f        ;no tests
      #:build-type "Release"
      #:configure-flags
      #~(list "-DUSE_BLAS=ON" "-DBUILD_MODULE=OFF" "-DUSE_CUDA=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (replace 'install             ;no install rule
            (lambda _
              (let ((bin (string-append #$output "/bin")))
                (install-file "cianna" bin)))))))
    (inputs
     (list openblas))
    (home-page "https://github.com/Deyht/CIANNA")
    (synopsis "Deep learning framework for astronomical data analysis")
    (description
     "This package provides a @acronym{CIANNA, Convolutional Interactive
Artificial Neural Networks by/for Astrophysicists} - a general-purpose deep
learning framework primarily developed and used for astronomical data
analysis.")
    (license license:asl2.0)))

(define-public cpl
  (package
    (name "cpl")
    (version "7.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/cpl/cpl-"
             version ".tar.gz"))
       (sha256
        (base32 "1m4brm7dizwsld56q43mrwvld3390af5irgk8848iayyx5ki85v3"))))
    (build-system gnu-build-system)
    (arguments
     ;; pycpl expects to find a lib/esopipes-plugins directory.  This is
     ;; overruled by the PYESOREX_PLUGIN_DIR search path, but the default
     ;; directory is still consulted and therefore needs to exist.
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'create-plugins-directory
            (lambda _
              (mkdir-p (string-append #$output "/lib/esopipes-plugins")))))))
    (native-inputs
     (list automake
           autoconf
           libtool
           pkg-config
           perl))
    (inputs
     (list cext
           cfitsio
           wcslib
           fftw
           fftwf))
    (home-page "https://www.eso.org/sci/software/cpl/")
    (synopsis "Common Pipeline Library for astronomical data reduction")
    (description
     "The @acronym{CPL, Common Pipeline Library} comprises a set of ISO-C
libraries that provide a comprehensive, efficient and robust software toolkit
to develop astronomical data-reduction tasks (known as recipes).  These
data-reduction tasks can then be executed manually by a user, or can be
triggered in an automated data-reduction framework (known as pipelines) which
are used at @acronym{ESO, European Southern Observatory} to monitor the health
status of @acronym{VLT, Very Large Telescope} instruments, for quick-look data
processing at the observatory, and the creation of data products available
from the ESO archive facility.")
    (license license:gpl2+)))

(define-public cpl-7.3
  (package
    (inherit cpl)
    (version "7.3.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/cpl/cpl-"
             version ".tar.gz"))
       (sha256
        (base32 "090xp9scg34z60iiklf8w7gmbjbja3sdv7xk97pn8llklvks8xgi"))))
    (inputs
     (list cfitsio
           wcslib
           fftw
           fftwf))))

(define-public erfa
  (package
    (name "erfa")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/liberfa/erfa")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hxjbcvdlq4871r17fphbaf3bd8dsjagp1rdb3j8v6kr4f1dil9n"))))
    (build-system gnu-build-system)
    (native-inputs
     (list automake autoconf libtool pkg-config))
    (home-page "https://github.com/liberfa/erfa")
    (synopsis "Essential Routines for Fundamental Astronomy")
    (description
     "The @acronym{ERFA, Essential Routines for Fundamental Astronomy} C library
contains key algorithms for astronomy, and is based on the @acronym{SOFA,
Standards of Fundamental Astronomy} library published by the @acronym{IAU,
International Astronomical Union}.")
    (license license:bsd-3)))

(define-public esorex
  (package
    (name "esorex")
    (version "3.13.11")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/esorex/esorex-"
             version ".tar.gz"))
       (sha256
        (base32 "04mvmrkannmjcb59v6r30xyd6w3mw4f64lcsrk71083d9i73ijia"))))
    (build-system gnu-build-system)
    (native-inputs
     (list automake
           autoconf
           libtool
           pkg-config
           perl))
    (inputs
     (list cext
           cfitsio
           cpl
           wcslib))
    (native-search-paths
     (list (search-path-specification
             (variable "ESOREX_PLUGIN_DIR")
             (files '("lib/esopipes-plugins")))))
    (home-page "https://www.eso.org/sci/software/cpl/esorex.html")
    (synopsis "The European Southern Observatory Recipe Execution Tool")
    (description
     "EsoRex is the @acronym{European Southern Observatory, ESO} Recipe
Execution Tool.  It can list, configure and execute @acronym{Common Pipeline
Library, CPL}-based recipes from the command line.")
    ;; Set a rerlease-monitoring-url because the ftp directory includes
    ;; prereleases that should not be refreshed to.
    (properties `((release-monitoring-url
                   . "https://www.eso.org/sci/software/cpl/download.html")))
    (license license:gpl2+)))

(define-public eye
  (package
    (name "eye")
    (version "1.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/eye")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1j8rpgz3fjp6fw0qmxgfqycf3n01fzxds4w12vgyrhbnk658ia41"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "CPPFLAGS=-fcommon")))    ; fix build with GCC 10
    (home-page "https://www.astromatic.net/software/eye")
    (synopsis "Small image feature detector using machine learning")
    (description
     "In @acronym{EyE, Enhance Your Extraction} an artificial neural network
connected to pixels of a moving window (@dfn{retina}) is trained to associate
these input stimuli to the corresponding response in one or several output
image(s).  The resulting filter can be loaded in SExtractor to operate
complex, wildly non-linear filters on astronomical images.  Typical
applications of EyE include adaptive filtering, feature detection and cosmetic
corrections.")
    (license license:cecill)))

(define-public fitsverify
  (package
    (name "fitsverify")
    (version "4.22")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://heasarc.gsfc.nasa.gov/docs/software/ftools/"
                           name "/" name "-" version ".tar.gz"))
       (sha256
        (base32 "1d0qvgmrpv09qm4vi4n26frx4qb3mrdn261rs6vvrvg0lw1yhibc"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ;no tests
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure) ; no configure
          (replace 'build
            (lambda* _
              ;; Build steps are taken from Debian's package definition.
              (invoke #$(cc-for-target) "-o" #$name
                      "ftverify.c"
                      "fvrf_data.c"
                      "fvrf_file.c"
                      "fvrf_head.c"
                      "fvrf_key.c"
                      "fvrf_misc.c"
                      "-DSTANDALONE"
                      "-lcfitsio"
                      "-lm")))
          (replace 'install
            (lambda _
              (install-file #$name (string-append #$output "/bin")))))))
    (inputs
     (list cfitsio))
    (home-page "https://heasarc.gsfc.nasa.gov/docs/software/ftools/fitsverify/index.html")
    (synopsis "FITS File Format-Verification Tool")
    (description
     "Fitsverify is a computer program that rigorously checks whether a
@acronym{FITS, Flexible Image Transport System} data file conforms to the
requirements defined in Version 3.0 of the
@url{http://fits.gsfc.nasa.gov/fits_documentation.html, FITS Standard
document}.")
    (properties
     '((release-monitoring-url .
        "https://heasarc.gsfc.nasa.gov/docs/software/ftools/fitsverify/")))
    ;; The license is the same as for CFITSIO, see
    ;; URL: <https://salsa.debian.org/debian-astro-team/fitsverify>
    ;; File: <debian/copyright>
    (license (license:non-copyleft "file://License.txt"
                                   "See License.txt in the distribution."))))

(define-public genetic
  (package
    (name "genetic")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pynbody/genetic")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pwvr8bvnbp6d16f51hy981pdlrqz9yf9fh2wvxl958ikyjmaaiy"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'link-highfive
            (lambda _
              (rmdir "genetIC/HighFive")
              (symlink #+(package-source (this-package-native-input "highfive"))
                       (string-append (getcwd) "/HighFive"))))
          (add-before 'check 'delete-problematic-tests
            (lambda _
              (with-directory-excursion "../source/genetIC/tests"
                (for-each delete-file-recursively
                          ;; XXX: Some NumPy related tests failed with "Arrays
                          ;; are not almost equal to <...> decimals", it
                          ;; might need attention.
                          (list "test_06c_stray_subsampling"
                                "test_09a_border_safety"
                                "test_10a_gadget"
                                "test_10b_gadget_zoom_varimass"
                                "test_10c_gadget_zoom_ptype"
                                "test_10d_gadget_flagged_particles"
                                "test_10e_gadget_zoom_ptype_resample"
                                "test_10g_gadget_multifile_baryons"
                                "test_10h_gadget_zoom_ptype_gas"
                                "test_10i_gadget_zoom_ptype_autopad"
                                "test_14_velocity_modif"
                                "test_17_reversal"
                                "test_19_rounding_errors"
                                "test_22_angular_momentum_modif"
                                "test_26_gadgethdf"
                                "test_26a_gadgethdf_multifile_baryons"
                                ;; Error "File zoomtest.txt not found" on line
                                ;; 27 ("idfile zoomtest.txt")
                                "test_10f_gadget_multifile")))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-directory-excursion "../source/genetIC/tests"
                  ;; Matplotlib needs to write access.
                  (setenv "HOME" "/tmp")
                  (invoke "./run_tests.sh"))))))))
    (native-inputs
     (list boost
           git-minimal/pinned
           highfive
           pkg-config
           python-pynbody
           python-wrapper))
    (inputs
     (list fftw
           fftwf
           gsl
           hdf5))
    (home-page "https://github.com/pynbody/genetic")
    (synopsis "Genetically-modified initial conditions generator")
    (description
     "GenetIC is a code to generate initial conditions for cosmological
simulations, especially for zoom simulations of galaxies.  It provides support
for \"genetic modifications\" as described by e.g.
@url{https://arxiv.org/abs/1504.07250, Roth et al 2015},
@url{https://arxiv.org/abs/1706.04615, Rey & Pontzen 2018}.  It also supports
'splicing' as described by @url{https://arxiv.org/abs/2107.03407, Cadiou et al
2021}.")
    (license license:gpl3+)))

(define-public ginga
  (package
    (name "ginga")
    (version "7.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ejeschke/ginga")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zr9a1083pbci2v44zn02ii0imgzjdqi7m0jn4mxs8v1fbhaif0a"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             (substitute* "setup.cfg"
               ;; All tests passed with older Pillow, remove when it's
               ;; updated.
               (("pillow>=12.3.0") "pillow"))))
          (add-before 'sanity-check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-attrs
           python-pytest-doctestplus
           python-pytest-astropy
           python-pytest-astropy-header
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list python-astropy
           python-numpy
           python-packaging
           python-pillow
           python-puremagic
           python-pyyaml
           python-qtpy
           ;; [optional]
           opencv
           python-astroquery
           python-dateutil
           python-exif-read
           python-matplotlib
           python-photutils
           python-pillow-heif
           python-pycairo
           python-pyqt-6
           python-pyside-6
           python-scipy
           python-tornado))
    (home-page "https://ejeschke.github.io/ginga/")
    (synopsis "Scientific image viewer and toolkit for FITS files")
    (description
     "Ginga is a toolkit designed for building viewers for scientific image
data in Python, visualizing 2D pixel data in numpy arrays.  It can view
astronomical data such as contained in files based on the FITS (Flexible Image
Transport System) file format.  It is written and is maintained by software
engineers at the National Astronomical Observatory of Japan (NAOJ), the Space
Telescope Science Institute (STScI), and other contributing entities.

The Ginga toolkit centers around an image display object which supports
zooming and panning, color and intensity mapping, a choice of several
automatic cut levels algorithms and canvases for plotting scalable geometric
forms.  In addition to this widget, a general purpose \"reference\" FITS
viewer is provided, based on a plugin framework.  A fairly complete set of
standard plugins are provided for features that we expect from a modern FITS
viewer: panning and zooming windows, star catalog access, cuts, star
pick/FWHM, thumbnails, etc.")
(license license:bsd-3)))

(define-public glnemo2
  (package
    (name "glnemo2")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.lam.fr/jclamber/glnemo2")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03ql9wiih2ymiszyiran8n2s7p1832w9lig8gvv350llrzgn2391"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f        ; No test target
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-libraries-paths
            (lambda _
              (substitute* "CMakeLists.txt"
                ;; There is some not straightforward logic on how to set
                ;; the installation prefix for the project; inherit it
                ;; from the build-system default flags.
                (("CMAKE_INSTALL_PREFIX  \"/usr\"")
                 "CMAKE_INSTALL_PREFIX")
                (("/usr/include/CCfits")
                 (string-append
                  #$(this-package-input "ccfits") "/include/CCfits"))
                (("/usr/include/tirpc")
                 (string-append
                  #$(this-package-input "libtirpc") "/include/tirpc"))
                ;; It tries to detect library in two "predictable" paths,
                ;; required during the link phase.
                (("/usr/lib64/libtirpc.so")
                 (string-append
                  #$(this-package-input "libtirpc") "/lib/libtirpc.so"))))))))
    (inputs
     (list ccfits
           cfitsio
           freetype
           glm
           glu
           hdf5
           libtirpc
           qtbase
           zlib))
    (home-page "https://projets.lam.fr/projects/glnemo2/wiki/Wiki")
    (synopsis "3D interactive visualization program for n-body like particles")
    (description
     "GLNEMO2 is an interactive 3D visualization program which displays
particles positions of the different components (gas, stars, disk, dark
matter halo, bulge) of an N-body snapshot.  It is a tool for running
N-body simulations from isolated galaxies to cosmological simulations.
It has a graphical user interface (based on QT 5.X API), uses a fast
3D engine (OPenGL and GLSL), and is generic with the possibility to load
different kinds of input files.")
    (license license:cecill)))

(define-public gnuastro
  (package
    (name "gnuastro")
    (version "0.24")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://gnu/gnuastro/gnuastro-"
                           version ".tar.lz"))
       (sha256
        (base32
         "0z2i5cx4wx1m90nyg98f653gwdil86mi0w55sg8rick4rg2a9ifz"))))
    (build-system gnu-build-system)
    (arguments
     '(#:configure-flags '("--disable-static")))
    (inputs
     (list cfitsio-4.4
           curl
           gsl
           libgit2
           libjpeg-turbo
           libtiff
           wcslib
           zlib))
    (native-inputs
     (list libtool lzip))
    (home-page "https://www.gnu.org/software/gnuastro/")
    (synopsis "Astronomy utilities")
    (description "The GNU Astronomy Utilities (Gnuastro) is a suite of
programs for the manipulation and analysis of astronomical data.")
    (license license:gpl3+)))

(define-public gpredict
  (package
    (name "gpredict")
    (version "2.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/csete/gpredict")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1np1fif9jgmv3s28lcwc4pvkx386bwf9v08g5ix8izqm4wvk8l9s"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'bootstrap
            (lambda _
              (invoke "autoreconf" "-vif")
              (invoke "intltoolize" "--force" "--automake"))))))
    (native-inputs
     (list autoconf
           automake
           gettext-minimal
           (list glib "bin") ; glib-gettextize
           intltool
           libtool
           pkg-config))
    (inputs
     (list curl
           glib
           goocanvas
           gtk+))
    (home-page "https://oz9aec.dk/gpredict/")
    (synopsis "Satellite tracking and orbit prediction application")
    (description
     "Gpredict is a real-time satellite tracking and orbit prediction
application.  It can track a large number of satellites and display their
position and other data in lists, tables, maps, and polar plots (radar view).
Gpredict can also predict the time of future passes for a satellite, and
provide you with detailed information about each pass.

Some core features of Gpredict include:

@itemize
@item Tracking of a large number of satellites only limited by the physical
memory and processing power of the computer
@item Display the tracking data in lists, maps, polar plots and any
combination of these
@item Have many modules open at the same either in a notebook or in their own
windows.  The modules can also run in full-screen mode
@item You can use many ground stations
@item Predict upcoming passes
@item Gpredict can run in real-time, simulated real-time (fast forward and
backward), and manual time control
@item Detailed information both the real time and non-real time modes
@item Doppler tuning of radios via Hamlib rigctld
@item Antenna rotator control via Hamlib rotctld
@end itemize")
    (license license:gpl2+)))

(define-public hdrl
  (package
    (name "hdrl")
    (version "1.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/hdrl/hdrl-"
             version ".tar.gz"))
       (sha256
        (base32 "0y1kp5i7847liw8zr1m5mw3hl5ygcr5lm5m2plx024pn001b8z34"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "--enable-standalone"
              (string-append "CC=" #$(cc-for-target))
              (string-append "--prefix=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'skip-tests
            (lambda _
              ;; Test tries to download calibration data from
              ;; <https://ftp.eso.org/pub/dfs/pipelines/gravity/finals2000A.data>
              ;; 2.3M.
              (substitute* "tests/Makefile.am"
                ((".*hdrl_download-test.*") ""))))
          (replace 'bootstrap
            (lambda _
              (invoke "autoreconf" "-vif"))))))
      (native-inputs
     (list automake
           autoconf
           libtool
           pkg-config))
    (inputs
     (list cfitsio
           fftwf
           cpl-7.3      ;CPL (headers) was not found on your system for v7.4
           curl
           erfa
           gsl
           wcslib))
    ;; I could not find actual homepage of the project on
    ;; <https://www.eso.org/public/about-eso/>.
    (home-page "https://www.eso.org/public/")
    (synopsis "ESO High-level Data Reduction Library")
    (description
     "@acronym{High-level Data Reduction Library, HDRL} provides
instrument-independent, high-level scientific functions for ESO data reduction
pipelines.  It aims to concentrate cross-pipeline algorithms in a single
place, verify and homogenize algorithms, implement error propagation, and is
extensively tested.  Pipeline developers and instrument consortia can use HDRL
so that bug-fixes and improvements benefit all pipelines that use it.

This package includes the HDRL library (built on top of the ESO
@acronym{Common Pipeline Library, CPL}, unit tests, and documentation.  The
library covers functionalities such as: overscan, bias, dark, flat, bad-pixel
handling, Strehl, fringing, catalogue operations, efficiency and response
computation, refraction and airmass, pattern noise, resampling, limiting
magnitude, and barycentric correction.")
    (license license:gpl2+)))

(define* (healpix-source #:key version sha256-base32-hash)
    ;; The sources of HEALPix contains 6 independent packages (Fortran90, IDL,
    ;; C, C++, Java and Python) and distributed together with libsharp.  There
    ;; is also a fresh C++ tarball which does not follow the naming pattern
    ;; e.g. healpix_cxx-3.82.1.tar.gz.
     (origin
       (method url-fetch)
       (uri
        (let* ((name "Healpix")
               (version-list (string-split version #\.))
               (name+version (format #f "~a_~{~a.~a~a~}" name version-list)))
          (string-append "mirror://sourceforge/healpix/"
                         name+version "/" name+version "_" "2024Nov13.tar.gz")))
       (sha256
        (base32 sha256-base32-hash ))))

(define-public healpix
  (package
    (name "healpix")
    (version "3.8.3")
    (source
     (healpix-source
      #:version version
      #:sha256-base32-hash "1nhxad4zbk6qm6zblvyvyaavfq7vy8asq150n83dfvsrzj7c2xl8"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ; no tests
      #:make-flags
      #~(list "shared"
              "AR=ar -rsv"
              "OPT=-O2 -Wall"
              "PIC=-fPIC"
              (string-append "CC=" #$(cc-for-target))
              (string-append "CFITSIO_INCDIR="
                             #$(this-package-input "cfitsio") "/include")
              (string-append "CFITSIO_LIBDIR="
                             #$(this-package-input "cfitsio") "/lib")
              (string-append "INCDIR=" #$output "/include")
              (string-append "LIBDIR=" #$output "/lib"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure) ; no configure
          (add-after 'unpack 'chdir-c
            (lambda _
              (chdir "src/C/subs")))
          (add-before 'install 'set-output-directories
            (lambda _
              (mkdir-p (string-append #$output "/include"))
              (mkdir-p (string-append #$output "/lib")))))))
    (native-inputs
     (list pkg-config autoconf automake))
    (inputs
     (list cfitsio))
    (home-page "https://healpix.sourceforge.io/")
    (synopsis "Representation of spherical data")
    (description
     "@acronym{HEALPix, Hierarchical Equal Area isoLatitude Pixelation} of a
sphere produces a subdivision of a spherical surface in which each pixel
covers the same surface area as every other pixel.  This package provides the
dynamic library for the C language implementation of HEALPix.")
    (license license:gpl2+)))

(define-public healpix-cxx
  (package
    (inherit healpix)
    (name "healpix-cxx")
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir-cxx
            (lambda _
              (chdir "src/cxx")))
          (add-after 'chdir-cxx 'adjust-unit-tests
            (lambda _
              (substitute* "configure.ac"
                ;; Run unit tests using serial harness, taken from
                ;; <https://salsa.debian.org/debian-astro-team/healpix-cxx/>.
                (("foreign subdir-objects -Wall -Werror")
                 "foreign serial-tests subdir-objects -Wall -Werror"))))
           (replace 'bootstrap
             (lambda _
               (invoke "aclocal")
               (invoke "automake" "--add-missing")
               (invoke "autoconf"))))))
    (inputs (modify-inputs inputs
              (prepend libsharp zlib)))
    (description
     (string-replace-substring (package-description healpix)
                    "C language"
                    "C++ language"))))

(define-public imppg
  (package
    (name "imppg")
    (version "2.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/GreatAttractor/imppg")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fcssjpavjyvjwwbbcs2i0b0sk409hl7x8il88d7xviggfiyh1hm"))))
    (build-system cmake-build-system)
    (native-inputs
     (list boost
           pkg-config))
    (inputs
     (list cfitsio
           freeimage
           glew
           lua
           wxwidgets))
    (home-page "https://github.com/GreatAttractor/imppg")
    (synopsis "Astronomical Image Post-Proccessor (ImPPG)")
    (description
     "ImPPG performs Lucy-Richardson deconvolution, unsharp masking,
brightness normalization and tone curve adjustment.  It can also apply
previously specified processing settings to multiple images.  All operations
are performed using 32-bit floating-point arithmetic.

Supported input formats: FITS, BMP, JPEG, PNG, TIFF (most of bit depths and
compression methods), TGA and more.  Images are processed in grayscale and can
be saved as: BMP 8-bit; PNG 8-bit; TIFF 8-bit, 16-bit, 32-bit
floating-point (no compression, LZW- or ZIP-compressed), FITS 8-bit, 16-bit,
32-bit floating-point.")
    (license license:gpl3+)))

(define-public indi
  (package
    (name "indi")
    (version "2.2.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/indilib/indi")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01gwvpdsxhbxrnfaxgkwkv96xzhprwd7bgsfaxdfxi7clzw3bh6w"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:parallel-tests? #f  ; Socket address collisions between tests
      #:configure-flags
      #~(list "-DINDI_BUILD_UNITTESTS=ON"
              "-DINDI_BUILD_INTEGTESTS=ON"
              "-DCMAKE_INSTALL_LIBDIR=lib"
              ;; See: <https://github.com/indilib/indi/issues/2422>.
              "-DFIX_WARNINGS=OFF"
              (string-append "-DCMAKE_INSTALL_PREFIX=" #$output)
              (string-append "-DUDEVRULES_INSTALL_DIR=" #$output
                             "/lib/udev/rules.d"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-udev-rules
            (lambda _
              (substitute* (list "drivers/auxiliary/99-indi_auxiliary.rules"
                                 "drivers/video/80-dbk21-camera.rules")
                (("/bin/sh") (which "sh"))
                (("/sbin/modprobe")
                 (string-append #$(this-package-input "kmod")
                                "/bin/modprobe")))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-directory-excursion "integs"
                  (invoke "ctest" "-V" "--output-on-failure"))
                (with-directory-excursion "test"
                  (invoke "ctest" "-V"))))))))
    (native-inputs
     (list googletest
           pkg-config))
    (inputs
     (list cfitsio
           curl
           fftw
           gsl
           kmod
           libev
           libjpeg-turbo
           libnova
           libtiff
           libusb
           zlib))
    (home-page "https://www.indilib.org")
    (synopsis "Library for astronimical instrumentation control")
    (description
     "INDI (Instrument-Neutral Device Interface) is a distributed XML-based
control protocol designed to operate astronomical instrumentation.  INDI is
small, flexible, easy to parse, scalable, and stateless.  It supports common
DCS functions such as remote control, data acquisition, monitoring, and a lot
more.")
    (license (list license:bsd-3
                   license:gpl2+
                   license:lgpl2.0+
                   license:lgpl2.1+))))

;; For Stellarium@26.1, remove when a fresh version is released.
(define-public indi-2.2.1
  (hidden-package
   (package
     (inherit indi)
     (name "indi")
     (version "2.2.1.1")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/indilib/indi")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "06p1hdvbs63nmrkzhp9mqw4ayvhx1wbh1w80ikq896k30i9sx5g0")))))))

(define-public iraf-community
  (package
    (name "iraf-community")
    (version "2.18.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/iraf-community/iraf")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bp88lgciibkm83jbmv8nazz8mzcrl1vlmll853fib6pwiikd015"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; XXX: All tests fail, figure out how to fix them.
      #:tests? #f
      ;; It fails with segmentation fault in parallel build
      #:parallel-build? #f
      ;; No such file or directory .../lib/iraf/lib/libmemdbg.a
      #:validate-runpath? #f
      #:make-flags
      #~(list (format #f "IRAFARCH=~a" (cond (#$(target-hurd?) "hurd")
                                             (#$(target-64bit?) "linux64")
                                             (else "linux")))
              "MNAME=linux64"
              (string-append "CC=" #$(cc-for-target))
              (string-append "prefix=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure) ;; no configure
          (add-after 'unpack 'patch-paths
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* (list "test/run_tests"
                                 "unix/boot/spp/xc.c"
                                 "unix/f2c/libf2c/makefile.u"
                                 "unix/f2c/src/changes"
                                 "unix/f2c/src/main.c"
                                 "unix/f2c/src/makefile.u"
                                 "unix/f2c/trim_f2c.sh"
                                 "unix/hlib/f77.sh"
                                 "unix/hlib/irafarch.sh"
                                 "unix/hlib/irafcl.sh"
                                 "unix/hlib/mkfloat"
                                 "unix/hlib/mkiraf.sh"
                                 "unix/hlib/mkmlist.sh"
                                 "unix/os/zoscmd.c")
                (("/bin/sh") (which "sh")))
              (substitute* "unix/hlib/irafarch.sh"
                (("/usr/bin/uname") (search-input-file inputs "/bin/uname"))
                (("/bin/uname") (search-input-file inputs "/bin/uname")))
              (substitute* "Makefile"
                (("DESTDIR./etc/iraf") "prefix)/etc/iraf")))))))
    (native-inputs
     (list bison flex perl))
    (inputs
     (list curl expat ncurses readline zlib))
    (home-page "https://iraf-community.github.io/")
    (synopsis "Image Reduction and Analysis Facility")
    (description
     "IRAF is the Image Reduction and Analysis Facility, a general purpose
software system for the reduction and analysis of astronomical data.  IRAF was
written by the @acronym{NOAO, National Optical Astronomy Observatories} in
Tucson, Arizona.  This package provides a community successor of the last IRAF
release from 2013.")
    ;; It's multi licenses project but primary one is MIT (Expat) it was
    ;; checked with upstream, see
    ;; <https://github.com/iraf-community/iraf/issues/403>.
    (license license:expat)))

(define-public java-cds-healpix
  ;; XXX: Upstream bundles java-commons-math3 available in Guix, find out how
  ;; to use the system package instead of it.
  (package
    (name "java-cds-healpix")
    (version "0.30.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cds-astro/cds-healpix-java")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15rsafxhawaars5m7wkys3y2cs1hfqpgczy7vqzag9b0dscli81c"))))
    (build-system ant-build-system)
    (arguments
     (list
      #:jar-name "cdshealpix.jar"
      #:source-dir "src/main/java/cds/healpix"
      #:test-dir "src/test"))
    (home-page "https://github.com/cds-astro/cds-healpix-java")
    (synopsis "CDS HEALPix library in Java")
    (description
     "This package provides a @acronym{Centre de Données astronomiques de
Strasbourg, CDS} implementation in Java of the @acronym{Hierarchical Equal
Area isoLatitude Pixelization of a sphere , HEALPix} tessellation.")
    (license license:bsd-3)))

(define-public libnova
  (package
    (name "libnova")
    (version "0.16")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.code.sf.net/p/libnova/libnova.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0icwylwkixihzni0kgl0j8dx3qhqvym6zv2hkw2dy6v9zvysrb1b"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-git-version
            (lambda _
              (substitute* "./git-version-gen"
                (("/bin/sh") (which "sh"))))))))
    (native-inputs
     (list autoconf automake libtool))
    (home-page "https://libnova.sourceforge.net/")
    (synopsis "Celestial mechanics, astrometry and astrodynamics library")
    (description
     "Libnova is a general purpose, double precision, Celestial Mechanics,
Astrometry and Astrodynamics library.")
    (license (list license:lgpl2.0+
                   license:gpl2+)))) ; examples/transforms.c & lntest/*.c

(define-public libpasastro
  (package
    (name "libpasastro")
    (version "1.4.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pchev/libpasastro")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0y8naadlcd0ybh0qnfpdz4rqfb5sml7x8hx4isk4r7d84iy4cl61"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ; no tests provided
      #:make-flags
      #~(list
         ;; Keep OS detection for the case when Hurd would be suitable to try.
         #$@(if (target-linux?) '("OS_TARGET=linux") '())
         ;; Enable buildtime CPU detection where supported,
         ;; and set a suitable CPU target variable.
         #$@(match (or (%current-target-system)
                       (%current-system))
              ("i686-linux"
               '("CPU_TARGET=i386"))
              ("x86_64-linux"
               '("CPU_TARGET=x86_64"))
              ;; There is no a case for RISCV in upstream, attempt to treat it
              ;; as ARM.
              ((or "armhf-linux" "aarch64-linux" "riscv64")
               '("CPU_TARGET=armv7l"))
              (_ '()))
         (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure))))
    (home-page "https://github.com/pchev/libpasastro")
    (synopsis "Interface to astronomy library for use from Pascal program")
    (description
     "This package provides shared libraries to interface Pascal program with
standard astronomy libraries:

@itemize
@item @code{libpasgetdss.so}: Interface with GetDSS to work with DSS images.
@item @code{libpasplan404.so}: Interface with Plan404 to compute planets
position.
@item @code{libpaswcs.so}: Interface with libwcs to work with FITS WCS.
@item @code{libpasspice.so}: To work with NAIF/SPICE kernel.
@end itemize")
      (license license:gpl2+)))

(define-public libsep
  (package
    (name "libsep")
    (version "1.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kbarbary/sep")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ni02sf3pcg438mi26csdcwsbq1v5mnxlna2aiwxj0mhq2psb1rw"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "CC=" #$(cc-for-target))
              (string-append "PREFIX=" #$output))
      #:modules '((guix build cmake-build-system)
                  ((guix build gnu-build-system) #:prefix gnu:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:rest args)
              (with-directory-excursion "../source"
                (apply (assoc-ref gnu:%standard-phases 'check)
                       #:test-target "test" args)))))))
    (native-inputs
     (list python-wrapper))
    (home-page "https://github.com/kbarbary/sep")
    (synopsis "Astronomical source extraction and photometry library")
    (description
     "SEP makes the core algorithms of
@url{https://www.astromatic.net/software/sextractor/, sextractor} available as
a library of stand-alone functions and classes.  These operate directly on
in-memory arrays (no FITS files or configuration files).  The code is derived
from the Source Extractor code base (written in C) and aims to produce results
compatible with Source Extractor whenever possible.  SEP consists of a C
library with no dependencies outside the standard library, and a Python module
that wraps the C library in a Pythonic API.  The Python wrapper operates on
NumPy arrays with NumPy as its only dependency.")
    (license (list license:expat license:lgpl3+ license:bsd-3))))

(define-public libsharp
  (package
    (name "libsharp")
    (version "3.8.2")
    (source
     (healpix-source
      #:version version
      #:sha256-base32-hash "09x1lafq01gzk16yvmz2pdhrxnqfjp3b2p9hlgy0dbrdg82ryqj7"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir-libsharp
            (lambda _
              (chdir "src/common_libraries/libsharp"))))))
    (home-page "https://healpix.sourceforge.io/")
    (synopsis "Efficient spherical harmonic transforms at arbitrary spins")
    (description
     "This package provides a librari for spherical harmonic
transforms (SHTs), which evolved from the libpsht library, addressing several
of its shortcomings, such as adding MPI support for distributed memory systems
and SHTs of fields with arbitrary spin, but also supporting new developments
in CPU instruction sets like the Advanced Vector Extensions (AVX) or fused
multiply-accumulate (FMA) instructions.  The library is implemented in
portable C99 and provides an interface that can be easily accessed from other
programming languages such as C++, Fortran, Python etc.  Generally, libsharp's
performance is at least on par with that of its predecessor; however,
significant improvements were made to the algorithms for scalar SHTs, which
are roughly twice as fast when using the same CPU capabilities.

Supporting paper is available at https://arxiv.org/abs/1303.4945")
    (license license:gpl2+)))

(define-public libskry
  (package
    (name "libskry")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/GreatAttractor/libskry")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14kwng0j8wqzlb0gqg3ayq36l15dpz7kvxc56fa47j55b376bwh6"))))
    (build-system gnu-build-system)
    (arguments
     `(#:make-flags
       (list
        (string-append
         "LIBAV_INCLUDE_PATH=" (assoc-ref %build-inputs "ffmpeg") "/include"))
       #:phases
       (modify-phases %standard-phases
         (delete 'configure) ;; no configure provided
         (delete 'check) ;; no tests provided
         (replace 'install
           ;; The Makefile lacks an ‘install’ target.
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (lib (string-append out "/lib"))
                    (include (string-append out "/include")))
               (copy-recursively "bin" lib)
               (copy-recursively "include" include))
             #t)))))
    (inputs
     (list ffmpeg-4))
    (home-page "https://github.com/GreatAttractor/libskry")
    (synopsis "Astronimical lucky imaging library")
    (description
     "@code{libskry} implements the lucky imaging principle of astronomical
imaging: creating a high-quality still image out of a series of many
thousands) low quality ones")
    (license license:gpl3+)))

(define-public libxisf
  (package
    (name "libxisf")
    (version "0.2.17")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitea.nouspiro.space/nou/libXISF")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ipl28c8s375lazyi2arcln3kkaq91lwr5skjacjpdmfp1l15v0i"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags #~(list "-DUSE_BUNDLED_LIBS=OFF")))
    (native-inputs
     (list pkg-config))
    (inputs
     (list lz4 pugixml zlib))
    (home-page "https://nouspiro.space/?page_id=306")
    (synopsis "Astronomical library to load and write XISF file format")
    (description
     "LibXISF is C++ library that can read and write @acronym{XISF,Extensible
Image Serialization Format} files produced by @url{https://pixinsight.com/,
PixInsight}.  It implements
@url{https://pixinsight.com/doc/docs/XISF-1.0-spec/XISF-1.0-spec.html, XISF
1.0 specification}.")
    (license license:gpl3+)))

(define-public missfits
  (package
    (name "missfits")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/missfits")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12ndvrr3l5j7ph2i5f3qf0wqmv5ymsyjzxnnypqajsvliw72iprh"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         ;; Address this link error:
         ;; ld: ... multiple definition of ... first defined here
         "CPPFLAGS=-fcommon")))
    (home-page "https://www.astromatic.net/software/missfits")
    (synopsis "FITS files Maintenance program")
    (description
     "MissFITS is a program that performs basic maintenance and packaging tasks
on FITS files:

@itemize
@item add/edit FITS header keywords
@item split/join @acronym{MEF, Multi-Extension-FITS} files
@item unpack/pack FITS data-cubes
@item create/check/update FITS checksums, using
@uref{http://www.adass.org/adass/proceedings/adass94/seamanr.html,
R. Seaman's protocol}
@end itemize\n")
    (license license:gpl3+)))

(define-public phd2
    (package
      (name "phd2")
      (version "2.6.14dev1")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/OpenPHDGuiding/phd2")
                (commit (string-append "v" version))))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1dlwiz3m43j6hw2garqhpv53mz495h5nw2kcs81zizg157h6wyr2"))
         (modules '((guix build utils)))
         (snippet #~(delete-all-but "thirdparty" "thirdparty.cmake"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:configure-flags
        #~(list "-DOPENSOURCE_ONLY=yes"
                "-DUSE_SYSTEM_CFITSIO=yes"
                "-DUSE_SYSTEM_EIGEN3=yes"
                "-DUSE_SYSTEM_GTEST=yes"
                "-DUSE_SYSTEM_LIBINDI=yes"
                "-DUSE_SYSTEM_LIBUSB=yes")))
      (native-inputs
       (list gettext-minimal
             googletest
             perl
             pkg-config
             python))
      (inputs
       (list cfitsio
             curl
             eigen
             gtk+
             indi
             libnova
             libusb
             opencv
             wxwidgets
             zlib))
      (home-page "https://openphdguiding.org")
      (synopsis "Teleskope guiding software")
      (description
       "PHD2 is the enhanced,second generation version of the PHD guiding
software from Stark Labs.")
      (license license:bsd-3)))

(define-public planetary-system-stacker
  (package
    (name "planetary-system-stacker")
    (version "0.9.8")
    ;; There is no tag for releases after 0.8.31; this commit corresponds to
    ;; version 0.9.8.
    (properties
     '((commit . "304952a8ac8e991e111e3fe2dba95a6ca4304b4e")
       (revision . "0")))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Rolf-Hempel/PlanetarySystemStacker")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ngzmr8b7xavivw76xfdqsgmi0k7n7qwmvqqawrdl7ygs5p2mnil"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #false                   ;none included
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'compatibility
           (lambda _
             (substitute* "planetary_system_stacker/planetary_system_stacker.py"
               (("import pip") "")
               (("pip.__version__") "''"))))
         (add-after 'unpack 'relax-requirements
           (lambda _
             (substitute* "setup.py"
               (("numpy <.*'") "numpy'")
               (("'opencv-python'") "") ;not detected, but it's available
               ((", <3.7'") "'")))))))
    (inputs
     (list opencv
           python-astropy
           python-matplotlib
           python-numpy
           python-pyqt
           python-psutil
           python-scipy
           python-scikit-image))
    (home-page "https://github.com/Rolf-Hempel/PlanetarySystemStacker")
    (synopsis
     "Stack frames of planetary system objects to produce a sharp image")
    (description
     "This software lets you produce a sharp image of a planetary system
object (moon, sun, planets) from many seeing-affected frames using the \"lucky
imaging\" technique.  Input to the program can be either video files or
directories containing still images.")
    (license license:gpl3)))

(define-public psfex
  (package
    (name "psfex")
    (version "3.24.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/psfex")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ykgzyxnxjxqk6b8jng006wjilg4fqaxclpfn8plg6brk1qf39sn"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "CPPFLAGS=-fcommon"
              "--enable-openblas"
              "--enable-plplot"
              (string-append "--with-fftw-libdir="
                             #$(this-package-input "fftw") "/lib")
              (string-append "--with-fftw-incdir="
                             #$(this-package-input "fftw") "/include")
              (string-append "--with-openblas-libdir="
                             #$(this-package-input "openblas") "/lib")
              (string-append "--with-openblas-incdir="
                             #$(this-package-input "openblas") "/include")
              (string-append "--with-plplot-libdir="
                             #$(this-package-input "plplot") "/lib")
              (string-append "--with-plplot-incdir="
                             #$(this-package-input "plplot") "/include"))))
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (inputs
     (list openblas fftw fftwf plplot))
    (home-page "https://www.astromatic.net/software/psfex/")
    (synopsis "Astronomical PSF modelling and quality assessment")
    (description
     "@acronym{PSFEx, PSF Extractor} extracts models of the @acronym{PSF,
Point Spread Function} from FITS images processed with SExtractor, and
measures the quality of images.  The generated PSF models can be used for
model-fitting photometry or morphological analyses.")
    (license license:gpl3+)))

(define-public python-acstools
  (package
    (name "python-acstools")
    (version "3.8.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/acstools")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00s4g9fksa0i0w4l4wqc775a5k1lk0r3nf7g8882bkfafqdc9ava"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; OSError: No SIMPLE card found, this file does not appear to be a
         ;; valid FITS file. If this is really a FITS file, try with
         ;; ignore_missing_simple=True
         "--deselect=acstools/tests/test_wfc_findsat_mrt.py::test_WfcWrapper")))
    (native-inputs
     (list python-ci-watson
           python-pytest
           python-pytest-astropy-header
           python-pytest-remotedata
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-pyyaml
           python-requests
           ;; [optional]
           python-dask
           python-matplotlib
           python-photutils
           python-scikit-image
           python-scipy
           python-stsci-imagestats
           python-stsci-tools))
    (home-page "https://github.com/spacetelescope/acstools")
    (synopsis "Hubble Space Telescope Advanced Camera for Surveys Tools")
    (description
     "Python Tools for HST ACS (Advanced Camera for Surveys) Data.")
    (license license:bsd-3)))

(define-public python-adari-core
  (package
    (name "python-adari-core")
    (version "4.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/adari_core/"
             "adari_core-" version ".tar.gz"))
       (sha256
        (base32 "152p32miwhpiwkd7lcdxljby20w15qf63s00brp9ilvxmy2cqdn4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Some custom ESO Python module is missing:
      ;; E   ModuleNotFoundError: No module named 'inst_reports'
      #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-fastapi
           python-matplotlib
           python-pydantic
           python-requests
           python-requests-unixsocket
           python-uvicorn))
    ;; I could not find actual homepage of the project on
    ;; <https://www.eso.org/public/about-eso/>.
    (home-page "https://arxiv.org/abs/2510.00147")
    (synopsis "Visualizing the quality of VLT data")
    (description
     "ADARI (Astronomical DAta Reporting Infrastructure) is a system designed
for creating graphical reports of astronomical data so that the quality of
these products can be assessed.  It has been designed from the ground up to be
backend-agnostic, meaning the same ADARI code can be sent to a web plotting
API, or a code-based plotting API, with no alteration.")
    (license license:bsd-3)))

(define-public python-ads
  (package
    (name "python-ads")
    (version "0.13.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/andycasey/ads/")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13rdiaifskchhs5qwfcz60h38gddbl4s5jlv4haxfxyi1wy70lan"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Assertion errors:
      ;;
      ;; You are lazy loading attributes via 'bibtex', and so are making
      ;; multiple calls to the API. This will impact your overall rate
      ;; limits. bibtex should be queried with ads.ExportQuery(); You will hit
      ;; API ratelimits very quickly otherwise.
      #~(list (string-append "--deselect=ads/tests/test_search.py"
                             "::TestArticle::test_get_field_bibtex"))))
    (native-inputs
     (list nss-certs-for-test
           python-httpretty
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-mock
           python-requests
           python-six          ;hard dependency
           python-werkzeug))
    (home-page "https://github.com/andycasey/ads/")
    (synopsis "Python client to NASA's Astrophysics Data System")
    (description
     "This package provides a Python Module to Interact with NASA's
@acronym{Astrophysics Data System, ADS}.")
    (license license:expat)))

(define-public python-aiapy
  (package
    (name "python-aiapy")
    (version "0.12.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/LM-SAL/aiapy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0q5h4rfl9l8linnxmbkj605rd4laczpdjamy1kpw7qgwc3a6aamq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 47 passed, 82 skipped, 133 warnings
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-hissw
           python-pytest
           python-pytest-astropy
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-sunpy))
    (home-page "https://aia.lmsal.com/")
    (synopsis "Library for AIA data analysis")
    (description
     "aiapy is a Python package for analyzing data from the @acronym{AIA,
Atmospheric Imaging Assembly} instrument onboard NASA's @acronym{SDO, Solar
Dynamics Observatory} spacecraft.")
    (license license:bsd-3)))

(define-public python-aplpy
  (package
    (name "python-aplpy")
    (version "2.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aplpy/aplpy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "181718r5pjzvsw66hn0aq2q1lxpj0fvcp1jyb5cqldq2yhkjk863"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--pyargs" "aplpy")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "."))
                (close port))))
          (add-after 'unpack 'set-env
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest-astropy
           python-pytest-mpl
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-pillow
           python-pyavm
           python-pyregion
           python-reproject
           python-scikit-image
           python-shapely))
    (home-page "http://aplpy.github.io")
    (synopsis "Astronomical Plotting Library in Python")
    (description
     "@acronym{APLpy, the Astronomical Plotting Library in Python} is a Python
module aimed at producing publication-quality plots of astronomical imaging
data in FITS format.  The module uses @code{matplotlib}, a powerful and
interactive plotting package.  It is capable of creating output files in
several graphical formats, including EPS, PDF, PS, PNG, and SVG.

Main features:
@itemize
@item Make plots interactively or using scripts
@item Show grayscale, colorscale, and 3-color RGB images of FITS files
@item Generate co-aligned FITS cubes to make 3-color RGB images
@item Make plots from FITS files with arbitrary WCS (e.g. position-velocity)
@item Slice multi-dimensional FITS cubes
@item Overlay any number of contour sets
@item Overlay markers with fully customizable symbols
@item Plot customizable shapes like circles, ellipses, and rectangles
@item Overlay ds9 region files
@item Overlay coordinate grids
@item Show colorbars, scalebars, and beams
@item Customize the appearance of labels and ticks
@item Hide, show, and remove different contour and marker layers
@item Pan, zoom, and save any view as a full publication-quality plot
@item Save plots as EPS, PDF, PS, PNG, and SVG
@end itemize")
    (license license:expat)))

(define-public python-asdf
  (package
    (name "python-asdf")
    (version "6.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/asdf-format/asdf")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d7pq903gkr037xv4sp2nkqqjsgs8n4v68fvw0g6pbr9h1saqrb2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "."))
                (close port)))))))
    (native-inputs
     (list python-psutil
           python-pytest
           python-pytest-remotedata
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm
           python-syrupy))
    (propagated-inputs
     (list python-asdf-standard
           python-attrs                 ;for vendorized jsonschema
           python-importlib-metadata
           python-jmespath
           python-numpy
           python-packaging
           python-pyyaml
           python-semantic-version
           ;; [optional]
           python-fsspec
           python-lz4))
    (home-page "https://github.com/asdf-format/asdf")
    (synopsis "Python tools to handle ASDF files")
    (description
     "The Advanced Scientific Data Format (ASDF) is a next-generation
interchange format for scientific data.  This package contains the Python
implementation of the ASDF Standard.")
    (license license:bsd-3)))

(define-public python-asdf-astropy
  (package
    (name "python-asdf-astropy")
    (version "0.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/asdf-astropy")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a2ly230c6rrizv78mgzfcdysn2fhp1lfcc1004igr98adabwy3l"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 4437 passed, 2 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; asdf.exceptions.AsdfConversionWarning: A node failed to
              ;; convert with: Inconsistent data column lengths
              (string-append "--deselect=asdf_astropy/converters/table/"
                             "tests/test_table.py::test_mismatched_columns"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'include-package-data
            ;; XXX: Check why resources stopped being copied with setuptools
            ;; in 0.11.0 version.
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (copy-recursively "asdf_astropy/resources"
                                (string-append (site-packages inputs outputs)
                                               "/asdf_astropy/resources"))))
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-asdf-plugin
           python-pytest-astropy
           python-pytest-xdist
           python-scipy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-coordinates-schemas
           python-asdf-standard
           python-asdf-transform-schemas
           python-astropy-minimal
           python-numpy
           python-packaging))
    (home-page "https://github.com/astropy/asdf-astropy")
    (synopsis "ASDF serialization support for astropy")
    (description
     "This package includes plugins that provide ASDF serialization support for
Astropy objects.")
    (license license:bsd-3)))

(define-public python-asdf-bootstrap
  (hidden-package
   (package/inherit python-asdf
     (name "python-asdf-bootstrap")
     (arguments
      (substitute-keyword-arguments arguments
        ((#:tests? #t #t) #f)))
     (native-inputs
      (list python-setuptools
            python-setuptools-scm))
     (propagated-inputs
      (modify-inputs propagated-inputs
        (replace "python-asdf-standard"
          python-asdf-standard-bootstrap))))))

(define-public python-asdf-compression
  (package
    (name "python-asdf-compression")
    ;; 0.1.0 (2025-11-10); to obtain compatibility with ASDF 6+.
    (properties '((commit . "44e70a01ca5ebb10648a81351b193061ed3318fc")
                  (revision . "0")))
    (version (git-version "0.1.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/asdf-format/asdf-compression")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qp1dbxw3z0anfhgajrnkr32bxn0v48k34s9fxrpdwr6nbsf599d"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-numpy
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           ;; [optional]
           python-blosc
           python-blosc2
           python-lz4
           python-zstandard))
    (home-page "https://github.com/asdf-format/asdf-compression")
    (synopsis "ASDF extension to support various compression algorithms")
    (description
     "This package includes a plugin for the Python library ASDF to add support for
reading and writing various compression algorithms including:
@url{https://www.blosc.org/python-blosc/reference.html,
Blosc},@url{https://python-lz4.readthedocs.io/en/stable/lz4.frame.html, LZ4
Frame},@url{http://facebook.github.io/zstd/, Zstandard}.")
    (license license:bsd-3)))

(define-public python-asdf-coordinates-schemas
  (package
    (name "python-asdf-coordinates-schemas")
    (version "0.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "asdf_coordinates_schemas" version))
       (sha256
        (base32 "1qilyzmb0nzpj7ss22xqwvi2dy7b706f2v4y5f7wn9rg67y75kyr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 257 passed
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count))))))
    (native-inputs
     (list python-pytest
           python-pytest-asdf-plugin
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-standard))
    (home-page "https://github.com/asdf-format/asdf-coordinates-schemas")
    (synopsis "ASDF coordinates schemas")
    (description
     "This package provides ASDF schemas for validating coordinates tags.
Users should not need to install this directly; instead, install an
implementation package such as asdf-astropy.")
    (license license:bsd-3)))

(define-public python-asdf-standard
  (package
    (name "python-asdf-standard")
    (version "1.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "asdf_standard" version))
       (sha256
        (base32 "0rjrzqrqx18k3qkkrnyif62y837lqxrl6j1lyrr9zws3s7vwlhjr"))))
    (build-system pyproject-build-system)
    ;; tests: 470 passed, 19 skipped
    (native-inputs
     (list python-asdf-bootstrap
           python-packaging
           python-pytest
           python-pytest-asdf-plugin
           python-pyyaml
           python-setuptools
           python-setuptools-scm))
    (home-page "https://asdf-standard.readthedocs.io/")
    (synopsis "ASDF standard schemas")
    (description
     "This package provides Python implementation of @acronym{ASDF, Advanced
Scientific Data Format} - a proposed next generation interchange format for
scientific data.  ASDF aims to exist in the same middle ground that made FITS
so successful, by being a hybrid text and binary format: containing human
editable metadata for interchange, and raw binary data that is fast to load
and use.  Unlike FITS, the metadata is highly structured and is designed
up-front for extensibility.")
    (license license:bsd-3)))

(define-public python-asdf-standard-bootstrap
  (hidden-package
   (package/inherit python-asdf-standard
     (name "python-asdf-standard-bootstrap")
     (arguments
      (list #:tests? #f))
     (native-inputs
      (list python-setuptools
            python-setuptools-scm)))))

(define-public python-asdf-transform-schemas
  (package
    (name "python-asdf-transform-schemas")
    (version "0.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "asdf_transform_schemas" version))
       (sha256
        (base32 "0clp3a2ldfhvsh5c7zqd7nr2bvv62a89aaf8p4a2vzgzjvhghl0g"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Check why all tests fail in this file.
      #:test-flags #~(list "--deselect=tests/test_invalid.py")))
    (native-inputs
     (list python-asdf-bootstrap
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf-standard))
    (home-page "https://github.com/asdf-format/asdf-transform-schemas")
    (synopsis "ASDF schemas for transforms")
    (description
     "This package provides ASDF schemas for validating transform tags.
Users should not need to install this directly; instead, install an
implementation package such as asdf-astropy.")
    (license license:bsd-3)))

(define-public python-asdf-transform-schemas-bootstrap
  (hidden-package
   (package/inherit python-asdf-transform-schemas
     (name "python-asdf-transform-schemas-bootstrap")
     (arguments
      (list #:tests? #f))
     (native-inputs
      (list python-setuptools
            python-setuptools-scm))
    (propagated-inputs
     (list python-asdf-standard-bootstrap)))))

(define-public python-asdf-wcs-schemas
  (package
    (name "python-asdf-wcs-schemas")
    (version "0.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "asdf_wcs_schemas" version))
       (sha256
        (base32 "1dar2pzf2plwyl1rbmnv8fqvx1ljgpf3z39d4ybmn690djjdsyxg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "tests")))
    (native-inputs
     (list python-asdf
           python-pytest
           python-pytest-openfiles
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf-coordinates-schemas
           python-asdf-standard
           python-asdf-transform-schemas))
    (home-page "https://github.com/asdf-format/asdf-wcs-schemas")
    (synopsis "ASDF WCS Schemas")
    (description
     "This package provides ASDF schemas for validating World Coordinate
System (WCS) tags.  Users should not need to install this directly; instead,
install an implementation package such as gwcs.")
    (license license:bsd-3)))

(define-public python-asdf-zarr
  (package
    (name "python-asdf-zarr")
    ;; 0.0.4 (2024-06-28); to support latest Zarr.
    (properties '((commit . "06a7b4baf6d98c95dc03bb76de671e614f771a4f")
                  (revision . "1")))
    (version (git-version "0.0.4"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/asdf-format/asdf-zarr")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11gj9d3lhv3a3ygfpyiddrfqridg6f363s9mjdl8ygji08lz5mrb"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-fsspec
           python-zarr))
    (home-page "https://github.com/asdf-format/asdf-zarr")
    (synopsis "Asdf extension to support Zarr arrays")
    (description
     "This package includes an extension for the Python library asdf to add
support for reading and writing chunked
@url{https://zarr.readthedocs.io/en/stable/,Zarr} arrays, a file storage
format for chunked, compressed, N-dimensional arrays based on an open-source
specification.")
    (license license:bsd-3)))

(define-public python-astlib
  (package
    (name "python-astlib")
    (version "0.13.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astlib" version))
       (sha256
        (base32 "0kaqb6k5rsgggg8k00x30s8055l2w6f70bsqpqv82lgnrdwgkx7j"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://astlib.readthedocs.io")
    (synopsis "Plots with World Coordinate System information")
    (description
     "This package provides a set of Python modules for producing simple plots,
statistics, common calculations, coordinate conversions, and manipulating FITS
images with World Coordinate System (WCS) information.")
    (license license:lgpl2.1)))

(define-public python-astral
  (package
    (name "python-astral")
    (version "3.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astral" version))
       (sha256
        (base32 "121xag65rmv6pszbi3d206yz3jfwmpkf0jxjrxrd2scy5r0knz4v"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: Disable tests which require newer version of python-pytz.
      ;; No time zone found with key Pacific/Auckland
      #~(list "-k" (string-append
                    "not test_TimezoneLookup"
                    " and not test_Sun"
                    " and not test_Dawn"
                    " and not test_Sunrise"
                    " and not test_SolarNoon"
                    " and not test_Dusk"
                    " and not test_Sunset"
                    " and not test_SolarElevation"
                    " and not test_SolarAzimuth"
                    " and not test_TimeAtAltitude"
                    " and not test_MoonNoDate"
                    " and not test_lookup"
                    " and not test_tzinfo"
                    " and not test_australia"
                    " and not test_adak"
                    " and not test_australia"
                    " and not test_Elevation_NonNaive"
                    " and not test_Wellington"
                    " and not test_Sun_Local_tzinfo"
                    " and not test_Sun_Local_str"
                    " and not test_SolarZenith_London"
                    " and not test_SolarZenith_Riyadh"
                    " and not test_moonrise_utc"
                    " and not test_moonrise_wellington"
                    " and not test_moonset_wellington"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'prepare-test-environment
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-freezegun
           python-poetry-core
           python-pytest
           python-setuptools-scm))
    (propagated-inputs
     (list python-pytest python-pytz))
    (home-page "https://github.com/sffjunkie/astral")
    (synopsis "Calculations for the position of the sun and moon")
    (description "Astral is a Python module that calculates times for various
positions of the sun: dawn, sunrise, solar noon, sunset, dusk, solar
elevation, solar azimuth, rahukaalam, and the phases of the moon.")
    (license license:asl2.0)))

(define-public python-astroalign
  (package
    (name "python-astroalign")
    (version "2.6.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/quatrope/astroalign")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jcnv0gll0p7aqykmn9qffyzfq4gm3py5g20v6xxwf91vr85xrl3"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-astropy-minimal
           python-ccdproc
           python-pillow
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-numpy
           python-scikit-image
           python-scipy
           python-sep))
    (home-page "https://astroalign.readthedocs.io/")
    (synopsis "Astrometric Alignment of Images")
    (description
     "ASTROALIGN is a python module that will try to align two stellar
astronomical images, especially when there is no WCS information available.")
    (license license:expat)))

(define-public python-astrocut
  (package
    (name "python-astrocut")
    (version "1.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astrocut" version))
       (sha256
        (base32 "1v8z1svw90yq3zxaljfspv62y76x3ffjv50fpbyz643m88c78ahr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 168 passed, 1 skipped, 39 deselected
      #:test-flags
      #~(list "--deselect=docs/astrocut/index.rst::index.rst"
              #$@(map (lambda (ls)
                        (string-append "--deselect="
                                       "astrocut/tests/"
                                       (string-join ls "::")))
                      ;; botocore.exceptions.EndpointConnectionError: Could
                      ;; not connect to the endpoint URL:
                      ;; "https://stpubdata.s3.amazonaws.com/<...>"
                      '(("test_cube_cut.py" "test_s3_cube_cut")
                        ("test_cube_cut.py" "test_multithreading")
                        ("test_cutouts.py" "test_fits_cut")
                        ("test_fits_cutout.py" "test_fits_cutout_cloud")
                        ("test_tess_cube_cutout.py"
                         "test_tess_cube_cutout_s3")
                        ("test_tess_cube_cutout.py"
                         "test_tess_cube_cutout_threads")
                        ("test_tess_footprint_cutout.py"
                         "test_cube_cut_from_footprint")
                        ("test_tess_footprint_cutout.py"
                         "test_get_tess_sectors")
                        ("test_tess_footprint_cutout.py"
                         "test_get_tess_sectors_invalid_coordinates")
                        ("test_tess_footprint_cutout.py"
                         "test_get_tess_sectors_no_matches")
                        ("test_tess_footprint_cutout.py"
                         "test_ra_dec_crossmatch_point")
                        ("test_tess_footprint_cutout.py"
                         "test_ra_dec_crossmatch_poly")
                        ("test_tess_footprint_cutout.py"
                         "test_tess_footprint_cutout")
                        ("test_tess_footprint_cutout.py"
                         "test_tess_footprint_cutout_all_sequences")
                        ("test_tess_footprint_cutout.py"
                         "test_tess_footprint_cutout_invalid_sequence")
                        ("test_tess_footprint_cutout.py"
                         "test_tess_footprint_cutout_multi_sequence")
                        ("test_tess_footprint_cutout.py"
                         "test_tess_footprint_cutout_outside_coords")
                        ("test_tess_footprint_cutout.py"
                         "test_tess_footprint_cutout_write_as_tpf")
                        ;; assert (np.int64(16) - np.int64(12)) == 5
                        ("test_utils.py" "test_get_cutout_limits")
                        ;; assert np.False_ where np.False_ = <built-in
                        ;; method all of numpy.ndarray object at
                        ;; 0x7fff553cde90>()
                        ("test_utils.py" "test_get_cutout_wcs"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-astroquery
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-cachetools
           python-fsspec
           python-gwcs
           python-pillow
           python-requests
           python-s3fs
           python-s3path
           python-scipy
           python-spherical-geometry
           ;; [optional]
           python-stdatamodels))
    (home-page "https://astrocut.readthedocs.io")
    (synopsis "Cutout tools for astronomical images")
    (description
     "Astrocut provides tools for making cutouts from sets of astronomical
images with shared footprints.  It is under active development.

Three main areas of functionality are included:
@itemize
@item solving the specific problem of creating image cutouts from sectors of
@acronym{Transiting Exoplanet Survey Satellite, TESS} full-frame images
@item general fits file cutouts including from single images and sets of
images with the shared WCS/pixel scale
@item cutout post-processing functionality, including centering cutouts along
a path (for moving targets) and combining cutouts
@end itemize")
    (license license:bsd-3)))

(define-public python-astrodata
  (package
    (name "python-astrodata")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/GeminiDRSoftware/astrodata")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bcs283v8fgz4a175pdgiiin8sx4vcbviarsqzwzzhamsha6azwh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 985 passed, 6 skipped, 61 deselected
      #:test-flags
      ;; Tests depend on unpackaged DRAGON's module "gemini_instruments".
      #~(list "--ignore=tests/integration/"
              ;; Access to https://archive.gemini.edu/file is required to
              ;; download test data.
              "--deselect=tests/unit/test_provenance.py::test_convert_provhistory"
              #$@(map (lambda (test) (string-append "--deselect="
                                                    "tests/unit/"
                                                    "test_fits.py::"
                                                    test))
                      (list "test_attributes"
                            "test_can_add_and_del_extension"
                            "test_copy"
                            "test_crop"
                            "test_crop_ext"
                            "test_do_arith_and_retain_features"
                            "test_extver3"
                            "test_from_hdulist"
                            "test_header"
                            "test_header_collection"
                            "test_paths"
                            "test_phu"
                            "test_read_no_extensions"
                            "test_set_a_keyword_on_phu_deprecated"
                            "test_slice"
                            "test_slice_data"
                            "test_slice_multiple"
                            "test_slice_single_element"))
              #$@(map (lambda (test) (string-append "--deselect="
                                                    "tests/unit/"
                                                    "test_object_construction.py::"
                                                    test))
                      (list "test_append_array_to_extension_with_arbitrary_name"
                            "test_append_array_to_extension_with_name_sci"
                            "test_append_array_to_root_no_name"
                            "test_append_array_to_root_with_arbitrary_name"
                            "test_append_array_to_root_with_name_sci"
                            "test_append_dq_var"
                            "test_append_nddata_to_root_no_name"
                            "test_append_nddata_to_root_with_arbitrary_name"
                            "test_append_non_single_slice"
                            "test_append_single_slice"
                            "test_append_slice_to_extension"
                            "test_append_whole_instance"
                            "test_can_read_data"
                            "test_delete_arbitrary_attribute_from_ad"
                            "test_delete_named_associated_extension"))
              #$@(map (lambda (test) (string-append "--deselect="
                                                    "tests/unit/"
                                                    "test_testing.py::"
                                                    test))
                      (list "test_ADCompare_header_matching"
                            "test_ADCompare_header_matching_flip"
                            "test_ADCompare_init"
                            "test_ADCompare_missing_refcat"
                            "test_ADCompare_numext"
                            "test_ADCompare_run_comparison"
                            "test_ADCompare_wcs"
                            "test_ad_compare"
                            "test_download_file_path_subpath"
                            "test_download_from_archive"
                            "test_download_from_archive_None_sub_path"
                            "test_download_memory_leaks"
                            "test_warning_if_no_cache_path"))
              #$@(map (lambda (test) (string-append "--deselect="
                                                    "tests/unit/"
                                                    "test_wcs.py::"
                                                    test))
                      (list "test_gwcs_creation"
                            "test_loglinear_axis"
                            "test_reading_and_writing_sliced_image"
                            "test_remove_unused_world_axis"))
              "-k" "not test_script_executes[script0-]")))
    (native-inputs
     (list python-docutils
           python-poetry-core
           python-poetry-dynamic-versioning
           python-objgraph
           python-pytest
           python-pytest-doctestplus
           python-tomli))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-gwcs
           python-jsonschema
           python-numpy))
    (home-page "https://github.com/GeminiDRSoftware/astrodata")
    (synopsis "Managing astronomical data through a uniform interface")
    (description
     "@code{astrodata} is a package for managing astronomical data through a
uniform interface.  It is designed to be used with the
@url{https://www.astropy.org/, Astropy package}.  @code{astrodata} was created
for use as part of the @url{https://github.com/GeminiDRSoftware/DRAGONS,
DRAGONS} data reduction pipeline, but it is now implemented to be useful for
any astronomical data reduction or analysis project.

Unlike managing files using the @code{astropy.io.fits} package alone,
@code{astrodata} is designed to be extendible to any data format, and to
parse, respond to, and store metadata in a consistent, intentional way.  This
makes it especially useful for managing data from multiple instruments,
telescopes, and data generation utilities.")
    (license license:bsd-3)))

(define-public python-astrodendro
  (package
    (name "python-astrodendro")
    (version "0.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astrodendro" version))
       (sha256
        (base32 "0pav2rq5q0wyr38g6z8ai4z2iqqc9x04iwll158yvkvgnv352m0i"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-matplotlib
           python-numpy))
    (home-page "https://dendrograms.readthedocs.io/")
    (synopsis "Astronomical dendrograms computation")
    (description
     "This package provides an way to compute dendrograms of observed or
simulated Astronomical data in Python.")
    (license license:expat)))

(define-public python-astromartini
  (package
    (name "python-astromartini")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/kyleaoman/martini")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d3dqvfplhk9jbsczw3871qzds28hfld37a9nhpa8wcibwz41c0d"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Tests are not thread save, see
      ;; <https://github.com/kyleaoman/martini/issues/98>.
      ;;
      ;; tests: 2786 passed, 6 skipped, 4 xfailed
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; If the secret isn't available (e.g. github workflow on fork)
              ;; then skip: see
              ;; <tests/test_sources.py::TestTNGSource::test_tng_notebook>.
              (setenv "TNG_API_KEY" ""))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-scipy
           python-tqdm
           ;; [optional]
           python-eaglesqltools
           ;; python-g3read                         ;not packaged yet in Guix
           python-gizmo-analysis
           python-h5py
           python-halo-analysis
           python-hdecompose
           python-matplotlib
           python-numba
           python-pyread-eagle
           python-requests
           python-swiftgalaxy
           python-utilities-awetzel))
    (home-page "https://github.com/kyleaoman/martini")
    (synopsis "Synthetic datacube creation from simulations")
    (description
     "MARTINI is a modular package for the creation of synthetic resolved HI
line observations (data cubes) of smoothed-particle hydrodynamics simulations
of galaxies.  The various aspects of the mock-observing process are divided
logically into sub-modules handling the data cube, source, beam,
noise,spectral model and SPH kernel.  MARTINI is object-oriented: each
sub-module provides a class (or classes) which can be configured as desired.
For most sub-modules, base classes are provided to allow for straightforward
customization.  Instances of each sub-module class are given as parameters to
the Martini class; a mock observation is then constructed by calling a handful
of functions to execute the desired steps in the mock-observing process.")
    (license license:gpl3)))

(define-public python-astroml
  (package
    (name "python-astroml")
    (version "1.0.2.post1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "astroML" version))
              (sha256
               (base32
                "14g2mcd5qdr3nn7icvjs84bjvx17l9glx81sbbna6v53i1x8l625"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 196 passed, 4 skipped, 3 deselected, 29 warnings
      #:test-flags
      '(list "--ignore-glob=examples/*"
        ;; Disable tests which are not compatible with Astropy 6.0.0, see
        ;; <https://github.com/astroML/astroML/issues/273>.
        "--ignore=astroML/density_estimation/tests/test_bayesian_blocks.py"
        "--ignore=astroML/density_estimation/tests/test_bayesian_blocks.py"
        "--ignore=astroML/density_estimation/tests/test_hist_binwidth.py"
        "--ignore=astroML/density_estimation/tests/test_hist_binwidth.py"
        ;; Disable tests with NumPy, see
        ;; <https://github.com/astroML/astroML/issues/281>.
        "--ignore=astroML/tests/test_resample.py"
        "-k" (string-append "not astroML.density_estimation.empirical.EmpiricalDistribution"
                            " and not astroML.utils.utils.log_multivariate_gaussian"
                            " and not test_generate_RW"))
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'patch-build-system
           (lambda _
             (substitute* "setup.cfg"
               ;; Do not error out on deprecations
               (("	error::DeprecationWarning.*") "")
               ;; Do not test examples
               (("testspaths = astroML doc examples")
                "testspaths = astroML"))))
         (add-after 'unpack 'matplotlib-compatibility
           (lambda _
             (substitute* "astroML/plotting/tools.py"
               (("^( *)ax.(lines|patches|tables|artists|images).clear.*" _ indent type)
                (string-append indent "for art in ax." type ":\n"
                               indent "  art.remove()\n")))))
         ;; See commit e1c779de1f0ce4cb499dbda6c23d14f76b98e430
         (add-after 'unpack 'scipy-compatibility
           (lambda _
             (substitute* "astroML/dimensionality/iterative_pca.py"
               (("sym_pos=True") "assume_a=\"pos\""))))
         (add-before 'check 'pre-check
           ;; Some tests need this
           (lambda _
             (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-pytest-astropy-header
           python-pytest-doctestplus
           python-pytest-remotedata
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scikit-learn
           python-scipy))
    (home-page "https://astroml.org")
    (synopsis "Tools for machine learning and data mining in astronomy")
    (description "This package provides tools for machine learning and data
mining in astronomy.")
    (license license:bsd-2)))

(define-public python-astronify
  (package
    (name "python-astronify")
    (version "0.11")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astronify" version))
       (sha256
        (base32 "1nl8rbpg6b9v3mny90spv7g9aqx2lfnnrmxv0nm3d458mgikgagc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          ;; TODO: Report upstream: ModuleNotFoundError: No module named
          ;; 'packagename'.
          (add-after 'unpack 'fix-setup.cfg
            (lambda _
              (substitute* "setup.cfg"
                (("astropy-package-template-example.*") "")))))))
    (native-inputs
     (list python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-notebook
           python-pyo
           python-requests
           python-scipy))
    (home-page "https://github.com/spacetelescope/astronify")
    (synopsis "Sonification of astronomical data")
    (description
     "Astronify is a Python package for sonifying astronomical data - turning
telescope observations into sound.")
    (license license:bsd-3)))

(define-public python-astroplan
  (package
    (name "python-astroplan")
    (version "0.10.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astroplan" version))
       (sha256
        (base32 "0nb97fz0mlypdlvs09wyh0z7mxw0d6aqqkd9yfzhlqz1fwrprn9r"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 44 passed, 31 deselected, 135 warnings
      #:test-flags
      #~(list "--ignore=doc/"
              "--ignore=astroplan/constraints.py"
              "--ignore=astroplan/target.py"
              ;; Network access is required to download test data.
              "--ignore=astroplan/tests/test_scheduling.py"
              "--deselect=astroplan/plots/tests/test_sky.py::test_timezone"
              "-k" (string-join
                    (list "not test_at_night_basic"
                          "test_FixedTarget_from_name"
                          "test_altitude_constraint"
                          "test_caches_shapes"
                          "test_compare_airmass_constraint_and_observer"
                          "test_compare_altitude_constraint_and_observer"
                          "test_docs_example"
                          "test_eclipses"
                          "test_eq_observer"
                          "test_event_observable"
                          "test_galactic_plane_separation"
                          "test_get_skycoord"
                          "test_hash_observer"
                          "test_is_night"
                          "test_local_time_constraint_hawaii_tz"
                          "test_local_time_constraint_utc"
                          "test_moon_illumination"
                          "test_moon_separation"
                          "test_observability_table"
                          "test_observer_lon_lat_el"
                          "test_regression_airmass_141"
                          "test_regression_shapes"
                          "test_sun_separation"
                          "test_tonight")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-ephem
           python-pytest-astropy
           python-pytest-mpl
           python-setuptools
           python-setuptools-scm
           tzdata-for-tests))
    (propagated-inputs
     (list python-astropy
           python-astroquery
           python-matplotlib
           python-numpy
           python-pytz))
    (home-page "https://github.com/astropy/astroplan")
    (synopsis "Observation planning package for astronomers")
    (description
     "This package provides a flexible toolbox for observation planning and
scheduling.  When complete, the goal is to be easy for Python beginners and new
observers to to pick up, but powerful enough for observatories preparing nightly
and long-term schedules.

Features:
@itemize
@item calculate rise/set/meridian transit times, alt/az positions for targets at
observatories anywhere on Earth
@item built-in plotting convenience functions for standard observation planning
plots (airmass, parallactic angle, sky maps)
@item determining observability of sets of targets given an arbitrary set of
constraints (i.e., altitude, airmass, moon separation/illumination, etc.)
@end itemize")
      (license license:bsd-3)))

(define-public python-astropy
  (package
    (name "python-astropy")
    (version "8.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astropy" version))
       (sha256
        (base32 "1nji4flblxsq9mgiahx3r3wyfkdr5nir2iqab76r98hzp7ak3jj5"))
       (modules '((guix build utils)))
       (patches
        ;; Do not download updated iers data on the fly.  Refresh the
        ;; python-astropy-iers-data package instead.
        ;; That is, the python-astropy-iers-data package contains tables with
        ;; an expiration date, for example with leap second information.
        ;; The astropy.time package will try to download updated data
        ;; once the current date is within 5 months of the expiration date.
        ;; For reproducibility reasons it is more idiomatic to disable the
        ;; downloading and instead regularly update python-astropy-iers-data.
        ;; In particular some tests python-astropy and some dependent packages
        ;; will fail 5 months 'into the future' because they will trigger this
        ;; downloading of data.  This patch ensures that these packages can
        ;; still be build with guix time-machine.
        ;; E.g., this command, using a commit before this patch, will fail:
        ;; guix time-machine --commit=86813d5779253bb50002d79ab791eeda5a8b4729
        ;;   -- build python-astropy
        (search-patches "python-astropy-dont-download-iers-data.patch"))
       (snippet
        '(begin
           ;; Remove Python bundles.
           (with-directory-excursion "astropy/extern"
             (for-each delete-file-recursively '("ply" "configobj")))
           ;; Remove cextern bundles. Check bundled versions against available
           ;; in Guix in the future update of astropy.
           ;; Linking against an external cfitsio version has been removed,
           ;; see: <https://github.com/astropy/astropy/pull/14311>.
           (with-directory-excursion "cextern"
             (for-each delete-file-recursively '("expat" "wcslib")))))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 32008 passed, 355 skipped, 261 xfailed
      #:test-flags
      #~(list "--pyargs" "astropy"
              ;; XXX: Tests are not thread save when they are more than 8.
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "-k" (string-join
                    ;; subprocess.CalledProcessError <...> returned non-zero
                    ;; exit status 1.
                    ;; See: <https://github.com/astropy/astropy/issues/17775>.
                    (list "not test_imports[tests.bench]"
                          "test_imports[tests.hazmat.backends]"
                          "test_imports[tests.hazmat.primitives.decrepit]"
                          "test_imports[tests.hazmat.primitives.twofactor]"
                          "test_imports[tests.hazmat.primitives]"
                          "test_imports[tests.hazmat]"
                          "test_imports[tests.wycheproof]"
                          "test_imports[tests.x509.verification]"
                          "test_imports[tests.x509]")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'install-coordinates/sites.json
            (lambda _
              (copy-file
               (string-append #$(this-package-native-input
                                 "specification-astropy-data")
                              "/share/coordinates/sites.json")
               "astropy/coordinates/data/sites.json")))
          (add-after 'unpack 'preparations
            (lambda _
              ;; Use our own libraries in place of bundles.
              (setenv "ASTROPY_USE_SYSTEM_ALL" "1")
              ;; Relax xfail tests.
              (substitute* "pyproject.toml"
                (("xfail_strict = true") "xfail_strict = false"))
              ;; Replace reference to external ply.
              (substitute* (find-files "." "\\.py$")
                (("astropy.extern.ply") "ply"))
              ;; Replace reference to external configobj.
              (substitute* "astropy/config/configuration.py"
                (("from astropy.extern.configobj ") ""))))
          (add-before 'check 'pre-check
            (lambda _
              (delete-file-recursively "astropy")
              (setenv "HOME" "/tmp")
              (setenv "OMP_NUM_THREADS" "1"))))))
    (native-inputs
     (list nss-certs-for-test
           pkg-config
           python-array-api-strict
           python-cython
           python-extension-helpers
           python-objgraph
           python-pytest
           python-pytest-astropy
           python-pytest-astropy-header
           python-pytest-doctestplus
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm
           python-sgp4
           python-skyfield
           python-threadpoolctl
           specification-astropy-data))
    (inputs
     (list expat
           ;; XXX: One test fails with WCSLIB@8.8: ValueError: ERROR 5 in
           ;; wcsset() at line 2895 of file wcs.c.
           wcslib-8.6))
    (propagated-inputs
     (list python-astropy-iers-data-primary
           python-configobj      ;to replace custom module
           python-numpy
           python-packaging
           python-ply            ;to replace custom module
           python-pyerfa
           python-pyyaml
           ;; [optional]
           python-asdf-astropy
           python-beautifulsoup4
           python-bleach
           python-bottleneck
           python-certifi
           python-dask
           python-fsspec
           python-h5py
           python-html5lib
           ;; python-ipydatagrid   ;not packaged yet in Guix
           python-ipykernel
           python-ipython
           python-ipywidgets
           python-jplephem
           python-jupyter-core
           python-matplotlib
           python-mpmath
           python-narwhals
           python-pandas
           python-pyarrow
           python-pytz
           python-s3fs
           python-scipy
           python-sortedcontainers
           python-uncompresspy))
    (home-page "https://www.astropy.org/")
    (synopsis "Core package for Astronomy in Python")
    (description
     "Astropy is a single core package for Astronomy in Python.  It contains
much of the core functionality and some common tools needed for performing
astronomy and astrophysics.")
    (license license:bsd-3)))

(define-public python-astropy-7
  ;; tests: 31488 passed, 371 skipped, 262 xfailed
  (package
    (inherit python-astropy)
    (name "python-astropy")
    (version "7.2.2")
    (source
     (origin
       (inherit (package-source python-astropy))
       (method url-fetch)
       (uri (pypi-uri "astropy" version))
       (sha256
        (base32 "1kamyh9xndli5a2ia8af83dbcqam6h0rqfv0jh2k78bgccjn13fl"))))
    (arguments
     (substitute-keyword-arguments arguments
       ((#:test-flags test-flags #~(list))
        #~(list "--pyargs" "astropy"
                "--numprocesses" (number->string (min 8 (parallel-job-count)))
                ;; AssertionError: assert dtype('O') == 'U3'
                (string-append "--deselect=io/misc/tests/test_parquet.py"
                               "::test_parquet_read_pandas")
                "-k" (string-join
                      (list "not test_imports[tests.bench]"
                            "test_imports[tests.hazmat.backends]"
                            "test_imports[tests.hazmat.primitives.decrepit]"
                            "test_imports[tests.hazmat.primitives.twofactor]"
                            "test_imports[tests.hazmat.primitives]"
                            "test_imports[tests.hazmat]"
                            "test_imports[tests.wycheproof]"
                            "test_imports[tests.x509.verification]"
                            "test_imports[tests.x509]")
                      " and not ")))))))

(define-public python-astropy-healpix
  (package
    (name "python-astropy-healpix")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/astropy-healpix")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qjjy21bypld50xvvhx1ms5kxssqp3j52wb4l8n3cj5shpzfp203"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "astropy_healpix")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "astropy_healpix"))))))
    (native-inputs
     (list python-extension-helpers
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/astropy/astropy-healpix")
    (synopsis "HEALPix for Astropy")
    (description "This package provides HEALPix to the Astropy project.")
    (license license:bsd-3)))

(define-public python-astropy-iers-data-primary
  ;; XXX: See: <https://codeberg.org/guix/guix/pulls/10344>.
  (hidden-package
   (package
     (name "python-astropy-iers-data-primary")
     (version "0.2026.7.6.1.1.20")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/astropy/astropy-iers-data")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "0apwrw8r5bvhmih11ffa8ja6adi66fvjfi9k0w8ilhv2f88b970g"))))
     (build-system pyproject-build-system)
     (native-inputs
      (list python-hatch-vcs
            python-hatchling
            python-pytest))
     (home-page "https://docs.astropy.org/en/latest/utils/iers.html")
     (synopsis "IERS Earth Rotation and Leap Second tables for Astropy core")
     (description
      "The @code{iers} package provides access to the tables provided by the
@acronym{International Earth Rotation and Reference Systems, IERS} service, in
particular the
@url{https://www.iers.org/IERS/EN/DataProducts/EarthOrientationData/eop.html,
Earth Orientation data} allowing interpolation of published UT1-UTC and polar
motion values for given times.  The UT1-UTC values are used in
@url{https://docs.astropy.org/en/latest/time/index.html#astropy-time, Time and
Dates (astropy.time)} to provide UT1 values, and the polar motions are used in
@code{astropy.coordinates} to determine Earth orientation for
celestial-to-terrestrial coordinate transformations.")
     (license license:bsd-3))))

(define-public python-astropy-iers-data
  ;; astropy-iers-data is updated quite often, refresh the main package with
  ;; Astropy or during planed refresh cycle. The latest version is safe to be
  ;; installed to user's profile, and it should come togather with
  ;; python-astropy.
  (package
    (inherit python-astropy-iers-data-primary)
    (name "python-astropy-iers-data")
    (version "0.2026.11.16.0.37.44")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/astropy-iers-data")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "161f9svk4sdy8jppfcmmm0i8aagp995lkhij2xzap56mrx7cryva"))))
    (properties
     (alist-delete 'hidden?
                   (package-properties python-astropy-iers-data-primary)))))

;; XXX: Deprecated on <2026-08-06>.
(define-public python-astropy-iers-data-next python-astropy-iers-data)

;; A bare minimal package, mainly to use in tests and reduce closure
;; size. Tests are left out in the main package to slim down native-inputs.
(define-public python-astropy-minimal
  (package/inherit python-astropy
    (name "python-astropy-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list nss-certs-for-test
           pkg-config
           python-cython
           python-extension-helpers
           python-setuptools-scm
           specification-astropy-data))
    (propagated-inputs
     (list python-astropy-iers-data-primary
           python-configobj      ;to replace custom module
           python-numpy
           python-packaging
           python-ply            ;to replace custom module
           python-pyerfa
           python-pyyaml))))

(define-public python-astropydantic
  (package
    (name "python-astropydantic")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/JBorrow/astropydantic")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17h7p225szdd33654kzijqg506ym9q9y86bs4pfkiacdir4f1s4g"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-fastapi
           python-httpx
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-pydantic))
    (home-page "https://github.com/JBorrow/astropydantic")
    (synopsis "Integrates Astropy's numerical types with Pydantic")
    (description
     "This package provides @code{pydantic} typing support for @code{astropy}
unit types.  Can be used to de(serialize) astropy quantities and units.

Types:
@itemize
@item @code{AstroPydanticUnit}: an overlay for @code{astropy.units.UnitBase}
(all unit types).
@item @code{AstroPydanticQuantity}: an overlay for
@code{astropy.units.Quantity}, including array types.
@item @code{AstroPydanticTime}: an overlay for @code{astropy.time.Time}.
@item @code{AstroPydanticICRS}: an overlay for @code{astropy.coordinates.ICRS}
and @code{astropy.coordinates.SkyCoord}.
@end itemize")
    (license license:expat)))

(define-public python-astroquery
  (package
    (name "python-astroquery")
    (version "0.4.11")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astroquery" version))
       (sha256
        (base32 "0crb0h39bs389y8x3vbl6kczbqwklnn9pkfmfgkhgyn7vndm4dsm"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Tests are not thread save, see:
      ;; <https://github.com/astropy/astroquery/issues/2968>.
      ;;
      ;; tests: 1833 passed, 11 skipped, 2047 deselected, 2 xfailed
      #:test-flags
      #~(list "--pyargs" "astroquery"
              "-k" (string-join
                    ;; E fixture 'tmp_cwd' not found
                    (list "not test_download_cache"
                          "test_download_local"
                          "test_download_table"
                          "test_read_uncompressed")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp")
              (delete-file-recursively "astroquery"))))))
    (native-inputs
     (list nss-certs-for-test
           python-matplotlib
           python-pytest-astropy
           python-pytest-dependency
           python-pytest-doctestplus
           python-pytest-rerunfailures
           python-pytest-timeout
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-beautifulsoup4
           python-html5lib
           python-keyring
           python-numpy
           python-pyvo
           python-requests
           ;; [optional]
           python-astropy-healpix
           python-boto3
           python-mocpy
           python-regions))
    (home-page "https://astroquery.readthedocs.io/en/latest/index.html")
    (synopsis "Access online astronomical data resources")
    (description
     "Astroquery is a package that contains a collection of tools to access
online Astronomical data.  Each web service has its own sub-package.")
    (license license:bsd-3)))

(define-public python-astroscrappy
  (package
    (name "python-astroscrappy")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "astroscrappy" version))
       (sha256
        (base32 "1jpj7df26w31brbkhc1xrqaz2ayz9w3s88ia5vq86als7sfhfs5q"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? test-flags #:allow-other-keys)
              (with-directory-excursion #$output
                (apply invoke "pytest" "-vv" test-flags))))
          (add-before 'check 'post-check
            (lambda _
              (for-each delete-file-recursively
                        (find-files #$output "__pycache__" #:directories? #t)))))))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-pytest-astropy
           python-scipy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/astropy/astroscrappy")
    (synopsis "Speedy Cosmic Ray Annihilation Package in Python")
    (description
     "Astro-SCRAPPY is designed to detect cosmic rays in images (numpy
arrays), based on Pieter van Dokkum's L.A.Cosmic algorithm.  Much of this was
originally adapted from cosmics.py written by Malte Tewes.  This is designed to
be as fast as possible so some of the readability has been sacrificed,
specifically in the C code.")
    (license license:bsd-3)))

(define-public python-baseband
  (package
    (name "python-baseband")
    (version "4.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "baseband" version))
       (sha256
        (base32 "1yzgzdf8ri4blcpmnz5f3dv6in076vgbhbcqp37kjidlp4f4w05r"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; FIXME: Tests are broken during collection phase, see
      ;; <https://github.com/mhvk/baseband/issues/539>.
      #:tests? #f))
    (native-inputs
     (list python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-astropy))
    (home-page "https://github.com/mhvk/baseband")
    (synopsis "Radio baseband I/O")
    (description
     "Baseband is a package for reading and writing @acronym{VLBI,
Very-long-baseline interferometry} and other radio baseband files, with the
aim of simplifying and streamlining data conversion and standardization.")
    (license license:gpl3+)))

(define-public python-bayesicfitting
  (package
    (name "python-bayesicfitting")
    (version "3.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dokester/BayesicFitting")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09yfyvpg6v5lnlw0yiia00vwfxmbxwa3c1a2b7viva548gmhkh8w"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: To run full tests suite is quite expansive, select the one which
      ;; is mentioned in <BayesicFitting/test/testall.csh>.
      #:test-flags #~(list "-m" "unittest"
                           "discover"
                           "-p" "TestUserModel.py"
                           "--top-level-directory" ".")
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? test-flags #:allow-other-keys)
              (when tests?
                (with-directory-excursion "BayesicFitting/test"
                  (apply invoke "python" test-flags))))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://dokester.github.io/BayesicFitting/")
    (synopsis "Astronimical Bayesian fitting")
    (description
     "@code{BayesicFitting} is a package for model fitting and Bayesian
evidence calculation, it is a Python version of the the fitter classes in
@acronym{HCSS, Herschel Common Science System}.  HCSS was the all encompassing
software system for the operations and analysis of the ESA satellite Herschel.")
    (license license:gpl3+)))

(define-public python-bdsf
  (package
    (name "python-bdsf")
    (version "1.14.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lofar-astron/PyBDSF")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mdaicv5sxwdpi6z4c0x8wb3h1rcwjffd1w3izx4lvkjb00a5a0k"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             (substitute* "pyproject.toml"
               ;; This looks like not required, as the project was last time
               ;; updated in 2015,
               ;; <https://github.com/chrippa/backports.shutil_get_terminal_size>:
               ;; "A backport of the get_terminal_size function from Python
               ;; 3.3's shutil."
               ((".*backports.shutil_get_terminal_size.*") ""))))
          (replace 'check
            (lambda* (#:key tests? test-flags #:allow-other-keys)
              (when tests?
                (with-directory-excursion "test"
                  (invoke "python" "tbdsf_process_image.py"))))))))
    (native-inputs
     (list boost-with-numpy
           cmake-minimal
           gfortran
           python-meson
           python-pytest
           python-scikit-build
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-scipy))
    (home-page "https://github.com/lofar-astron/PyBDSF")
    (synopsis "Blob Detector and Source Finder")
    (description
     "PyBDSF (the Python Blob Detection and Source Finder) is a tool designed
to decompose radio interferometry images into sources and make available their
properties for further use.  PyBDSF can decompose an image into a set of
Gaussians, shapelets, or wavelets as well as calculate spectral indices and
polarization properties of sources and measure the psf variation across an
image.  PyBDSF uses an interactive environment based on CASA that will be
familiar to most radio astronomers.  Additionally, PyBDSF may also be used in
Python scripts.")
    (license license:gpl3 )))

(define-public python-calcos
  (package
    (name "python-calcos")
    (version "3.6.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "calcos" version))
       (sha256
        (base32 "0f0idd6kdkzyq99zs3202d0nm2fjcdyjnk6wd1zy0w86vc8vmsx8"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-ci-watson
           python-numpy
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-scipy))
    (home-page "https://hst-docs.stsci.edu/cosdhb/chapter-3-cos-calibration")
    (synopsis "Calibration software for Cosmic Origins Spectrograph")
    (description
     "This packages provides a calibration software for @acronym{COS, Cosmic
Origins Spectrograph}.")
    (license license:bsd-3)))

(define-public python-camb
  (package
    (name "python-camb")
    (version "2.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cmbant/CAMB")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1nish5xdpl8lrs6x5613plf4j84ya1q3q8wjd65dg2f8gnbxw5cl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'unittest
      #:test-flags #~(list "camb.tests.camb_test")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'disable-native-optimizations
            (lambda _
              ;; Prevent compilation with -march=native, breaking
              ;; reproducibility and compatability
              (setenv "NONNATIVE" "1")))
          ;; XXX: It may be set via FORUTILSPATH environment variable but
          ;; build fails with error:
          ;; mkdir: cannot create directory ‘Releaselib’: Read-only file system
          (add-after 'unpack 'copy-forutils
            (lambda _
              ;; It's a git submodule to <https://github.com/cmbant/forutils>.
              (copy-recursively
               #+(package-source (this-package-native-input "fortran-forutils"))
               "forutils"))))))
    (native-inputs
     (list fortran-forutils
           gfortran
           python-packaging
           python-setuptools
           which)) ; for fortran/Makefile
    (propagated-inputs
     (list python-numpy
           python-packaging
           python-scipy
           python-sympy))
    (home-page "https://camb.info/")
    (synopsis "Code for Anisotropies in the Microwave Background")
    (description
     "CAMB is a cosmology code for calculating cosmological observables,
including @acronym{CMB, Cosmic microwave background}, lensing, source count
and 21cm angular power spectra, matter power spectra, transfer functions and
background evolution.  The code is in Python, with numerical code implemented
in fast modern Fortran.")
    (license license:gpl3+)))

(define-public python-casa-cube
  (package
    (name "python-casa-cube")
    ;; PyPI lacks documentations, Git has no tags, use the latest commit from
    ;; master HEAD.
    (properties '((commit . "57c9dbc7130da236aff65a355047fcaa1a282292")
                  (revision . "0")))
    (version (git-version "0.1.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cpinte/casa_cube")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g6d7ilvgl4fwj8gi4j7fwwasccycjd1m45fycf7aqzdwpnfi664"))))
    (outputs '("out" "doc"))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;no tests
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-after 'install 'build-and-install-doc
            (lambda _
              (let* ((data (string-append #$output:doc "/share"))
                     (doc (string-append data "/doc/" #$name "-" #$version))
                     (man (string-append doc "/man/man1"))
                     (html (string-append doc "/html")))
                (invoke "make" "-C" "docs" "html" "man")
                (copy-recursively "docs/_build/html" html)
                (copy-recursively "docs/_build/man" man)))))))
    (native-inputs
     (list python-setuptools
           python-sphinx
           python-sphinx-rtd-theme))
    (propagated-inputs
     (list python-astropy
           python-astroquery
           python-cmasher
           python-matplotlib
           python-numpy))
    (home-page "https://github.com/cpinte/casa_cube")
    (synopsis "Plot data cube from CASA in Python")
    (description
     "casa_cube is a python package that provides an interface to data cubes
generates by CASA or Gildas.  It allows the user to perform simple tasks such
plotting given channel maps, moment maps, line profile in various units,
correcting for cloud extinction, reconvolving with a beam taper, trimming a
cube.  The syntax is similar to pymcfost to perform quick and easy comparison
with models.")
    (license license:expat)))

(define-public python-casa-formats-io
  (package
    (name "python-casa-formats-io")
    (version "0.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/radio-astro-tools/casa-formats-io")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d0gq1disyy42ghx09pg708y8fmn0ymk2hdghw1n7ydq53786hrk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "casa_formats_io")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "casa_formats_io"))))))
    (native-inputs
     (list python-pytest
           python-pytest-openfiles
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-click
           python-dask
           python-numpy))
    (home-page "https://casa-formats-io.readthedocs.io/")
    (synopsis "Dask-based reader for CASA data")
    (description
     "The @code{casa-formats-io} package is a small package which implements
functionality to read data stored in @acronym{CASA, Common Astronomy Software
Applications} formats (such as @file{.image} datasets).  This implementation
is independent of and does not use @code{casacore}.")
    (license license:lgpl2.0)))

(define-public python-casacore
  (package
    (name "python-casacore")
    (version "3.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/casacore/python-casacore")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03hwv4xc913n2j85rlics88bla0dfrr37yjc5nlq8mwfcgzhdczx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-casacore-data
            (lambda* (#:key inputs #:allow-other-keys)
              (setenv "CASACORE_DATA"
                      (search-input-directory inputs "share/casacore-data")))))))
    (native-inputs
     (list boost
           casacore-data
           cmake-minimal
           python-pytest
           python-scikit-build-core
           python-setuptools-scm))
    (inputs
     (list casacore
           cfitsio
           hdf5
           openblas
           wcslib))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://casacore.github.io/python-casacore")
    (synopsis "Python wrapper for Casacore")
    (description
     "This package provides a wrapper around @code{casacore}, the radio
astronomy library.")
    (license license:gpl3+)))

(define-public python-ccdproc
  (package
    (name "python-ccdproc")
    (version "2.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ccdproc" version))
       (sha256
        (base32 "1ymx9ssapv52m6flfvlhgjnvwmqdgv1qimyjvci8w66k9j4446q5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatch-vcs
           python-hatchling
           python-memory-profiler
           python-pytest-astropy))
    (propagated-inputs
     (list python-astropy
           python-astroscrappy
           python-numpy
           python-reproject
           python-scikit-image
           python-scipy))
    (home-page "http://ccdproc.readthedocs.io/")
    (synopsis "Basic data reductions of CCD images")
    (description "The ccdproc package provides many of the necessary tools for
processing of CCD images built on a framework to provide error propagation and
bad pixel tracking throughout the reduction process.")
    (license license:bsd-3)))

(define-public python-cdasws
  (package
    (name "python-cdasws")
    (version "1.8.18")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "cdasws" version))
       (sha256
        (base32 "0pnfm96jwdrly4fc1yr1bw4rg8g869by3hli90bb1p1w4y7zsaiw"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))   ;require network, and missing "context" module
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-dateutil
           python-requests
           python-urllib3))
    (home-page "https://cdaweb.gsfc.nasa.gov/WebServices/REST/")
    (synopsis
     "NASA's Coordinated Data Analysis System Web Service Client Library")
    (description
     "This package provides NASA's Coordinated Data Analysis System Web
Service Client Library.

The Coordinated Data Analysis System (CDAS) supports simultaneous
multi-mission, multi-instrument selection and comparison of science data among
a wide range of current space missions.  While CDAWeb provides access to this
data through an HTML-based user interface, these Web services provides a (Web)
application programmming interface (API) to CDAS.  If you are not a software
developer and simply want to use the existing web (HTML) interface to CDAS,
then return to the main CDAWeb page.  If you are developing software that
requires science data from any of the CDAWeb datasets, then the CDAS Web
services will provide access to the data without having to explicitly
find,download, and read the data files.")
    ;; NASA open source agreement version 1.3, BSD like.
    (license license:bsd-3)))

(define-public python-cdflib
  (package
    (name "python-cdflib")
    (version "1.3.14")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lasp/cdflib")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01jyzjgbblci5m03kk6l2dyh9zyzyal09mlr3653fska4ryivdpm"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-m" "not remote_data")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-astropy-minimal
           python-pytest
           python-setuptools
           python-setuptools-scm
           python-xarray))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/lasp/cdflib")
    (synopsis "Python library to deal with NASA's CDF astronmical data format")
    (description
     "This package provides a Python @acronym{CDF, Computable Document Format}
reader toolkit.

It provides the following functionality:
@itemize
@item Ability to read variables and attributes from CDF files
@item Writes CDF version 3 files
@item Can convert between CDF time types (EPOCH/EPOCH16/TT2000) to other common
time formats
@item Can convert CDF files into XArray Dataset objects and vice versa,
attempting to maintain ISTP compliance
@end itemize")
    (license license:expat)))

(define-public python-cdshealpix
  (package
    (name "python-cdshealpix")
    (version "0.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cds-astro/cds-healpix-python")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1168w75bq7xhrdd4wrhr84ffdkw8xfwi7pngv6kv4dpc5c5p729y"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules (append %cargo-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
      ;; tests: 137 passed, 18 deselected, 18 warnings
      #:test-flags
      #~(list "--pyargs" "cdshealpix"
              #$@(map (lambda (test) (string-append "--deselect=tests/"
                                                    "test_benchmark_healpix.py"
                                                    test))
                      ;; Benchmark tests.
                      (list "::test_lonlat_to_healpix_broadcast"
                            "::test_lonlat_to_healpix_broadcast_multithread"
                            "::test_lonlat_to_healpix_astropy_broadcast"
                            "::test_lonlat_to_healpix"
                            "::test_lonlat_to_healpix_multithread"
                            "::test_lonlat_to_healpix_astropy"
                            "::test_healpix_to_lonlat_broadcast"
                            "::test_healpix_to_lonlat_broadcast_multithread"
                            "::test_healpix_to_lonlat_astropy_broadcast"
                            "::test_healpix_to_lonlat"
                            "::test_healpix_to_lonlat_multithread"
                            "::test_healpix_to_lonlat_astropy"
                            "::test_healpix_vertices_lonlat"
                            "::test_healpix_vertices_lonlat_multithread"
                            "::test_healpix_vertices_lonlat_astropy"
                            "::test_healpix_neighbours"
                            "::test_cone_search"
                            "::test_cone_search_astropy")))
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
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp")
              (delete-file-recursively "python/cdshealpix"))))))
    (native-inputs
     (list maturin
           python-astropy-healpix
           python-matplotlib
           python-pytest
           rust
           (list rust "cargo")))
    (inputs
     (cargo-inputs 'python-cdshealpix))
    (propagated-inputs
     (list python-astropy))
    (home-page "https://github.com/cds-astro/cds-healpix-python")
    (synopsis "HEALPix manipulation library")
    (description
     "This package provides a HEALPix manipulation library.

HEALPix describes a partionning of the sky into several equal area cells.
This partionning is hierarchical meaning that each cell has a depth associated
to it.")
    (license license:bsd-3)))

(define-public python-cesium
  (package
    (name "python-cesium")
    (version "0.12.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cesium-ml/cesium")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qmgixiasyv57xc5s6l62gvrcnywjqgzpwr9hwdrpx8awlf5zw9h"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: Current version might be not compatible with NumPy 2.4.6.
      #~(list (string-append "--deselect=lib/python3.12/site-packages/"
                             "cesium/tests/test_featurize.py::test_impute"))
      #:phases
      #~(modify-phases %standard-phases
          ;; The installed test files contain the /gnu/store location, not the
          ;; location of the discovered test files from the build directory.
          ;; The test framework doesn't like this.  The easiest way around
          ;; this mismatch is to jump to the output directory.
          (add-before 'check 'check-chdir
            (lambda _ (chdir #$output))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-cloudpickle
           python-dask
           python-gatspy
           python-joblib
           python-numpy
           python-pandas
           python-scikit-learn
           python-scipy
           python-toolz))
    (home-page "https://cesium-ml.org/")
    (synopsis "Library for time-series feature extraction and processing")
    (description
     "Cesium is an end-to-end machine learning platform for time-series, from
calculation of features to model-building to predictions.  Cesium has two main
components - a Python library, and a web application platform that allows
interactive exploration of machine learning pipelines.  Take control over the
workflow in a Python terminal or Jupyter notebook with the Cesium library, or
upload your time-series files, select your machine learning model, and watch
Cesium do feature extraction and evaluation right in your browser with the web
application.")
    (license license:bsd-3)))

(define-public python-chiantipy
  (package
    (name "python-chiantipy")
    (version "0.16.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/chianti-atomic/ChiantiPy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x8wr1bfc0721az4xa7rjkx06idpy2mwq83wmmycnv4vllqnxpg9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: tests require CHIANTI database
      ;; <https://www.chiantidatabase.org/chianti_download.html> (~500MiB
      ;; compressed) accessible via setting XUVTOP environment variable.
      #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-matplotlib
           python-numpy
           python-roman
           python-scipy))
    (home-page "https://github.com/chianti-atomic/ChiantiPy")
    (synopsis "Python interface to the CHIANTI atomic database")
    (description
     "ChiantiPy is the Python interface to the
@url{http://www.chiantidatabase.org/, CHIANTI atomic database} for
astrophysical spectroscopy.  It provides the capability to calculate the
emission line and continuum spectrum of an optically thin plasma based on the
data in the CHIANTI database.")
    (license license:isc)))

(define-public python-ci-watson
  (package
    (name "python-ci-watson")
    (version "0.13.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ci_watson" version))
       (sha256
        (base32 "0zfs0zsvk5rnvrj076qs53qmjax7qc980k5fs05hab7v1jmndyf1"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest-astropy-header
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-colorama
           python-crds
           python-pytest-skip-slow
           python-readchar
           python-requests))
    (home-page "https://github.com/spacetelescope/ci_watson")
    (synopsis "Helper functions for STScI software")
    (description
     "This package contains a helper functionality to test ROMAN and JWST.")
    (license license:bsd-3)))

(define-public python-cianna
  (package
    (inherit cianna)
    (name "python-cianna")
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list cmake-minimal
           python-numpy
           python-setuptools))
    (synopsis "Python bindings for CIANNA")))

(define-public python-clipy-like
  (package
    (name "python-clipy-like")
    (version "0.15")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/benabed/clipy")
             (commit (string-append "clipy_" version))))
       (file-name (git-file-name name version))
       (sha256 (base32 "0dg4l6ala51ip8ijhlpgli4giw6f1vg3dc4gxpq7pa719zwgfd9m"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))  ;no tests
    (native-inputs
     (list python-flit-core))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/benabed/clipy")
    (synopsis "Pure Python CLIK implementation with JAX support")
    (description
     "@code{clipy} is a pure python implementation of most of
@url{https://github.com/benabed/clik, CLIK} with JAX support (see here for the
list of currently supported likelihoods).")
    (license license:expat)))

(define-public python-cmyt
  (package
    (name "python-cmyt")
    (version "2.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/yt-project/cmyt")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16bs6nflqyyjxg0gjsf12f0ia6i69vpi9995jz812abnimzd6kma"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-colorspacious
           python-flit-core
           python-pytest
           python-pytest-mpl))
    (propagated-inputs
     (list python-matplotlib
           python-numpy))
    (home-page "https://yt-project.org/")
    (synopsis "Matplotlib colormaps from the yt project")
    (description
     "This package provides a range of colormaps designed for scientific use
with Matplotlib.  It includes perceptually uniform sequential colormaps such
as @code{abre}, @code{dusk}, @code{kepl}, and @code{octarine}, as well as
monochromatic sequential colormaps like @code{blue}, @code{green}, and
@code{red}, and others (@code{algae}, @code{pastel}, and @code{xray}).")
    (license license:bsd-3)))

(define-public python-cobaya
  (package
    (name "python-cobaya")
    ;; 3.6.2 (2026-03-27); to support changes in pythoncamb. see:
    ;; <https://github.com/CobayaSampler/cobaya/pull/495>.
    (properties '((commit . "b76b6fed2a6c8c5594c6f92d5058bef10079746a")
                  (revision . "0")))
    (version (git-version "3.6.2"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/CobayaSampler/cobaya")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ni2a7nr0vy49j2d5lh5zyv5bdpy735axxvh8b16r6wnhjv728pm"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 78 passed, 3 skipped, 94 xfailed
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "--skip-not-installed"
              ;; [1] np.allclose mismatch array for get_Omega_nu_massive =
              ;; camb.get_Omega_nu_massive
              ;; [2] cobaya.component.ComponentNotFoundError:
              ;; 'planckpr4lensing' could not be found. Tried loading internal
              ;; and external classes. No component path was given.
              "-k" (string-append "not test_cosmo_omega_camb"
                                  " and not test_planck_NPIPE_p_CamSpec_camb"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp")
              (setenv "COBAYA_PACKAGES_PATH" "/tmp"))))))
    (native-inputs
     (list python-flaky
           python-pytest
           python-pytest-xdist
           python-setuptools))
    (propagated-inputs
     (list python-dill
           python-fuzzywuzzy
           python-getdist
           python-numpy
           python-packaging
           python-pandas
           python-portalocker
           python-py-bobyqa
           python-pyyaml
           python-requests
           python-scipy
           python-tqdm
           python-typing-extensions
           ;; [optional]
           python-camb
           ;; python-classy    ;not packaged yet in Guix
           python-iminuit
           python-matplotlib
           python-mpi4py
           python-numba
           python-pyside-6))
    (home-page "https://github.com/CobayaSampler/cobaya")
    (synopsis "Code for Bayesian analysis in Cosmology")
    (description
     "@acronym{Cobaya, COde for BAYesian Analysis}, and Spanish for Guinea
Pig) is a framework for sampling and statistical modelling: it allows you to
explore an arbitrary prior or posterior using a range of Monte Carlo
samplers (including the advanced MCMC sampler from CosmoMC, and the advanced
nested sampler PolyChord). The results of the sampling can be analysed with
GetDist. It supports MPI parallelization (and very soon HPC containerization
with Docker/Shifter and Singularity).")
    (license license:lgpl3+)))

(define-public python-colorsynth
  (package
    (name "python-colorsynth")
    (version "1.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sun-data/colorsynth")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04inj2vgjrgr80qhk72h6b3p5c8zqci8g21y74wal8hws1vynqfk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (display "recursive-include colorsynth *\n" port)
                (close port)))))))
    (native-inputs
     (list python-pytest python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-astropy python-numba python-numpy))
    (home-page "https://colorsynth.readthedocs.io/en/latest/")
    (synopsis "False-color images from Numpy arrays of spectral intensity")
    (description
     "@code{colorsynth} is a Python library for creating false-color images
from spectral cubes: arrays with two spatial axes and one spectral axis, such
as those measured by scanning-slit spectrographs.  It collapses the spectral
axis of a @code{numpy.ndarray} into red, green, and blue ( 𝑅⁢𝐺⁡𝐵 ) channels that
can be displayed on your computer monitor by mapping the spectrum into the
human visible range and weighting it by the CIE 1931 color-matching functions.
The shape of the spectrum controls the hue of each pixel, and the total
intensity controls its brightness, so features like Doppler shifts are visible
directly in the image.")
    (license license:bsd-3)))

(define-public python-colossus
  ;; There is no source distribution in PyPI and no version tags, use the
  ;; latest commit from the master HEAD.
  (let ((commit "b4811875b49006d258dac9ad23682917bcece102")
        (revision "0"))
    (package
      (name "python-colossus")
      (version (git-version "1.4.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://bitbucket.org/bdiemer/colossus")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1x0c5amnqf7aa98a7l79y5xx4fsirjln6fzi5b7lhc95k22q1sc0"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        ;; tests: 178 passed, 5 warnings
        #:phases
        #~(modify-phases %standard-phases
            (add-before 'check 'pre-check
              (lambda _
                (setenv "HOME" "/tmp"))))))
      (native-inputs
       (list python-astropy-minimal
             python-jsonpickle
             python-lenstronomy-minimal
             python-pytest
             python-scikit-image
             python-setuptools))
      (propagated-inputs
       (list python-numpy
             python-scipy))
      (home-page "https://bitbucket.org/bdiemer/colossus")
      (synopsis "Cosmology, halo, and large-scale structure tools")
      (description
       "@acronym{Colossus, COsmology haLO and large-Scale StrUcture toolS} is a
Python toolkit for calculations pertaining to cosmology, the large-scale
structure of the universe, and the properties of dark matter halos.")
      (license license:expat))))

(define-public python-coolest
  (package
    (name "python-coolest")
    (version "0.1.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aymgal/COOLEST")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mdj5c91w1p2ch1y80y0x1y3ky30b95lzlscz2b6hl7jcf3n6jfb"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 120 passed, 81 warnings
      #:test-flags
      ;; Cycle with python-lenstronomy.
      #~(list "--ignore=test/api/profiles/light_test.py"
              "--ignore=test/api/profiles/mass_test.py")))
    (native-inputs
     (list python-pytest
           python-scikit-image
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-getdist
           python-jsonpickle
           python-numpy
           python-pandas
           python-scipy))
    (home-page "https://github.com/aymgal/COOLEST")
    (synopsis "Strong Gravitational Lensing Analyses")
    (description
     "The COde-independent Organized LEns STandard (COOLEST) defines a set of
conventions to be shared across the strong lensing community, in order to
consistently store, share and improve lens modeling analyses.  In short, this
project provides tools to manipulate lens models as a single, human-readable
JSON template file alongside Python routines for visualizing and comparing
lens models possibly obtained from different modeling codes.")
    (license  license:gpl3)))

(define-public python-corsikaio
  (package
    (name "python-corsikaio")
    (version "0.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cta-observatory/pycorsikaio")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rnp1myhilkcr7mnv6x3cmxqjn0adgmb89crszn536qphsisyc35"))))
    (build-system pyproject-build-system)
    ;; tests: 51 passed
    (native-inputs
     (list python-pytest
           python-scipy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-numpy
           python-zstandard))
    (home-page "https://github.com/cta-observatory/pycorsikaio")
    (synopsis "Reader for CORSIKA binary output files")
    (description
     "This package implements a reader for
@url{https://www.iap.kit.edu/corsika/, @acronym{CORSIKA, COsmic Ray
SImulations for KAscade}} binary output files using NumPy.")
    (license license:expat)))

(define-public python-cosmopy
  (package
    (name "python-cosmopy")
    (version "3.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "cosmopy" version))
       (sha256
        (base32 "16xlg0vyzdx1h5h28y8az48nhiqvx43yd9s30g3rk9ywl4r1j6h8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              ;; See: <https://github.com/lzkelley/cosmopy/issues/6>.
              (substitute* "requirements.txt"
                (("future") "")))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-click
           python-numpy
           python-scipy))
    (home-page "https://github.com/lzkelley/cosmopy")
    (synopsis "Cosmological calculator in Python")
    (description
     "This package provides a CLI and Python module to quickly calculate
cosmological parameters e.g. redshift or luminosity-distance.")
    (license license:expat)))

(define-public python-costools
  (package
    (name "python-costools")
    (version "1.2.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "costools" version))
       (sha256
        (base32 "1ij503zshjf3hynhhqgvkyrgzma8a77v9nghvgij8xr852p2lqdy"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-calcos
           python-numpy
           python-stsci-tools))
    (home-page "https://github.com/spacetelescope/costools")
    (synopsis "Tools for Cosmic Origins Spectrograph")
    (description
     "This package provides tools for @acronym{COS, Cosmic Origins
Spectrograph}.")
    (license license:bsd-3)))

(define-public python-crds
  (package
    (name "python-crds")
    (version "14.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/crds")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vb4dhj73azfcswsczwh5zh02p30frybxkjj0iix40haaww9vbhg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 100 passed, 543 deselected
      #:test-flags
      ;; XXX: Tests require a complex set up and test data, try to run some
      ;; minimal portion of unit tests to persist package compatibility during
      ;; updates, see:
      ;; <https://github.com/spacetelescope/crds/blob/13.1.1/TESTING>.
      #~(list "-m" (string-join
                    (list "not bestrefs" "cmdline" "core" "jwst" "hst" "rmap" "roman"
                          "special" "synphot")
                    " and not ")
              "--ignore=test/core/test_locking.py")))
    (native-inputs
     (list python-mock
           python-moto
           python-pytest
           python-pytest-astropy
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm
           python-stdatamodels-minimal
           python-stsynphot))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-filelock
           python-asdf
           python-requests
           python-parsley
           ;; [optional]
           python-beautifulsoup4
           ;; python-jwst
           python-roman-datamodels
           python-stsynphot))
    (home-page "https://hst-crds.stsci.edu")
    (synopsis "Calibration Reference Data System for HST and JWST")
    (description
     "CRDS is a package used for working with astronomical reference files for
the HST and JWST telescopes.  CRDS is useful for performing various operations
on reference files or reference file assignment rules.  CRDS is used to
assign, check, and compare reference files and rules, and also to predict
those datasets which should potentially be reprocessed due to changes in
reference files or assignment rules.  CRDS has versioned rules which define
the assignment of references for each type and instrument configuration.  CRDS
has web sites corresponding to each project @url{http://hst-crds.stsci.edu} or
@url{https://jwst-crds.stsci.edu/} which record information about reference
files and provide related services.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure
;; size. Tests are left out in the main package to slim down native-inputs.
(define-public python-crds-minimal
  (package/inherit python-crds
    (name "python-crds-minimal")
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-filelock
           python-asdf
           python-requests
           python-parsley))))

(define-public python-ctapipe
  (package
    (name "python-ctapipe")
    (version "0.32.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cta-observatory/ctapipe/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ddyxhqavsb6p1pnmhah213dsdglarshn0l3rd9bak4cz3r2d4kq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 180 passed, 14 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "--pyargs" "ctapipe"
              "-m" "not vizier"
              "--durations=20")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-test-files
            ;; XXX: Tests require remote data and can't be ignored with
            ;; --ignore or --ignore-glob option when --pyargs is provided.
            ;; Check if the test data may be included to enable more.
            (lambda _
              (with-directory-excursion "src/ctapipe"
                (for-each delete-file
                          (list "coordinates/tests/test_coordinates.py"
                                "calib/camera/tests/test_calibrator.py"
                                "coordinates/tests/test_impact_distance.py"
                                "coordinates/tests/test_utils.py"
                                "core/tests/test_component.py"
                                "core/tests/test_feature_generator.py"
                                "core/tests/test_provenance.py"
                                "core/tests/test_telescope_component.py"
                                "core/tests/test_tool.py"
                                "core/tests/test_traits.py"
                                "image/muon/tests/test_intensity_fit.py"
                                "image/muon/tests/test_processor.py"
                                "image/muon/tests/test_ring_fitter.py"
                                "image/tests/test_cleaning.py"
                                "image/tests/test_concentration.py"
                                "image/tests/test_extractor.py"
                                "image/tests/test_hillas.py"
                                "image/tests/test_image_cleaner_component.py"
                                "image/tests/test_image_processor.py"
                                "image/tests/test_invalid_pixels.py"
                                "image/tests/test_leakage.py"
                                "image/tests/test_modifications.py"
                                "image/tests/test_morphology.py"
                                "image/tests/test_reducer.py"
                                "image/tests/test_timing_parameters.py"
                                "image/tests/test_toy.py"
                                "instrument/camera/tests/test_description.py"
                                "instrument/camera/tests/test_geometry.py"
                                "instrument/camera/tests/test_image_conversion.py"
                                "instrument/camera/tests/test_readout.py"
                                "instrument/tests/test_optics.py"
                                "instrument/tests/test_psf_model.py"
                                "instrument/tests/test_subarray.py"
                                "instrument/tests/test_telescope.py"
                                "instrument/tests/test_trigger.py"
                                "io/tests/test_datawriter.py"
                                "io/tests/test_event_source.py"
                                "io/tests/test_eventseeker.py"
                                "io/tests/test_hdf5.py"
                                "io/tests/test_hdf5eventsource.py"
                                "io/tests/test_hdf5monitoringsource.py"
                                "io/tests/test_merge.py"
                                "io/tests/test_plugin.py"
                                "io/tests/test_preprocessing.py"
                                "io/tests/test_prod2.py"
                                "io/tests/test_roundtrips.py"
                                "io/tests/test_simteleventsource.py"
                                "io/tests/test_table_loader.py"
                                "io/tests/test_toysource.py"
                                "irf/tests/test_benchmarks.py"
                                "irf/tests/test_optimize.py"
                                "monitoring/tests/test_calculator.py"
                                "monitoring/tests/test_interpolator.py"
                                "monitoring/tests/test_outlier.py"
                                "reco/tests/test_HillasReconstructor.py"
                                "reco/tests/test_ImPACT.py"
                                "reco/tests/test_hillas_intersection.py"
                                "reco/tests/test_preprocessing.py"
                                "reco/tests/test_reconstruction_methods.py"
                                "reco/tests/test_reconstructor.py"
                                "reco/tests/test_shower_processor.py"
                                "reco/tests/test_sklearn.py"
                                "reco/tests/test_telescope_event_handling.py"
                                "tests/test_atmosphere.py"
                                "tools/tests/test_apply_models.py"
                                "tools/tests/test_astropy_cache.py"
                                "tools/tests/test_calculate_pixel_stats.py"
                                "tools/tests/test_compute_irf.py"
                                "tools/tests/test_merge.py"
                                "tools/tests/test_optimize_event_selection.py"
                                "tools/tests/test_process.py"
                                "tools/tests/test_process_ml.py"
                                "tools/tests/test_tools.py"
                                "tools/tests/test_train.py"
                                "visualization/tests/test_bokeh.py"
                                "visualization/tests/test_mpl.py"
                                "utils/tests/test_datasets.py")))))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp")
              (delete-file-recursively "src"))))))
    (native-inputs
     (list nss-certs-for-test
           python-h5py
           python-pytest
           python-pytest-astropy-header
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm
           python-tomli))
    (propagated-inputs
     (list python-astropy
           python-docutils
           python-hist
           python-joblib
           python-numba
           python-numpy
           python-packaging
           python-psutil
           python-pyyaml
           python-requests
           python-scikit-learn
           python-scipy
           python-tables
           python-tqdm
           python-traitlets
           ;; [optional]
           python-bokeh
           python-eventio
           python-iminuit
           python-matplotlib
           python-pyirf))
    (home-page "https://github.com/cta-observatory/ctapipe/")
    (synopsis "Low-level data processing pipeline software for CTAO")
    (description
     "Event reconstruction framework for Imaging Atmospheric Cherenkov
Telescopes developed for @acronym{CTAO, Cherenkov Telescope Array
Observatory}.")
    (license license:bsd-3)))

(define-public python-ctapipe-io-magic
  (package
    (name "python-ctapipe-io-magic")
    (version "0.5.8")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ctapipe_io_magic" version))
       (sha256
        (base32 "1g574wgwrb6k25dcn9vnv8rypa4s3bc4mi16d9dksb4dbjizxiww"))))
    (build-system pyproject-build-system)
    (arguments
     ;; XXX: Tests require additional data, see: <download_test_data.sh>.
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-ctapipe-env
            (lambda _
              (setenv "CTAPIPE_DISABLE_NUMBA_CACHE" "1"))))))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-ctapipe
           python-numpy
           python-scipy
           python-uproot))
    (home-page "https://github.com/cta-observatory/ctapipe_io_magic")
    (synopsis "Ctapipe plugin for reading calibrated MAGIC files")
    (description
     "This package provides a EventSource plugin for ctapipe, needed to read the
 calibrated data of the MAGIC telescope system.")
    (license license:bsd-3)))

(define-public python-ctaplot
  (package
    (name "python-ctaplot")
    (version "0.6.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cta-observatory/ctaplot")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qvi6vz3gc8gy3h7kqnmkab0sgin94hz92gb0syp7nr1likdcd6b"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list jupyter
           python-astropy
           python-ipywidgets
           python-matplotlib
           python-numpy
           python-pandas
           python-pyyaml
           python-scikit-learn
           python-scipy
           python-tables
           python-tqdm))
    (home-page "https://github.com/cta-observatory/ctaplot")
    (synopsis "Plotting library for CTA and other IACT")
    (description
     "@code{ctaplot} provides low-level reconstruction quality-checks metrics
computation and vizualisation for Imaging Atmospheric Cherenkov Telescopes
such as CTA.")
    (license license:expat)))

(define-public python-czml3
  (package
    (name "python-czml3")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              ;; Maintainer of the project has been changed, see
              ;; <https://github.com/poliastro/czml3/issues/112>.
              (url "https://github.com/Stoops-ML/czml3")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pycr3pr22ccfkfnsm7j4x4m4vi0ppndxckv91cr756j9g7ckmj1"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-numpy python-pytest python-setuptools))
    (propagated-inputs
     (list python-dateutil python-pydantic))
    (home-page "https://github.com/Stoops-ML/czml3")
    (synopsis "Python library to write CZML")
    (description
     "CZML3 is a Python library to write CZML, a JSON format for describing
a time-dynamic graphical scene, primarily for display in a web browser running
Cesium.")
    (license license:bsd-3)))

(define-public python-dkist
  (package
    (name "python-dkist")
    (version "1.18.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/DKISTDC/dkist")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fqnww18lbyj1jmhx0kj4avxkk3rg6wik4irhdx462s73p48zs0f"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 492 passed, 7 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; When python-pytest-benchmark is added: Benchmarks are
              ;; automatically disabled because xdist plugin is
              ;; active.Benchmarks cannot be performed reliably in a
              ;; parallelized environment.
              "--ignore=dkist/tests/test_benchmarks.py"
              ;; Network access is required.
              "--deselect=dkist/net/tests/test_client.py::test_fetch_with_headers")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-home-env
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pydot
           python-pytest
           python-pytest-asdf-plugin
           python-pytest-doctestplus
           python-pytest-filter-subpackage
           python-pytest-httpserver
           python-pytest-lazy-fixtures
           python-pytest-xdist
           python-pytest-mock
           python-pytest-mpl
           python-pytest-remotedata
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-aiohttp
           python-asdf
           python-asdf-astropy
           python-asdf-coordinates-schemas
           python-asdf-standard
           python-asdf-transform-schemas
           python-asdf-wcs-schemas
           python-astropy
           python-dask
           python-globus-sdk
           python-gwcs
           python-matplotlib
           python-ndcube
           python-numpy
           python-packaging
           python-parfive
           python-platformdirs
           python-sunpy
           python-tqdm))
    (home-page "https://github.com/DKISTDC/dkist")
    (synopsis "Obtaining, processing and interacting with calibrated DKIST data")
    (description
     "The @acronym{DKIST, Daniel K. Inouye Solar Telescope} package aims to
help you search, obtain and use DKIST data as part of your Python software.")
    (license license:bsd-3)))

(define-public python-drizzle
  (package
    (name "python-drizzle")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/drizzle")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d5qkzr7l1ghbc2fqdrzl44a6wncgfziy6qlbii4s8s3vkpkm21q"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "drizzle"
              "--numprocesses" (number->string (min 8 (parallel-job-count))))
      #:phases
      ;; Test data is excluded in MANIFEST but required for tests. Make sure
      ;; it's available within installed package than drop it to reduce
      ;; closure size from 356.3 MiB to 158.7 MiB.
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-data-dir-path
            (lambda* (#:key inputs tests? outputs #:allow-other-keys)
              (when tests?
                (substitute* '("drizzle/tests/helpers.py"
                               "drizzle/tests/test_resample.py")
                  (("DATA_DIR =.*")
                   (string-append "DATA_DIR = '" (site-packages inputs outputs)
                                  "drizzle/tests/data'"))))))
          (add-before 'check 'pre-check
            (lambda* (#:key inputs tests? outputs #:allow-other-keys)
              (when tests?
                (copy-recursively "drizzle/tests/data"
                                  (string-append (site-packages inputs outputs)
                                                 "drizzle/tests/data"))
                (delete-file-recursively "drizzle"))))
          (add-after 'check 'remove-tests
            (lambda* (#:key inputs tests? outputs #:allow-other-keys)
              (when tests?
                (delete-file-recursively
                 (string-append (site-packages inputs outputs)
                                "drizzle/tests/data"))))))))
    (native-inputs
     (list python-astropy-minimal
           python-gwcs
           python-pytest
           python-pytest-doctestplus
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/spacetelescope/drizzle")
    (synopsis "Combining dithered images into a single image")
    (description
     "The drizzle library is a Python package for combining dithered images
into a single image.  This library is derived from code used in DrizzlePac.
Like DrizzlePac, most of the code is implemented in the C language.  The
biggest change from DrizzlePac is that this code passes an array that maps the
input to output image into the C code, while the DrizzlePac code computes the
mapping by using a Python callback.  Switching to using an array allowed the
code to be greatly simplified.")
    (license license:bsd-3)))

(define-public python-drizzlepac
  (package
    (name "python-drizzlepac")
    (version "3.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/drizzlepac")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00f32b544i9jrgf6phzgbj3as3cfpqn7gl7wn1njl09gbfvy0yvw"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list #$@(map (lambda (ls) (string-append "--deselect=tests/"
                                                  (string-join ls "::")))
                      ;; Network access is required.
                      '(("hap/test_pipeline.py" "TestSingleton"
                         "test_astrometric_singleton[iaaua1n4q]")
                        ("hap/test_svm_ci.py" "TestSVMCI" "test_svm_ci"))))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "drizzlepac"))))))
    (native-inputs
     (list python-ci-watson
           python-crds-minimal
           python-markupsafe
           python-pytest
           python-pytest-remotedata
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astrocut
           python-astropy
           python-astroquery
           python-bokeh
           python-fitsblender
           python-lxml
           python-matplotlib
           python-numpy
           python-pandas
           python-photutils
           python-pypdf
           python-stregion
           python-requests
           python-scikit-image
           python-scikit-learn
           python-scipy
           python-simplify-polyline
           python-spherical-geometry
           python-stsci-image
           python-stsci-imagestats
           python-stsci-skypac
           python-stsci-stimage
           python-stsci-tools
           python-stwcs
           python-tweakwcs))
    (home-page "https://drizzlepac.readthedocs.io/")
    (synopsis "AstroDrizzle for HST images")
    (description
     "@acronym{Hubble Space Telescope , HST} image combination using the
drizzle algorithm to combine astronomical images, to model image distortion,
to remove cosmic rays, and generally to improve the fidelity of data in the
final image.")
    (license license:bsd-3)))

(define-public python-drms
  (package
    (name "python-drms")
    (version "0.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "drms" version))
       (sha256
        (base32 "1v651dddh38fdap0jb4mmnw8lkbvlcxd3jkcc21jlkp2lhpiqbsg"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-astropy-minimal
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-numpy
           python-packaging
           python-pandas))
    (home-page "https://sunpy.org")
    (synopsis "Access astronomical HMI, AIA and MDI data with Python")
    (description
     "DRMS module provides an easy-to-use interface for accessing HMI, AIA and
MDI data with Python.  It uses the publicly accessible
JSOC (@url{http://jsoc.stanford.edu/}) DRMS server by default, but can also be
used with local NetDRMS sites.")
    (license license:bsd-2)))

(define-public python-dust-extinction
  (package
    (name "python-dust-extinction")
    (version "1.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "dust_extinction" version))
       (sha256
        (base32 "0r0hm0x750712m3v0qkl9i1hj28zq12d8bhjk8pfh8n68kyfl8f4"))))
    (build-system pyproject-build-system)
    ;; tests: 365 passed, 41 skipped, 75 warnings
    (native-inputs
     (list python-pytest
           python-pytest-doctestplus
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-scipy))
    (home-page "http://dust-extinction.readthedocs.io/")
    (synopsis "Interstellar Dust Extinction Models")
    (description
     "This package provides astronomical interstellar dust extinction curves
implemented using the astropy.modeling framework.")
    (license license:bsd-3)))

(define-public python-eaglesqltools
  (package
    (name "python-eaglesqltools")
    ;; 2.0.0 was published in 2018 on PyPI, where Git repository has no tags,
    ;; use the latest commit to have latest changes.
    (properties '((commit . "31732c696681adc27ee8ea3cd23ae06652f2401b")
                  (revision . "0")))
    (version (git-version "2.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/kyleaoman/eagleSqlTools")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "007inh0i3jk47agmvk10g4ifqi1grqp2s6ywx769pl95yn4y8435"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;no tests
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/kyleaoman/eagleSqlTools")
    (synopsis "Python API for the EAGLE cosmological simulation database")
    (description
     "This package provides utilities for accessing
@url{https://arxiv.org/abs/1510.01320, EAGLE public database}.")
    (license license:gpl3)))

(define-public python-ebtelplusplus
  (package
    (name "python-ebtelplusplus")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/rice-solar-physics/ebtelplusplus")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qj7rd1xa1q2z1m68ss47w289bjlc3pm68p7g16pr5xnj0w3g5l7"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags #~(list "--pyargs" "ebtelplusplus")
           #:phases
           #~(modify-phases %standard-phases
               (add-before 'check 'remove-local-source
                 (lambda _
                   (delete-file-recursively "ebtelplusplus"))))))
    (native-inputs
     (list boost
           python-hissw
           python-pytest
           python-pytest-astropy
           python-scikit-build-core
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy))
    (home-page "https://github.com/rice-solar-physics/ebtelplusplus")
    (synopsis "Zero-dimensional hydrodynamics of coronal loops")
    (description
     "ebtelplusplus is an implementation of the enthalpy-based thermal
evolution of loops (EBTEL) model for doing efficient hydrodynamics of
dynamically-heated solar coronal loops.  ebtelplusplus decouples the electron
and ion energy equations such that the two populations can evolve separately.
This implementation also includes effects to due to cross-sectional area
expansion.")
    (license license:gpl3+)))

(define-public python-edps
  (package
    (name "python-edps")
    (version "1.8.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/edps/edps-"
             version ".tar.gz"))
       (sha256
        (base32 "1fz7mr1kwb7jzid3l414z6qpcsfv205qxckjfgcqqxk08jawgnkz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f)) ;no tests in tarball
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-fastapi
           python-networkx
           python-pyyaml
           python-requests
           python-uvicorn
           python-tinydb
           python-frozendict
           python-jinja2
           python-pydantic
           python-psutil))
    (home-page "https://www.eso.org/sci/software/edps.html")
    (synopsis "ESO's Data Processing System")
    (description
     "@acronym{European Southern Observatory Data Processing System EDPS} is a
system to automatically organise data from ESO instruments for pipeline
processing and running the pipeline on these data.  It is used for quality
control at ESO.  The current public release is a beta version without a GUI.
A GUI is being developed and the system is meant to eventually replace the
older EsoReflex environment.")
    (properties '((upstream-name . "edps")))
    (license license:bsd-3)))

(define-public python-ephem
  (package
    (name "python-ephem")
    (version "4.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/brandon-rhodes/pyephem")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1slb77iqmg3krh43iscpxljp8p41crpvn914gpxcnkgx8njraix1"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'unittest
      #:test-flags #~(list "discover" "ephem")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              ;; See: <https://codeberg.org/guix/guix/issues/7243>.
              (delete-file-recursively "ephem"))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           tzdata-for-tests))
    (home-page "https://rhodesmill.org/pyephem/")
    (synopsis "Compute positions of the planets and stars")
    (description
     "PyEphem provides an @code{ephem} Python package for performing
high-precision astronomy computations.

The name ephem is short for the word ephemeris, which is the traditional term
for a table giving the position of a planet, asteroid, or comet for a series
of dates.")
    (license license:expat)))

(define-public python-esutil
  (package
    (name "python-esutil")
    (version "0.6.16")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/esheldon/esutil")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05csk5asq3si7gdq8mpfh288z10rs45ylpcrrcjx0009q52l95xq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'relax-gcc-14-strictness
            (lambda _
              (setenv "CFLAGS" (string-join
                                (list "-g" "-O2"
                                      "-Wno-error=incompatible-pointer-types")
                                " ")))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-numpy
           python-scipy))
    (home-page "https://github.com/esheldon/esutil")
    (synopsis "Numerical, scientific, and astrophysical computing utilities")
    (description
     "This package provides a wide variety of utilities, focused primarily on
numerical python, statistics, and file input/output.  Includes specialized
tools for astronomers.")
    (license license:gpl2+)))

(define-public python-euclidlike
  (package
    (name "python-euclidlike")
    ;; No PyPI release or Git version tags, use the latest commit.
    (properties '((commit . "48cc8b3727d72aa77eb30a42972d21a3b8ca6385")
                  (revision . "1")))
    (version (git-version "0.9.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/GalSim-developers/GalSim-Euclid-Like")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1zy3sqkbm2iny3a7ila3cdr12p6msc1khbhq103gh03wpkxwi022"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-xdist
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-galsim
           python-numpy))
    (home-page "https://galsim-developers.github.io/GalSim-Euclid-Like/")
    (synopsis "Helper functions to generate simulations of Euclid-Like images")
    (description
     "This package provides information about the Euclid space telescope and
survey that is needed to produce simulations using GalSim.  Some of the
information provided is approximate, aimed towards fast simulations rather
than full accuracy in representation of Euclid images.  Places where the
information is only approximate are flagged and described in the docstring,
and we particularly highlight that the PSF is only approximate; for details,
see the docstring of the @code{getPSF()} method.  This library should enable
generation of Euclid-like images of sufficient fidelity for preliminary
exploration of object detection, photometry, deblending, and joint analysis
with ground-based observatories.  For applications requiring high precision
such as weak lensing, the higher fidelity simulations available within the
Euclid Consortium should be used.")
    ;; license = {text = "GalSim"}
    (license license:bsd-3)))

(define-public python-eventio
  (package
    (name "python-eventio")
    (version "2.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cta-observatory/pyeventio")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19524z1p1cnfn5dw3xqp3zxhjdyxqa0asfmfxiz4aah6w8jm3iwh"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-cython
           python-numpy
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-corsikaio
           python-matplotlib
           python-numpy
           python-zstandard))
    (home-page "https://github.com/cta-observatory/pyeventio")
    (synopsis "Python read-only implementation of the EventIO file format")
    (description
     "Python read-only implementation of the @code{EventIO} file format.")
    (license license:expat)))

(define-public python-extinction
  (package
    (name "python-extinction")
    (version "0.4.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sncosmo/extinction")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19cq9dfmiwm77c928104jrzynga7h1y6x62z495d2qf0qji6v2d6"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/sncosmo/extinction")
    (synopsis "Fast interstellar dust extinction laws")
    (description
     "This package provides a cython-optimized implementation of empirical
dust exitinction laws found in the literature.")
    (license license:expat)))

(define-public python-fiasco
  (package
    (name "python-fiasco")
    (version "0.8.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/wtbarnes/fiasco")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1drlfyppdvjkinic4gky4vgzmr2zva3xyl9xk2fzplx9pz97lgfv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Network access is required to fetch remote data from
      ;; <download.chiantidatabase.org>.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "fiasco"))
                (close port)))))))
    (native-inputs
     (list nss-certs-for-test   ;sanity-check fails without it
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-fortranformat
           python-h5py
           python-numpy
           python-plasmapy))
    (home-page "https://fiasco.readthedocs.io")
    (synopsis "Python interface to the CHIANTI atomic database")
    (description
     "fiasco provides a Python interface to
@url{http://www.chiantidatabase.org/, CHIANTI}, an atomic database for
astrophysical spectroscopy.  In addition to several high-level abstractions of
the atomic data, fiasco also provides many common atomic physics
calculations.")
    (license license:bsd-3)))

(define-public python-fits-schema
  (package
    (name "python-fits-schema")
    ;; 0.5.6 (2022-04-14), there are NumPy 2 comparability changes which are
    ;; available on master HEAD, use the latest commit for now.
    (properties '((commit . "e638ea7595597b8ecfe0761886e7052e58b81a2d")
                  (revision . "1")))
    (version (git-version "0.5.6"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/VODF/fits_schema")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rj9xwlr9clnlvw0nvr0ynpvwny380pnjynw45c7znnhlnh02dn0"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/VODF/fits_schema")
    (synopsis "Schemata for FITS files")
    (description
     "This package provides a Python definition and validation schemata for FITS
files.")
    (license license:expat)))

(define-public python-fits-schema-0.5.6
  ;; The latest fits_schema removed HeaderSchema class requiring for
  ;; python-ogadf-schema, drop this variant when a fresh release is published.
  (package
    (inherit python-fits-schema)
    (name "python-fits-schema")
    (version "0.5.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/VODF/fits_schema")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cmc3z5jwzzgpszdwfjysa43clx96r8g1h59nv4dbmshnwih9kk2"))))
    (arguments
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-broken-entry-point
            (lambda _
              (substitute* "setup.cfg"
                (("fibonacci.*") "")))))))))

(define-public python-fitsblender
  (package
    (name "python-fitsblender")
    (version "0.4.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "fitsblender" version))
       (sha256
        (base32 "1ba1374axaxh3dzzpii6q05z4jcrfp7yjk1wsfm2gzmxalnp0f6r"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-stsci-tools))
    (home-page "https://github.com/spacetelescope/fitsblender")
    (synopsis "Aggregate values in FITS headers")
    (description
     "This package supports the creation of a combined header for a FITS file
based on the contents of the headers of a set of input FITS images.  A rules
file defines what keywords will be present in the combined output header as
well as how the output value will be determined from the set of values from
all the input image headers.")
    (license license:bsd-3)))

(define-public python-fitscube
  (package
    (name "python-fitscube")
    (version "2.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/AlecThomson/fitscube")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qbarwhdvfwi11amz31a231xcxcd3q7d2ah3fb9557vrfgyc8r44"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatch-vcs
           python-hatchling
           python-pgzip
           python-pytest
           python-pytest-asyncio))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-radio-beam
           python-tqdm))
    (home-page "https://github.com/AlecThomson/fitscube")
    (synopsis "FITS cubes Python library")
    (description
     "This package provides a simple Python script to combine
(single-frequency) FITS images manually.")
    (license license:expat)))

(define-public python-fitsio
  (package
    (name "python-fitsio")
    (version "1.4.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/esheldon/fitsio")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1gylk2qk49wv24wdq8yzyg6d29hg5kvdnnd2bqq8c7p7qndgqxw8"))
       (modules '((guix build utils)))
       (snippet
        ;; Remove the bundled cfitsio. When update the package check the
        ;; current bundled version.
        #~(begin
            (delete-file-recursively "cfitsio-4.6.4.tar.gz")
            (substitute* "MANIFEST.in"
              (("recursive-include cfitsio-4.6.4.*$\n") ""))))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1884 passed, 905 skipped, 113 xfailed, 2 xpassed, 13 warnings
      #:test-flags
      #~(list "--pyargs" "fitsio")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-env
            (lambda _
              (setenv "FITSIO_USE_SYSTEM_FITSIO" "True")
              (setenv "FITSIO_SYSTEM_FITSIO_INCLUDEDIR"
                      (string-append
                       #$(this-package-input "cfitsio") "/include"))
              (setenv "FITSIO_SYSTEM_FITSIO_LIBDIR"
                      (string-append
                       #$(this-package-input "cfitsio") "/lib")))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list curl
           cfitsio
           zlib))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/esheldon/fitsio")
    (synopsis "Python library to read from and write to FITS files")
    (description
     "This package provides a Python library for reading from and writing
to @acronym{FITS, Flexible Image Transport System} files using the
CFITSIO library.  Among other things, it can

@itemize
@item read and write image, binary, and ascii table extensions;

@item read arbitrary subsets of tables in a lazy manner;

@item query the rows and columns of a table;

@item read and write header keywords;

@item read and write Gzip files.
@end itemize")
    (license license:gpl2+)))

(define-public python-flatstar
  (package
    (name "python-flatstar")
    (version "0.2.1-alpha")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ladsantos/flatstar")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0r6w8sz7z9ri9plqn98dz93c9rb33ky544y1wzwifh1m8y3m67si"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; assert np.float32(2.861023e-06) < 1e-06
      #~(list "--deselect=tests/test_draw.py::test_supersampling"
              ;; assert np.float32(1.9073486e-06) < 1e-06
              "--deselect=tests/test_draw.py::test_upscaling")))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-numpy
           python-pillow))
    (home-page "https://github.com/ladsantos/flatstar")
    (synopsis "Make 2d intensity maps of limb-darkened stars")
    (description
     "@code{flatstar} is a pure-Python tool for drawing stellar disks with
scientifically-rigorous limb darkening.  Each pixel has an accurate fractional
intensity in relation to the total stellar intensity of @code{1.0}.  It is
ideal for ray-tracing simulations of stars and planetary transits.")
    (license license:expat)))

(define-public python-g3read
  (package
    (name "python-g3read")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "g3read" version))
       (sha256
        (base32 "0yz3xvk4b087j08rlnymbqahl4amsy32vlrhk0wlhrzkcwvrvdhg"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))             ;custom tests with remote data
    (native-inputs (list python-setuptools))
    (home-page "https://aragagnin.github.io")
    (synopsis "Read Gadget2/3 snapshots, large simulations and catalogues")
    (description
     "This package provides a collection of tools to read and post-process
large Gadget2 and Gadget3 files (including key files).  The core
routines (@code{g3read.py}) are a composition compbining some @code{pynbody}
and a porting of some legacy Klaus' IDL routines to send batch jobs to the
c2pap web portaland to convert gadget files to HDF5.")
    (license license:gpl3)))

(define-public python-gala
  (package
    (name "python-gala")
    (version "1.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/adrn/gala")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gndkcykycqckd4z42gkc9dqdv9rr8qnbx117nyyksd67a910s1i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count)))))
    (native-inputs
     (list pybind11
           python-cython
           python-findiff
           python-pytest
           python-pytest-xdist
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list gsl))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-pyyaml
           python-scipy
           ;; [optional]
           python-galpy
           python-h5py
           python-matplotlib
           python-numexpr
           python-sympy
           python-tqdm
           python-twobody))
    (home-page "http://gala.adrian.pw/" )
    (synopsis "Galactic dynamics in Python")
    (description
     "@code{gala} is an Astropy-affiliated Python package providing efficient
tools for galactic dynamics research.  It combines Python's flexibility with
optimized low-level code (primarily C) for fast computations.")
    (license license:expat)))

(define-public python-galpy
  (package
    (name "python-galpy")
    (version "1.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jobovy/galpy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jqwnvldb2pzjh0nbb9h7jfswwznzl6s9j542mf33a3xakghvbdl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Test steps are taken from project's GitHub Actions file. Full test
      ;; suite might take about 2h to complete.
      #~(list "tests/test_orbit.py"
              "tests/test_orbits.py"
              ;; Network access is required to access the capabilities endpointt
              ;; at <https://simbad.cds.unistra.fr/simbad/sim-tap/capabilities>.
              "--deselect=tests/test_orbit.py::test_from_name_errors"
              "--deselect=tests/test_orbit.py::test_from_name_values"
              "--deselect=tests/test_orbits.py::test_from_name_values")
      #:phases
      #~(modify-phases %standard-phases
          ;; XXX: Sanity check failes with error: ImportError: dynamic module
          ;; does not define module export function (PyInit_libgalpy)
          (delete 'sanity-check)
          ;; Galpy needs modified source of Torus project which is not bundled
          ;; with this package, see:
          ;; <https://docs.galpy.org/en/latest/installation.html>.
          (add-after 'unpack 'copy-torus-source
            (lambda _
              (mkdir-p "galpy/actionAngle/actionAngleTorus_c_ext/torus")
              (copy-recursively
               #+(origin
                   (method git-fetch)
                   (uri (git-reference
                          (url "https://github.com/jobovy/Torus")
                          (commit "b7bf7965db8c3b2034d6a92f5a1c1fefe13e0e5d")))
                   (file-name (git-file-name
                               (string-append "torus-source-for-" name) version))
                   (sha256
                    (base32 "0qjjj6qw4mjqrcx2kabd7rr621ndr6la329jlz5yh122zpyzz3vq")))
               "galpy/actionAngle/actionAngleTorus_c_ext/torus")))
          (add-before 'build 'patch-gsl-config-bin-path
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "setup.py"
                (("'gsl-config'")
                 (format #f "~s" (search-input-file inputs "/bin/gsl-config"))))))
          (add-before 'build 'pre-build
            (lambda _
              (setenv "CC" #$(cc-for-target))))
          (add-after 'build 'remove-local-source
            (lambda _
              (delete-file-recursively "galpy")))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "MPLBACKEND" "Agg"))))))
    (native-inputs
     (list python-numexpr
           python-pytest
           python-setuptools))
    (inputs
     (list gsl))
    (propagated-inputs
     (list python-astropy
           python-astroquery
           python-matplotlib
           python-numba
           python-numpy
           python-packaging
           python-pynbody
           python-scipy
           python-tqdm))
    (home-page "https://www.galpy.org/")
    (synopsis "Galactic Dynamics in Python")
    (description
     "Galpy is a Python package for galactic dynamics.  It supports orbit
integration in a variety of potentials, evaluating and sampling various
distribution functions, and the calculation of action-angle coordinates for
all static potentials.  Galpy is an Astropy affiliated package and provides
full support for Astropy’s Quantity framework for variables with units.")
    (license (list license:bsd-3
                   license:gpl2)))) ;for Torus source

(define-public python-galsim
  (package
    (name "python-galsim")
    (version "2.8.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/GalSim-developers/GalSim")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0g21lnhjmqyszxk0lka9m99gd0ipsddx6fzv13ylda2iahi3dz4s"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 234 passed, 7 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "--ignore=devel/"
              ;; XXX: Tests need data from
              ;; <http://www.sas.upenn.edu/~mjarvis/des_data.tar.gz> 637MiB,
              ;; see how it's implemented in CI
              ;; (.github/workflows/ci.yml). Try to activate more tests: 141
              ;; failed, 608 passed, 1 skipped, 1 warning
              #$@(map (lambda (file) (string-append "--ignore="
                                                    "tests/"
                                                    file))
                      (list "test_bandpass.py"
                            "test_catalog.py"
                            "test_cdmodel.py"
                            "test_chromatic.py"
                            "test_config_gsobject.py"
                            "test_config_image.py"
                            "test_config_input.py"
                            "test_config_noise.py"
                            "test_config_output.py"
                            "test_config_value.py"
                            "test_convolve.py"
                            "test_correlatednoise.py"
                            "test_deprecated.py"
                            "test_des.py"
                            "test_download.py"
                            "test_draw.py"
                            "test_fitsheader.py"
                            "test_galaxy_sample.py"
                            "test_hsm.py"
                            "test_image.py"
                            "test_inclined.py"
                            "test_interpolatedimage.py"
                            "test_knots.py"
                            "test_lensing.py"
                            "test_main.py"
                            "test_optics.py"
                            "test_phase_psf.py"
                            "test_photon_array.py"
                            "test_random.py"
                            "test_real.py"
                            "test_roman.py"
                            "test_sensor.py"
                            "test_sum.py"
                            "test_table.py"
                            "test_transforms.py"
                            "test_wcs.py")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-galsim
            (lambda _
              ;; See: <https://codeberg.org/guix/guix/issues/7243>.
              (delete-file-recursively "galsim"))))))
    (native-inputs
     (list python-pytest
           python-pytest-xdist
           python-setuptools))
    (inputs
     (list eigen
           fftw))
    (propagated-inputs
     (list pybind11
           python-astropy
           python-lsstdesc-coord
           python-numpy))
    (home-page "https://github.com/GalSim-developers/GalSim")
    (synopsis "Modular galaxy image simulation toolkit")
    (description
     "GalSim is software for simulating images of astronomical objects (stars,
 galaxies) in a variety of ways.")
    (license license:bsd-3)))

(define-public python-gammapy
  ;; To support python-regions@0.13+.
  (let ((commit "e3faf0d5749e9ff02f488d3d4d9e8776654d2732")
        (commit-date "2026-10-20")
        (release "2.1")
        (release-date "2026-04-02")
        (revision "1"))
  (package
    (name "python-gammapy")
    (version (git-version release revision commit))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gammapy/gammapy")
              (commit commit)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vmd0vmfd0f64bczy0grakp41p88a6c4s5kvvalnqs3hjprjmmni"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1892 passed, 831 skipped, 9 xfailed, 1 xpassed, 264 warnings
      #:test-flags
      #~(list "--durations=20"
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "--pyargs" "gammapy")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home-env
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "gammapy"))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-pytest-astropy
           python-pytest-xdist
           python-pyvo
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-click
           python-iminuit
           python-matplotlib
           python-numpy
           python-pydantic
           python-pyyaml
           python-regions
           python-scipy
           ;; [optional]
           python-healpy
           python-ipywidgets
           python-naima
           python-numba
           ;;python-psrecord    ;not packaged yet in Guix
           ;;python-ray         ;not packaged yet in Guix
           python-requests
           ;;python-sherpa      ;not packaged yet in Guix
           python-tqdm
           #;python-ultranest)) ;not packaged yet in Guix
    (home-page "https://gammapy.org")
    (synopsis "Gamma-ray astronomy in Python")
    (description
     "Gammapy is an Python package for gamma-ray astronomy built on Numpy,
Scipy and Astropy.  It is used as core library for the Science Analysis tools
of the Cherenkov Telescope Array (CTA), recommended by the
H.E.S.S. collaboration to be used for Science publications, and is already
widely used in the analysis of existing gamma-ray instruments, such as
@acronym{MAGIC, Major Atmospheric Gamma Imaging Cherenkov Telescopes}
@acronym{VERITAS, Very Energetic Radiation Imaging Telescope Array System} and
@acronym{HAWC, The High-Altitude Water Cherenkov Gamma-Ray Observatory}.")
    (license license:bsd-3))))

(define-public python-gatspy
  (package
    (name "python-gatspy")
    (version "0.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gatspy" version))
       (sha256
        (base32 "1gw2z6x8nikvnw2gkdl70gr81cwczd1pd7v8ry2kjn6k4kssrfav"))))
    (build-system pyproject-build-system)
    ;;TODO: Tests depends on Nose, report upstream.
    (arguments (list #:tests? #f))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astroml
           python-numpy
           python-scipy
           python-supersmoother))
    (home-page "https://github.com/astroml/gatspy")
    (synopsis "General tools for astronomical time series in Python")
    (description
     "This package provides general tools for astronomical time series in
Python.")
    (license license:bsd-2)))

(define-public python-ginga
  (package/inherit ginga
    (name "python-ginga")
    (inputs '())
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-packaging
           python-pillow
           python-puremagic
           python-pyyaml
           python-qtpy))))

(define-public python-gizmo-analysis
  (package
    (name "python-gizmo-analysis")
    (version "1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gizmo_analysis" version))
       (sha256
        (base32 "0ix41ms9fz5sd1v09khd5vcas64r4n48j1w4imblr4s8daxhwhxf"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;no tests
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-h5py
           python-matplotlib
           python-numpy
           python-scipy
           python-utilities-awetzel))
    (home-page "https://bitbucket.org/awetzel/gizmo_analysis")
    (synopsis "Read and analyze Gizmo simulations")
    (description
     "Python package for reading and analyzing simulations generated using
the Gizmo code, in particular, the FIRE cosmological simulations.")
    (license license:expat)))

(define-public python-glue-astronomy
  (package
    (name "python-glue-astronomy")
    (version "0.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/glue-viz/glue-astronomy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w4ligr0943yi6dia1qkfwkpdj8gp6mqxnkbz1gd61p9hwwm7paa"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 72 passed, 2 skipped, 8 deselected
      #:test-flags
      #~(list "--pyargs" "glue_astronomy"
              ;; XXX: See: <https://github.com/glue-viz/glue-astronomy/issues/117>.
              "-k" (string-join
                    ;; Not equal to tolerance rtol=1e-07, atol=0
                    (list "not test_from_spectrum1d[wcs3d]"
                          ;; ValueError: WCS is 1D but flux is
                          ;; multi-dimensional. Please specify
                          ;; spectral_axis_index.
                          "test_spectrum1d_2d_data[2]"
                          "test_spectrum1d_2d_data[3]"
                          ;; AssertionError: assert False
                          "test_identifier_casa"
                          ;; AttributeError: module 'numpy' has no attribute
                          ;; 'product'
                          "test_reader_casa"
                          "test_spectral_cube_io")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-mock
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-glue-core
           python-regions
           python-specreduce
           python-spectral-cube
           python-specutils))
    (home-page "https://github.com/glue-viz/glue-astronomy")
    (synopsis "Astronomy-specific plugins for glue")
    (description
     "The glue-astronomy plugin for glue provides a collection of
astronomy-specific functionality")
    (license license:bsd-3)))

(define-public python-glue-core
  (package
    (name "python-glue-core")
    (version "1.27.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/glue-viz/glue")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a0ycvnnm610jj75f07bi10f4riahvdzi1l59w32s5zzqxnhpqpn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1661 passed, 1 deselected, 6 xfailed, 1 xpassed, 35 warnings
      #:test-flags
      ;; XXX: This test is flaky, it can fail if the CI system is slow.
      #~(list "-k" "not test_combine_slices_hypot")))
    (native-inputs
     (list python-pytest
           python-pytest-mpl
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-dill
           python-echo
           python-fast-histogram
           python-h5py
           python-ipython
           python-matplotlib
           python-mpl-scatter-density
           python-numpy
           python-openpyxl
           python-pandas
           python-scipy
           python-shapely
           python-xlrd
           ;; [optional]
           python-astrodendro
           python-pillow
           python-pyavm
           python-scikit-image
           python-spectral-cube))
    (home-page "http://glueviz.org")
    (synopsis "Multidimensional data visualization project")
    (description
     "Glue is a python project to link visualizations of scientific datasets
across many files.")
    (license license:bsd-3)))

(define-public python-glue-geospatial
  (package
    (name "python-glue-geospatial")
    (version "0.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "glue-geospatial" version))
       (sha256
        (base32 "1mn71zqsrxlg9gp5czmvw5k523ddvwp42mlx6fqvm5ahw42yhqaj"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-mock
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-affine
           python-glue-core
           python-pyproj
           python-rasterio))
    (home-page "https://github.com/glue-viz/glue-geospatial")
    (synopsis "Glue plugin to support satellite imagery")
    (description
     "This package provides a Glue plugin for geospatial imagery.")
    (license license:bsd-3)))

(define-public python-glue-qt
  (package
    (name "python-glue-qt")
    (version "0.4.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/glue-viz/glue-qt")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02qpigz3vjlr0w3xvicd6g3mpczrd9bqn56sxyc0djgmrdz4486v"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 537 passed, 2 skipped, 17 deselected, 1 xfailed, 26 warnings
      #:test-flags
      ;; XXX: Tests fail with various pixel mismatches.
      #~(list "--ignore=glue_qt/viewers/image/tests/test_data_viewer.py"
              (string-append "--deselect=glue_qt/app/tests/"
                             "test_application.py::test_reset_session_terminal")
              (string-append "--deselect=glue_qt/app/tests/"
                             "test_application.py::test_open_session_terminal")
              (string-append "--deselect=glue_qt/plugins/dendro_viewer/tests/"
                             "test_data_viewer.py::TestDendrogramCommon::"
                             "test_session_round_trip")
              #$@(map (lambda (ls)
                        (string-append "--deselect=glue_qt/viewers/"
                                       (string-join ls "::")))
                      '(("common/tests/test_data_viewer.py"
                         "TestDataViewerScatter" "test_viewer_size")
                        ("common/tests/test_data_viewer.py"
                         "TestDataViewerImage" "test_viewer_size")
                        ("common/tests/test_data_viewer.py"
                         "TestDataViewerHistogram" "test_viewer_size")
                        ("histogram/tests/test_data_viewer.py"
                         "TestHistogramCommon" "test_session_round_trip")
                        ("profile/tests/test_data_viewer.py"
                         "TestProfileCommon" "test_session_round_trip")
                        ("scatter/tests/test_data_viewer.py"
                         "TestScatterCommon" "test_session_round_trip")
                        ("table/tests/test_data_viewer.py"
                         "test_table_widget")
                        ("table/tests/test_data_viewer.py"
                         "test_table_widget_session_no_subset")
                        ("table/tests/test_data_viewer.py"
                         "test_table_widget_session_filter")
                        ("image/tests/test_display_region_data.py"
                         "TestRegionScatterViewer" "test_link_first_then_add")
                        ("image/tests/test_display_region_data.py"
                         "TestRegionScatterViewer" "test_add_first_then_link")
                        ("image/tests/test_display_region_data.py"
                         "TestRegionScatterViewer" "test_subset")
                        ("image/tests/test_display_region_data.py"
                         "TestWCSRegionDisplay" "test_basics"))))
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             (substitute* "pyproject.toml"
               ;; ipython>=4.0,<9.0
               ((">=4.0,<9\\.0") ">=4.0"))))
          (add-before 'check 'prepare-x
            (lambda _
              (system "Xvfb &")
              (setenv "DISPLAY" ":0")
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-objgraph
           python-pytest
           python-setuptools
           python-setuptools-scm
           xorg-server-for-tests))
    (propagated-inputs
     (list python-astropy
           python-echo
           python-glue-core
           python-ipykernel
           python-ipython
           python-matplotlib
           python-numpy
           python-pvextractor
           python-qtconsole
           python-qtpy
           python-scipy))
    (home-page "http://glueviz.org")
    (synopsis "Multidimensional data visualization across files")
    (description "Multidimensional data visualization across files.")
    (license license:bsd-3)))

(define-public python-glue-vispy-viewers
  (package
    (name "python-glue-vispy-viewers")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/glue-viz/glue-vispy-viewers")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0wa6sgyvnmdgpb7h88nqz31wb11lf7v31a3bs91z5ncdxhq9sbvz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "glue_vispy_viewers"
              ;; XXX: Fatal Python error: Segmentation fault.
              "-k" "not test_vispy_widget")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'prepare-x
            (lambda _
              (system "Xvfb :99 -screen 0 1024x768x24 &")
              (setenv "DISPLAY" ":99.0")
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-mock
           python-objgraph
           python-pytest
           ;; python-pytest-faulthandler
           python-setuptools
           xorg-server-for-tests))
    (propagated-inputs
     (list python-echo
           python-glfw
           python-glue-core
           python-imageio
           python-matplotlib
           python-numpy
           python-pyopengl
           python-scipy
           python-vispy))
    (home-page "https://github.com/glue-viz/glue-vispy-viewers")
    (synopsis "Vispy-based viewers for Glue")
    (description
     "This package provides a Glue plugin which adds a 3D scatter plot viewer
and a 3D volume rendering viewer.")
    (license license:bsd-2)))

(define-public python-gw-sky
  (package
    (name "python-gw-sky")
    (version "0.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gw_sky" version))
       (sha256
        (base32 "0k2qgy6d443lgxb140w70q078hclaf2c1jl85czkzkmz77yiiblc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; See: <https://github.com/Hazboun6/gw_sky/issues/2>.
      ;;
      ;; 0.1.0 was released in 2023 and might be not compatible with some
      ;; function in Jupyter: subprocess.CalledProcessError: Command
      ;; '['jupyter', 'nbconvert', <...>
      #~(list "--deselect=tests/test_notebooks.py::test_pta_smbbh")))
    (native-inputs
     (list python-pytest
           python-healpy
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://github.com/Hazboun6/gw_sky")
    (synopsis "Gravitational wave signals visualization tool")
    (description
     "Python package for making visuals of gravitational wave signals,
specifically pulsar timing array signals.")
    (license license:expat)))

(define-public python-gwcs
  (package
    (name "python-gwcs")
    (version "1.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gwcs" version))
       (sha256
        (base32 "0jhizh8m2bd8hcq4biinnya0xfl62rg0cix0jhyl7x7slaq87k67"))))
    (build-system pyproject-build-system)
    ;; tests: 1061 passed, 12 skipped, 10 warnings
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-pyyaml
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-astropy
           python-asdf-wcs-schemas
           python-astropy
           python-numpy
           python-scipy))
    (home-page "https://gwcs.readthedocs.io/en/latest/")
    (synopsis "Generalized World Coordinate System")
    (description "Generalized World Coordinate System (GWCS) is an Astropy
affiliated package providing tools for managing the World Coordinate System of
astronomical data.

GWCS takes a general approach to the problem of expressing transformations
between pixel and world coordinates.  It supports a data model which includes
the entire transformation pipeline from input coordinates (detector by
default) to world coordinates.")
    (license license:bsd-3)))

(define-public python-gwdatafind
  (package
    (name "python-gwdatafind")
    (version "2.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.ligo.org/computing/gwdatafind/client")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jhmywnk3nydczzn6byvba6iajc2afasrbmkvw589fvz8ivpi33w"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-requests-mock python-setuptools))
    (propagated-inputs
     (list python-igwn-auth-utils python-igwn-segments))
    (home-page "https://gwdatafind.readthedocs.io")
    (synopsis "GWDataFind data discovery client")
    (description
     "The GWDataFind service allows users to query for the location of
Gravitational-Wave Frame (GWF) files containing data from the current
gravitational-wave detectors.")
    (license license:lgpl3+)))

(define-public python-gwosc
  (package
    (name "python-gwosc")
    (version "0.8.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.ligo.org/gwosc/client")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "091gq798br7n38xwc6cchgdqh90ffwbigcpm0icqhhnaca894l36"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 42 passed, 68 deselected
      #:test-flags
      #~(list "-m" "not remote"
              #$@(map (lambda (test) (string-append "--deselect=gwosc/tests/"
                                                    test))
                      '("test_apiv1.py::test_fetch_filtered_events_json_local"
                        "test_apiv1.py::test_fetch_filtered_events_json_bad_local"
                        "test_datasets.py::test_query_events_local")))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-pytest-socket
           python-responses
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs (list python-requests python-tenacity))
    (home-page "https://gwosc.readthedocs.io")
    (synopsis
     "Python interface to the Gravitational-Wave Open Data Center archive")
    (description
     "The gwosc package provides an interface to querying the open data
releases hosted on https://gwosc.org from the GEO, LIGO, and Virgo
gravitational-wave observatories.")
    (license license:expat)))

(define-public python-halo-analysis
  (package
    (name "python-halo-analysis")
    (version "1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "halo_analysis" version))
       (sha256
        (base32 "05jcfjsjq9924n0xqaz96i24hczxl2aj2xpd0yiv6mdcqygxap5i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f          ;no tests in PyPI or Git
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-h5py
           python-matplotlib
           python-numpy
           python-scipy
           python-utilities-awetzel))
    (home-page "https://bitbucket.org/awetzel/halo_analysis/src/master/")
    (synopsis "Read and analyze halo/galaxy catalogs")
    (description
     "This package implements a functionality to read and analyze halo/galaxy
 catalogs (generated from Rockstar or AHF) and merger trees (generated from
ConsistentTrees).")
    (license license:expat)))

(define-public python-halotools
  (package
    (name "python-halotools")
    (version "0.9.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "halotools" version))
       (sha256
        (base32 "1zwa2pbfk944kf415s3bdyq4cql9alicls56dw82gvwd8mkg9567"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "halotools"))))))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-beautifulsoup4
           python-h5py
           python-numpy
           python-requests
           python-scipy))
    (home-page "http://halotools.rtfd.org/")
    (synopsis "N-body simulations and constrain models of cosmology evolution")
    (description
     "Halotools is a specialized python package for building and testing
models of the galaxy-halo connection, and analyzing catalogs of dark matter
halos.  The core feature of Halotools is a modular platform for creating mock
universes of galaxies starting from a catalog of dark matter halos obtained
from a cosmological simulation.")
    (license license:bsd-3)))

(define-public python-hapiclient
  (package
    (name "python-hapiclient")
    (version "0.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hapi-server/client-python")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1frh5ihvzdm0hw6xk38a28w9x7l6r5j5a4nhj2r9ghjf65pwvy41"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Tests require access to:
      ;; http://hapi-server.org/servers/TestData/xhapi
      ;; http://hapi-server.org/servers/TestData2.0/hapi
      #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-isodate
           python-joblib
           python-numpy
           python-pandas
           python-urllib3))
    (home-page "https://github.com/hapi-server/client-python")
    (synopsis "Interface to Heliophysics data server API")
    (description
     "This package provides an interface to @acronym{Heliophysics Application
Programmer’s Interface, HAPI} data server API.")
    (license license:bsd-3)))

(define-public python-hasasia
  (package
    (name "python-hasasia")
    (version "1.2.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hasasia" version))
       (sha256
        (base32 "0vs3935c9cqwp44dycxfsv4p9q4zbw8i5z3946928yy0nqmj1aw7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          ;; trapz is removed in NumPy 2.4.6, and is now called trapezoid.
          (add-after 'unpack 'numpy-compatibility
            (lambda _
              (substitute* (find-files "." ".\\py$")
                (("np.trapz\\(") "np.trapezoid(")))))))
    (native-inputs
     (list python-pytest python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-scipy))
    (home-page "https://github.com/Hazboun6/hasasia")
    (synopsis "Pulsar timing array sensitivity curves calculation in Python")
    (description
     "This package provides a Python package to calculate gravitational-wave
sensitivity curves for pulsar timing arrays.

Features:
@itemize
@item pulsar transmission functions
@item inverse-noise-weighted transmission functions
@item individual pulsar sensitivity curves
@item pulsar timing array sensitivity curves as characteristic strain, strain
sensitivity or energy density
@item power-law integrated sensitivity curves
@item sensitivity sky maps for pulsar timing arrays
@end itemize")
    (license license:expat)))

(define-public python-hdecompose
  (package
    (name "python-hdecompose")
    (version "0.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hdecompose" version))
       (sha256
        (base32 "1dg07zzpvha95dwk4wmm3lhh4ihbmlayhshlgzirrjykv9dak1zd"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;no tests
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/kyleaoman/Hdecompose")
    (synopsis "Decomposition of hydrogen into neutral/ionized and atomic/molecular")
    (description
     "This package implements functionality for decomposition of Hydrogen
content of simulation particles into neutral/ionized and atomic/molecular.
Implementations of @url{https://iopscience.iop.org/article/10.1086/505417,
Blitz & Rosolowsky (2006) and Rahmati et al (2013)}.")
    (license license:gpl3)))

(define-public python-healpy
  (package
    (name "python-healpy")
    (version "1.20.1")
    (source
     (origin
       (method url-fetch)
       ;; TODO: PyPI bundles CFITSIO and HEALPix sources, and it's not picking
       ;; up the ones from Guix, build from Git and unbundle them.
       (uri (pypi-uri "healpy" version))
       (sha256
        (base32 "1zhp0ysdyz9bhk00p8fvm7wa01dlc6331f27863cpxh9zpd060h0"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags #~(list "--pyargs" "healpy")))
    (native-inputs
     (list nss-certs-for-test
           pkg-config
           python-cython
           python-pytest
           python-pytest-astropy-header
           python-pytest-cython
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list cfitsio
           healpix-cxx
           libsharp))
    (propagated-inputs
     (list python-astropy
           python-numpy
           ;; [optional]
           python-matplotlib
           python-scipy))
    (home-page "http://healpy.readthedocs.org/")
    (synopsis "Healpix tools package for Python")
    (description
     "healpy is a Python package to handle pixelated data on the sphere.  It
is based on the Hierarchical Equal Area isoLatitude Pixelization (HEALPix)
scheme and builds with the HEALPix C++ library.")
    (license license:gpl2+)))

;; Deprecated on <2026-0815>.
(define-public python-healpy-1.19 python-healpy)

(define-public python-hendrics
  (package
    (name "python-hendrics")
    (version "8.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hendrics" version))
       (sha256
        (base32 "1hf5xydbrw4yjpi2pmknrj35cqc14rinh96da47425ki2is1c72n"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(map (lambda (test) (string-append "--deselect="
                                           "hendrics/tests/test_efsearch.py"
                                           test))
             ;; Network access is required to download test data.
             (list "::TestEFsearch::test_get_TOAs"
                   "::TestEFsearch::test_get_TOAs_template"
                   "::TestEFsearch::test_accelsearch_deorbit"))))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-pyparsing
           python-pyyaml
           python-scipy
           python-stingray
           python-tqdm
           ;; [optional]
           python-h5py
           python-imageio
           python-netcdf4
           python-numba
           python-pandas
           python-pint-pulsar
           ;; python-pyfftw      ;not packaged yet in Guix
           python-pyyaml
           python-scikit-image))
    (home-page "https://hendrics.stingray.science")
    (synopsis "High ENergy Data Reduction Interface from the Command Shell")
    (description
     "This package provides a set of command-line scripts based on Stingray is
designed to do correctly and fairly easily a quick-look (spectral-) timing
analysis of X-ray data.  Among the features already implemented are power
density and cross spectra, time lags, pulsar searches with the Epoch folding
and the Z_n^2 statistics, color-color and color-intensity diagrams,
rms-energy, lag-energy, covariance-energy spectra.")
    (license license:bsd-3)))

(define-public python-hierarc
  (package
    (name "python-hierarc")
    ;; Latest commit works with AstroPy 7 and NumPy 2.
    (properties '((commit . "6c33217a49c69b9c132280e83b9c6be185a3b94c")
                  (revision . "0")))
    (version (git-version "1.2.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sibirrer/hierArc")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lz3w8san0n3p0hkid4g6jfr5703wcmzvd08h76z15k0w9qpf1wn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Some tests are computation intensive and not thread safe, failing
      ;; during parallel invocation:
      ;;   109 passed, 32 deselected, 43 warnings in 634.59s
      #~(list "--durations" "5"
              ;; AttributeError: 'LambdaCDM' object has no attribute '_Ok0'.
              "-k" (string-join
                    (list "not test_cosmo_instance"
                          "test_kde_likelihood_integration"
                          "test_log_likelihood"
                          "test_mcmc_emcee"
                          "test_sne_likelihood_integration")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;;  RuntimeError: cannot cache function 'rotate': no locator
              ;;  available for file '<...>/lenstronomy/Util/util.py'.
              (setenv "NUMBA_CACHE_DIR" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy-7
           python-emcee
           python-h5py
           python-lenstronomy
           python-matplotlib
           python-mpmath
           python-numpy
           python-pandas
           python-scikit-learn
           python-scipy))
    (home-page "https://github.com/sibirrer/hierarc")
    (synopsis "Hierarchical analysis of strong lensing systems")
    (description
     "This package implements functionality for hierarchical analysis of
strong lensing systems to infer lens properties and cosmological parameters
simultaneously.  It allows fitting lenses with measured time delays, imaging
information, kinematics constraints and standardizable magnifications with
parameters described on the ensemble level.")
    (license license:bsd-3)))

(define-public python-hissw
  (package
    (name "python-hissw")
    (version "2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/wtbarnes/hissw")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fcd4m7m34g7b6higdxy58aw7dbjqh7wfzn82zv72vzy4rayi1qc"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;they need local installation of IDL
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-jinja2
           python-scipy))
    (home-page "https://github.com/wtbarnes/hissw")
    (synopsis "Seamlessly integrate SSWIDL code into Python workflow")
    (description
     "@code{hissw} (hiss (like a snake) + @url{http://www.lmsal.com/solarsoft/,
@acronym{SSW, SolarSoftware }}) is a (VERY) lightweight (~1 file) Python
package that helps one to write IDL scripts (either inline or in a separate
file) which use your installed SSW packages and return the results to local
Python namespace.  @code{hissw} uses @code{Jinja2} templates to generate SSW
startup scripts and then runs IDL code using @code{subprocess}, i.e. the
shell.  Jinja2 syntax may be used to inject arguments from Python into IDL.
The results are then saved to a file and then loaded back in using the amazing
@code{readsav()} function in
@url{https://docs.scipy.org/doc/scipy-0.14.0/reference/generated/scipy.io.readsav.html,
scipy.io}.")
    (license license:expat)))

(define-public python-holodeck
  (package
    (name "python-holodeck")
    (version "1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/nanograv/holodeck")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yf7fqfpcbpy1j6ikg6x9f14r978v7pb1yrrbgvqnqvbvqckhish"))
       (patches
        ;; Taken from pull request 122
        (search-patches "python-holodeck-cython-3-compat.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 70 passed, 1 deselected, 15 warnings
      ;; XXX: Tests may take up to 3375.23s (0:56:15)
      #:test-flags
      #~(list (string-append "--deselect=holodeck/discrete/tests/"
                             "test_evolution.py::"
                             "Test_Composite_Hardening::test_basics_circ"))))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-cosmopy
           python-emcee
           python-george
           python-h5py
           python-hasasia
           python-healpy
           python-ipywidgets
           python-kalepy
           python-matplotlib
           python-numpy
           python-psutil
           python-schwimmbad
           python-scipy
           python-sympy
           python-tqdm))
    (home-page "https://holodeck-gw.readthedocs.io/en/main/")
    (synopsis "MBH Binary Population Synthesis for Gravitational Wave Calculations")
    (description
     "This package provides a comprehensive framework for @acronym{Massive
Black Hole,MBH} binary population synthesis.  The framework includes modules
to perform population synthesis using a variety of methodologies from
semi-analytic models, to cosmological hydrodynamic simulations, and even
observationally-derived galaxy merger catalogs.")
    (license license:expat)))

(define-public python-hvpy
  (package
    (name "python-hvpy")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hvpy" version))
       (sha256
        (base32 "0bly1bgp0axxhzzf5imqsgmms41z8cxbjahxsibvb55dk94gwig6"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; Requires HTTP(S) access to api.beta.helioviewer.org
    (native-inputs
     (list python-pytest python-pytest-astropy python-setuptools))
    (propagated-inputs
     (list python-pydantic
           python-pydantic-settings
           python-requests))
    (home-page "https://helioviewer.org/")
    (synopsis "Helioviewer Python API Wrapper")
    (description "@code{hvpy} is a Python API wrapper around the formal
@url{Helioviewer API, https://api.helioviewer.org/docs/v2/}.")
    (license license:bsd-2)))

(define-public python-irispy-lmsal
  (package
    (name "python-irispy-lmsal")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/LM-SAL/irispy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x9gbc9yq8y3fk74lr1cjgarxa1knv1qri76z176dxfms3mvhdsl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 281 passed, 1 skipped, 15 deselected
      #:test-flags
      ;; Skip one test reqruiting optional python-rsliding.
      #~(list (string-append "--deselect=irispy/utils/tests/"
                             "test_cosmic_rays.py"
                             "::test_remove_cosmic_rays_rsliding")
              ;; Specters comparison is not equal.
              (string-append "--deselect=irispy/io/tests/test_spectrograph.py"
                             "::test_raster_all_files_read_spectrograph_lvl2"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list ffmpeg
           python-pooch
           python-pytest-astropy
           python-pytest-mpl
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-dask
           python-dkist
           python-gwcs
           python-mpl-animators
           python-ndcube
           python-pandas
           python-scipy
           python-sunpy
           python-sunraster
           ;; [optional]
           python-astroscrappy
           python-colorsynth
           ;; python-rsliding   ;not packaged yet in Guix
           python-fiasco))
    (home-page "https://iris.lmsal.com/")
    (synopsis "Tools to read and analyze data from the IRIS solar-observing satellite")
    (description
     "This package provides tools to read and analyze data from the
@acronym{IRIS, Interface Region Imaging Spectrograph} solar-observing
satellite.")
    (license license:bsd-3)))

(define-public python-jplephem
  (package
    (name "python-jplephem")
    (version "2.24")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/brandon-rhodes/python-jplephem")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z4nhf5fq0hsyxfkbbxdyi2z2ip79qj3bnwn015rysmh6xiqa5w6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 51 run, 14 skipped
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-failing-tests
            ;; See:
            ;; <https://github.com/brandon-rhodes/python-jplephem/issues/65>.
            (lambda _
              (substitute* "ci/test.py"
                (("def test_excerpt_command")
                 "def __off_test_excerpt_command"))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-directory-excursion "ci"
                  (invoke "python" "-m" "unittest" "test"))))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/brandon-rhodes/python-jplephem")
    (synopsis "Python version of NASA DE4xx ephemerides")
    (description
     "@code{skyfield} computes positions for the stars, planets, and
satellites in orbit around the Earth.  Its results should agree with the
positions generated by the United States Naval Observatory and their
Astronomical Almanac to within 0.0005 arcseconds (half a @emph{mas} or
milliarcsecond).")
    (license license:expat)))

(define-public python-jwst
  (package
    (name "python-jwst")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/jwst")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05n44jmw4ddgsjha5x0hazsi7yqlm0xqr81yky49q34i1z2q5k9c"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Replace reference to external configobj.
            (substitute* (find-files "." "\\.py$")
              (("from astropy.extern import configobj")
               "import configobj")
              (("from astropy.extern.configobj import validate")
               "import validate")
              (("from astropy.extern.configobj.configobj import ")
               "from configobj import ")
              (("from astropy.extern.configobj.validate import ")
               "from validate import "))))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Tests require access to https://jwst-crds-pub.stsci.edu server
      ;; for getting data sets.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             (substitute* "pyproject.toml"
               (("asdf>=5.1,<6") "asdf")
               (("stpipe>=1.0.0,<2") "stpipe")))))))
    (native-inputs
     (list python-ci-watson
           python-pysiaf
           python-pytest
           python-pytest-doctestplus
           python-requests-mock
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-bayesicfitting
           python-crds-minimal
           python-drizzle
           python-gwcs
           python-jsonschema
           python-numpy
           python-packaging
           python-photutils
           python-pyparsing
           python-requests
           python-scikit-image
           python-scipy
           python-spherical-geometry
           python-stcal
           python-stdatamodels
           python-stpipe
           python-stsci-imagestats
           python-synphot
           python-tweakwcs
           python-wiimatch
           ;; [optional]
           python-jplephem
           python-pysiaf))
    (home-page "https://jwst-pipeline.readthedocs.io/en/latest/")
    (synopsis "Science observations from the James Webb Space Telescope")
    (description
     "This package provides an access to the JWST Science Calibration Pipeline
processes data from all JWST instruments and observing modes by applying
various science corrections sequentially, producing both fully-calibrated
individual exposures and high-level data products (mosaics, extracted spectra,
etc.).")
    (license license:bsd-3)))

(define-public python-jwst-backgrounds
  (package
    (name "python-jwst-backgrounds")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "jwst_backgrounds" version))
       (sha256
        (base32 "14m1a6z884vg2n5ndwwhpnzpb5h28hh58a53dfjwwbjakwmixb0p"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; no tests in PyPI tarball, tests require networking
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-healpy
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://github.com/spacetelescope/jwst_backgrounds")
    (synopsis "Retrieve and plot JWST background information")
    (description
     "This package provides a a simple program to predict the levels of
background emission in JWST observations, for use in proposal planning.

It accesses a precompiled background cache prepared by Space Telescope Science
Institute.  The background cache is hosted by the Mikulski Archive for Space
Telescopes (MAST), so you need internet access to run the tool with the remote
cache.  It is possible to download the full background cache to your local
machine.")
    (license license:bsd-3)))

(define-public python-jwst-reffiles
  (package
    (name "python-jwst-reffiles")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "jwst_reffiles" version))
       (sha256
        (base32 "1dlw955cw49qczdmimglmlcbal8vd3wbv5j48ckllvjgd59pwr3s"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; One test fails with error: FileNotFoundError: [Errno 2] No such file
      ;; or directory.
      #:test-flags #~(list "-k" "not test_calib_prep_steps")))
    (native-inputs
     (list python-pytest))
    (propagated-inputs
     (list python-astropy
           python-jwst
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://github.com/spacetelescope/jwst_reffiles")
    (synopsis "Tool for JWST's CRDS-formatted reference files creation")
    (description
     "This package provides a tool to create @acronym{Calibration References
Data System,CRDS}-formatted reference files for @acronym{James Webb Space
Telescope,JWST} from a set of input dark current files and a set of flat field
files.")
    (license license:bsd-3)))

(define-public python-kanon
  (package
    (name "python-kanon")
    ;; 0.6.6 was released in 2022 which does not support Astropy 7+ and
    ;; NumPy2, try to use the latest commit providing some compatibilities,
    ;; see: <https://github.com/ALFA-project-erc/kanon/issues/149>,
    ;;      <https://github.com/ALFA-project-erc/kanon/issues/156>.
    (properties '((commit . "16aca8d7027937044b0b34942968cb2fee630cad")
                  (revision . "0")))
    (version (git-version "0.6.6"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ALFA-project-erc/kanon")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d6dvlllpga0d6l5bm3hmwsx4z5qay0dd0h7xn209kgn0369rryc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 151 passed, 11 deselected, 220 warnings
      #:test-flags
      #~(list "--ignore=examples/"
              "--ignore=kanon/tables/__init__.py"
              "--ignore=kanon/tables/htable.py"
              #$@(map (lambda (test) (string-append "--deselect=kanon/"
                                                    test))
                      ;; XXX: Errors in tests is indication of NumPy2 issues,
                      ;; upstream is not responsive, try to fix them in the
                      ;; package.
                      (list
                       ;; ValueError: Unable to avoid copy while creating an
                       ;; array as requested.
                       "tables/tests/test_hcolumn.py::TestHColumn::test_init"
                       "tables/tests/test_hcolumn.py::TestHColumn::test_astype"
                       "tables/tests/test_hcolumn.py::TestHColumn::test_truncable"
                       ;;  ValueError: First and last rows must not be masked
                       "tables/tests/test_htable.py::test_fill"
                       ;; Network access is required
                        "tables/tests/test_htable_reader.py::test_get_number_of_cells"
                        ;; ValueError: The truth value of an array with more
                        ;; than one element is ambiguous. Use a.any() or
                        ;; a.all()
                        "tests/test_based_htable.py::test_read"
                        ;; assert False
                        "tests/test_based_htable.py::test_quantity"
                        ;; AttributeError: 'int' object has no attribute
                        ;; 'truncate'
                        "units/tests/test_quantity.py::TestQuantity::test_attribute_forwarding"
                        ;; AttributeError: 'numpy.ndarray' object has no
                        ;; attribute 'equals'
                        "units/tests/test_quantity.py::TestQuantity::test_shifting"
                        "units/tests/test_quantity.py::TestQuantity::test_init_basedquantity")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-astropy-7-compatibility
            (lambda _
              (substitute* "kanon/units/radices.py"
                (("from astropy\\.units.core import Unit, .*")
                 (string-append
                  "from astropy.units.core import Unit, UnitBase\n"
                  "from astropy.units.errors import UnitTypeError\n")))))
          (add-before 'check 'prepare-test-environment
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list git-minimal/pinned
           nss-certs-for-test
           python-poetry-core
           python-poetry-dynamic-versioning
           python-pytest
           python-pytest-astropy
           python-requests-mock))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-pandas-2
           python-requests
           python-scipy
           ;; [optional]
           python-ipykernel
           python-papermill))
    (home-page "https://dishas.obspm.fr")
    (synopsis "History of astronomy")
    (description "This package provides a history of astronomy library.
Current Features:
@itemize
@item define standard positional numeral systems with standard arithmetics
(BasedReal)
@item set your own precision contexts and algorithms on arithmetical
operations (PrecisionContext)
@item keep track of all operations
@item build or import ancient astronomical tables
@item perform arithmetical and statistical operations
@item support for BasedReal values
@item define new calendar types
@item date conversions
@item collection of mathematical models used for all kinds of geocentric
astronomical tables
@end itemize")
    (license license:bsd-3)))

(define-public python-lenstronomy
  (package
    (name "python-lenstronomy")
    (version "1.13.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lenstronomy/lenstronomy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17kb3la02rdbkx8n1vdgr9b7yizahcx2hli56flsv4pnvnp6q6kx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1499 passed, 42423 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; TypeError: SparseSolverBase.__init__() got an unexpected
              ;; keyword argument 'num_iter_lens'
              "--ignore=test/test_ImSim/test_image_model_pixelbased.py"
              #$@(map (lambda (ls) (string-append "--deselect=test/"
                                                  (string-join ls "::")))
                      ;; TypeError: SLIT_Starlets.function_2d() got an
                      ;; unexpected keyword argument 'n_pix_x'
                      '(("test_Sampling/test_likelihood.py"
                         "TestLikelihoodModule"
                         "test_pixelbased_modelling")
                        ;; Arrays are not almost equal to <...> decimals <...>.
                        ("test_Sampling/test_Likelihoods/test_position_likelihood.py"
                         "TestPositionLikelihood"
                         "test_multiplane_position_likelihood")
                        ("test_Workflow/test_tracer_model_fit.py"
                         "TestTracerModelFit" "test_run_fit")
                        ;; AttributeError: 'FileFinder' object has no
                        ;; attribute 'find_module'.  See:
                        ;; <https://github.com/lenstronomy/lenstronomy/issues/845>.
                        ("test_Util/test_package_util.py"
                         "test_short_and_laconic")
                        ;; TypeError: FLRW.angular_diameter_distance() got some
                        ;; positional-only arguments passed as keyword
                        ;; arguments: 'z'
                        ("test_Cosmo/test_cosmo_interp.py" "TestCosmoInterp"
                         "test_angular_diameter_distance")
                        ("test_Cosmo/test_cosmo_interp.py" "TestCosmoInterp"
                         "test_angular_diameter_distance_array")
                        ("test_Cosmo/test_lens_cosmo.py" "TestLensCosmo"
                         "test_beta_double_source_plane")
                        ("test_Cosmo/test_lens_cosmo.py" "TestLensCosmo"
                         "test_theta_E_power_law_scaling")
                        ("test_LensModel/test_Solver/test_lens_equation_solver.py"
                         "TestLensEquationSolver" "test_lens_equation_scaling")
                        ("test_LensModel/test_lens_model.py" "TestLensModel"
                         "test_change_source_redshift")
                        ("test_Sampling/test_likelihood.py"
                         "TestLikelihoodModule"
                         "test_multi_source_redshift_likelihood"))))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; Tests try to search for JSON in "path = os.getcwd()" and fail
              ;; with error:
              ;;
              ;; FileNotFoundError: [Errno 2] No such file or directory:
              ;; '/tmp/<...>/source/coolest_template.json'
              (for-each (lambda (file) (copy-file file (basename file)))
                        (find-files "test/test_Util/test_COOLEST"
                                    "(\\.json|\\.fits)$")))))))
    (native-inputs
     (list python-cobaya
           python-colossus
           python-coolest
           python-emcee
           ;; python-nestcheck     ;unmaintained, incompatible with NumPy 2.4.6
           ;; python-pymultinest   ;depends on MultiNest
           python-pytest
           ;; python-starred-astro ;depends on python-jax
           python-nautilus-sampler
           python-dynesty
           python-pytest-xdist
           python-setuptools
           python-slitronomy
           python-zeus-mcmc))
    (propagated-inputs
     (list python-astropy
           python-configparser
           python-corner
           python-h5py
           python-matplotlib
           python-mpmath
           python-multiprocess
           python-numba
           python-numpy
           python-pyxdg
           python-pyyaml
           python-schwimmbad
           python-scikit-image
           python-scikit-learn
           python-scipy))
    (home-page "https://github.com/lenstronomy/lenstronomy")
    (synopsis "Multi-purpose lens modeling software")
    (description
     "@code{lenstronomy} is a multi-purpose software package to model strong
gravitational lenses.  @code{lenstronomy} finds application for time-delay
cosmography and measuring the expansion rate of the Universe, for quantifying
lensing substructure to infer dark matter properties, morphological
quantification of galaxies, quasar-host galaxy decomposition and much more.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure
;; size. Tests are left out in the main package to slim down native-inputs.
(define-public python-lenstronomy-minimal
  (package/inherit python-lenstronomy
    (name "python-lenstronomy-minimal")
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))))

(define-public python-lephare
  (package
    (name "python-lephare")
    (version "0.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lephare-photoz/lephare")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0z2q0ccxws02hz94di9zvps0g4ixa0gksg2b9jwa0l7qifg95x9j"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Network access is required to reach <http://svo2.cab.inta-csic.es>.
      #~(list (string-append "--deselect=tests/lephare/test_data_retrieval.py"
                             "::test_get_auxiliary_data")
              "--deselect=tests/lephare/test_filter.py::test_filtersvc")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'symlink-pybind11
            (lambda _
              (rmdir "extern/pybind11")
              (symlink
               #+(package-source (this-package-native-input "pybind11"))
               (string-append (getcwd) "/extern/pybind11"))))
          (add-before 'sanity-check 'set-HOME
            (lambda _ (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list cmake-minimal
           pybind11
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-platformdirs
           python-pooch
           python-requests
           python-scipy
           python-wurlitzer))
    (home-page "https://lephare.readthedocs.io/en/latest/")
    (synopsis "Photometric redshift estimator")
    (description
     "LePHARE is a code for estimating galaxy redshifts and physical parameters
using template fitting.")
    (license license:expat)))

(define-public python-libstempo
  (package
    (name "python-libstempo")
    (version "2.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "libstempo" version))
       (sha256
        (base32 "0408g761w9i0kg69b72y4lnpz5sa8bzd0zayi73q6wkry8lh7ymq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-tempo2-search-paths
            (lambda _
              (let* ((tempo2 #$(this-package-input "tempo2"))
                     (tempo2-runtime (string-append tempo2 "/share/runtime")))
                (setenv "TEMPO2_PREFIX" tempo2)
                (setenv "TEMPO2" tempo2-runtime)))))))
    (native-inputs
     (list python-cython
           python-numpy
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list tempo2))
    (propagated-inputs
     (list python-astropy
           python-ephem
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://github.com/vallis/libstempo")
    (synopsis "Python wrapper for tempo2")
    (description
     "This package provides a Python wrapper for tempo2 - a high precision
pulsar timing tool.")
    (license license:expat)))

(define-public python-linetools
  (package
    (name "python-linetools")
    (version "0.3.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "linetools" version))
       (sha256
        (base32 "1nljcaz0r60wvsy5dwb040wll2dd764dvib5xzkpc59cbw5lz85h"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; AttributeError: `np.string_` was removed in the NumPy 2.0
      ;; release. Use `np.bytes_` instead.
      #~(list "--deselect=linetools/tests/test_init_absline.py::test_dicts"
              "--deselect=linetools/tests/test_init_emissline.py::test_dicts")))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-ipython
           python-matplotlib
           python-numpy
           python-pyyaml
           python-qtpy
           python-scipy))
    (home-page "http://linetools.readthedocs.org/")
    (synopsis "Quasar and galaxy spectra 1-D analysis tool")
    (description
     "This package implements a functionality for analysing absorption and
emission lines in 1-D spectra, especially galaxy and quasar spectra.")
    (license license:bsd-3)))

(define-public python-lofar-h5plot
  (package
    (name "python-lofar-h5plot")
    (version "2.9.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tikk3r/lofar-h5plot")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mp018qcdcq3vvgv7p2lf8dqb4mrpf6yc5hb20gfl500bzpg9v9d"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; no tests provided
    (native-inputs
     (list python-cython
           python-setuptools))
    (propagated-inputs
     (list python-losoto
           python-matplotlib
           python-numpy
           python-pyqt
           python-pyqt5-sip))
    (home-page "https://github.com/tikk3r/lofar-h5plot")
    (synopsis "GUI for plotting H5Parms produced during LOFAR calibration")
    (description
     "H5plot is a small GUI to view the solutions in an H5parm interactively.
It is a spiritual successor to @code{ParmDBplot} for quickly reviewing gain
solutions generated by NDPPP.")
    (license license:gpl3)))

(define-public python-lofar-parameterset
  (package
    (name "python-lofar-parameterset")
    (version "1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lofar_parameterset" version))
       (sha256
        (base32 "059k9kvv0rfg1npc75mrr8qa3k8x7h0572jvfzbm5w66qx5jy0nh"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (home-page "https://git.astron.nl/lofar2.0/lofar_pyparameterset")
    (synopsis "Minimal Python implementation of the LOFAR ParameterSet")
    (description
     "This package contains a pure-python drop-in replacement for the Python
wrapper around the original LOFAR ParameterSet that is written in C++.  It
supports only the basic features of the original.")
    (license license:gpl3+)))

(define-public python-losoto
  (package
    (name "python-losoto")
    (version "2.7.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/revoltek/losoto")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09z1zfi9aisj289jniqyy5ls7x4zy0pjry3zaagng1b82lfj49qc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 19 failed, 23 passed, 53 warnings
      ;; XXX: See: <https://github.com/revoltek/losoto/issues/186>.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             (substitute* "pyproject.toml"
               ;; XXX: See: <https://github.com/revoltek/losoto/issues/187>.
               (("progressbar") "progressbar2")))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-casacore
           python-lofar-parameterset
           python-matplotlib
           python-numpy
           python-progressbar2
           python-scipy
           python-tables))
    (home-page "https://github.com/revoltek/losoto")
    (synopsis "LOFAR Solution Tool")
    (description
     "This package provides a @acronym{Low-Frequency Array,
@url{http://www.lofar.org/, LOFAR}} a large radio telescope Solution Tool.")
    (license license:gpl3)))

(define-public python-lscsoft-glue
  (package
    (name "python-lscsoft-glue")
    (version "4.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.ligo.org/lscsoft/glue")
              (commit (string-append "glue-release-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0902fb4xvck5xd2ds0qm0ff8224gcrp52fh1h54b6miyyd7d9znq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:build-backend "setuptools.build_meta"
      ;; XXX: Missing optional dependency - lalsuite (long journey).
      #:tests? #f))
    (native-inputs
     (list ;; python-lalsuite                         ;not packed yet in Guix
           python-pytest
           python-setuptools))
    (propagated-inputs (list python-igwn-segments))
    (home-page "https://lscsoft.docs.ligo.org/glue/")
    (synopsis "Grid LSC User Environment")
    (description
     "LSCSoft-GLUE is a collection of utilities for running data analysis
pipelines for online and offline analysis as well as accessing various grid
utilities.")
    (license license:gpl2+)))

(define-public python-lsstdesc-coord
  (package
    (name "python-lsstdesc-coord")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/LSSTDESC/Coord")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1r3igmdj4yigpayk3j609030jkx5ba9x0l4mryn0aj9jh6x4pmkh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              ;; See: <https://github.com/LSSTDESC/Coord/issues/21>.
              (substitute* "requirements.txt"
                (("future") "")))))))
    (native-inputs
     (list python-astropy-minimal
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/LSSTDESC/Coord")
    (synopsis "Angles and celestial coordinates handling in Python")
    (description
     "This package provides a similar in functionality to the
@code{astropy.coordinates} module, but with more of an emphasis on efficiency.
Some functions are more than 100 times faster than the corresponding
functionality in astropy.  On the other hand, the API is somewhat more
restrictive than the API used by astropy, so the appropriate module to use
will depend on your needs.")
    (license license:expat)))

(define-public python-madrigalweb
  (package
    (name "python-madrigalweb")
    (version "3.3.8")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "madrigalweb" version))
       (sha256
        (base32 "0pcvm82d1bw93kzr9rl2mkk8mgcmdyb8a21yvjjq0jcis0hwdd9y"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))    ;network access is required
    (native-inputs
     (list python-setuptools))
    (home-page "https://cedar.openmadrigal.org")
    (synopsis "Python Madrigal Remote API")
    (description
     "@code{madrigalWeb} is a pure Python module to access data from any
@url{https://cedar.openmadrigal.org/, Madrigal} database.

Madrigal is an upper atmospheric science database used by groups throughout
the world.  Madrigal is a robust, World Wide Web based system capable of
managing and serving archival and real-time data, in a variety of formats,
from a wide range of upper atmospheric science instruments.  Data at each
Madrigal site is locally controlled and can be updated at any time, but shared
metadata between Madrigal sites allow searching of all Madrigal sites at once
from any Madrigal site.")
    (license license:expat)))

(define-public python-mapsims
  (package
    (name "python-mapsims")
    (version "2.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/galsci/mapsims")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w3vslss6aal1ll91pvg23r9f6l63jhbkvjz2756hm7r4b468h5w"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 12 passed, 2 skipped, 8 deselected, 2 warnings
      #:test-flags
      ;; Tests requiring additional FITS files.
      ;; <https://portal.nersc.gov/project/cmb>
      ;; <https://portal.nersc.gov/project/sobs>
      #~(list "-k" (string-join
                    (list "not test_noise_simulator[ST0]"
                          "test_noise_simulator[ST3]"
                          "test_homogeneous_noise"
                          "test_from_classes_car_healpix"
                          "test_from_config_v02"
                          "test_from_classes"
                          "test_s4sim_202222_ame_high")
                    " and not "))))
    (native-inputs
     (list nss-certs-for-test
           python-flit-core
           python-nbformat
           python-nbval
           python-pytest
           python-pytest-astropy))
    (propagated-inputs
     (list python-astropy
           python-healpy
           python-numpy
           python-pixell
           python-pysm3
           python-pyyaml
           python-so-noise-models
           python-toml))
    (home-page "https://github.com/galsci/mapsims")
    (synopsis "Map based simulations software for CMB Experiments")
    (description
     "This package implements a functionality to produce map based simulations
for the @url{https://simonsobservatory.org/, Simons Observatory} or other CMB
experiments.  It creates simulated maps in HEALPix and CAR pixelization based
on:
@itemize
@item foreground models included in PySM
@item custom foregrounds models from the so_pysm_models package
@item precomputed Cosmic Microwave Background simulations
@item noise simulations based on expected performance and simulated hitmaps
@item effect of gaussian beam convolution
@end itemize")
    (license license:bsd-2)))

(define-public python-mocpy
  (package
    (name "python-mocpy")
    (version "0.20.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "mocpy" version))
       (sha256
        (base32 "0xzl25widay8zzylnwawdjp5csmcb2rch7qmr8sidygf52g534x5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules (append %cargo-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
      ;; tests: 204 passed, 32 deselected, 1 warning
      #:test-flags
      #~(list "--pyargs" "mocpy"
              ;; Network access is required to fetch test data.
              "--deselect=moc/moc.py::mocpy.moc.moc.MOC.from_ivorn"
              "--deselect=moc/moc.py::mocpy.moc.moc.MOC.from_vizier_table"
              #$@(map (lambda (test) (string-append "--deselect=tests/"
                                                    test))
                      (list "test_abstract_moc.py::test_write"
                            "test_moc.py::test_degrade_to_order"
                            "test_moc.py::test_from_fits_image_without_cdelt"
                            "test_moc.py::test_from_fits_images_2"
                            "test_moc.py::test_from_fits_old"
                            "test_moc.py::test_from_ivorn"
                            (string-append "test_moc.py::test_from_valued_"
                                           "healpix_cells_bayestar")
                            (string-append "test_moc.py::test_from_valued_"
                                           "healpix_cells_bayestar_and_split")
                            "test_moc.py::test_from_vizier"
                            "test_moc.py::test_moc_complement_consistency"
                            "test_moc.py::test_moc_consistent_with_aladin"
                            "test_moc.py::test_moc_from_fits"
                            "test_moc.py::test_moc_from_fits_image"
                            "test_moc.py::test_moc_from_fits_images"
                            "test_moc.py::test_moc_from_fits_url"
                            "test_moc.py::test_moc_serialize_to_fits"
                            "test_moc.py::test_moc_serialize_to_json"
                            "test_moc.py::test_mpl_border"
                            "test_moc.py::test_mpl_fill"
                            "test_moc.py::test_probability_in_multiordermap"
                            "test_sfmoc.py::test_read_fits_file"
                            "test_stmoc.py::test_difference_decals"
                            "test_stmoc.py::test_intersection_decals"
                            "test_stmoc.py::test_max_depth"
                            "test_stmoc.py::test_min_max_times"
                            "test_stmoc.py::test_query_time"
                            "test_stmoc.py::test_serialization"
                            "test_stmoc.py::test_stmoc_from_url"
                            "test_stmoc.py::test_union_decals"
                            "test_tmoc.py::test_tmoc_from_time_ranges")))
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
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp")
              (delete-file-recursively "python/mocpy"))))))
    (native-inputs
     (list maturin
           python-pytest
           rust
           (list rust "cargo")))
    (inputs (cargo-inputs 'python-mocpy))
    (propagated-inputs
     (list python-astropy
           python-numpy
           ;; [optional]
           python-requests
           python-regions
           python-matplotlib
           python-cdshealpix
           python-networkx))
    (home-page "https://cds-astro.github.io/mocpy/")
    (synopsis "Multi-Order Coverage maps")
    (description
     "MOCPy is a Python library allowing easy creation and manipulation of
MOCs (Multi-Order Coverage maps).  MOC is an IVOA standard enabling
description of arbitrary sky, time, (or frequency) coverages.")
    (license license:bsd-3)))

(define-public python-mpl-animators
  (package
    (name "python-mpl-animators")
    (version "1.2.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "mpl_animators" version))
       (sha256
        (base32 "1lwh16f5dilnxjnchw2l2pz7iz3dby7ij6z0l7v3fm6aqhk6fwrg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-home
            (lambda _
              ;; Relax matplotlib warning: ... because the default path
              ;; (/homeless-shelter/.config/matplotlib) is not a writable
              ;; directory ...
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-doctestplus
           python-pytest-mpl
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy))
    (home-page "https://sunpy.org")
    (synopsis "Interactive animations with matplotlib")
    (description
     "The @code{mpl_animators} package provides a set of classes which allow
the easy construction of interactive matplotlib widget based animations.")
    (license license:bsd-3)))

(define-public python-naima
  (package
    (name "python-naima")
    (version "0.10.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "naima" version))
       (sha256
        (base32 "1s1azsc7qfqkr991k1sjryd6vcwgqi0ndcbqjr6v6zalxr2bbay9"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatch-vcs
           python-hatchling
           python-pytest))
    (propagated-inputs
     (list python-astropy
           python-corner
           python-emcee
           python-h5py
           python-matplotlib
           python-numpy
           python-pyyaml
           python-scipy))
    (home-page "http://github.com/zblz/naima")
    (synopsis "Derivation of non-thermal particle distributions through MCMC spectral fitting")
    (description
     "This package implement functionality for computation of non-thermal
radiation from relativistic particle populations.  It includes tools to
perform MCMC fitting of radiative models to X-ray, GeV, and TeV spectra using
@code{emcee}, an affine-invariant ensemble sampler for Markov Chain Monte
Carlo.")
    (license license:bsd-3)))

(define-public python-ndcube
  (package
    (name "python-ndcube")
    (version "2.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ndcube" version))
       (sha256
        (base32 "0h422z2c87yvcwkjmwlg5zvg4x3vbf4ifhc9459pq4ckidibhh59"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 555 passed, 9 skipped, 27 deselected, 10 xfailed, 2 warnings
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-home-env
            (lambda _
              ;; Tests require HOME to be set.
              ;;  Permission denied: '/homeless-shelter'
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-dask
           python-pytest
           python-pytest-astropy
           python-pytest-mpl
           ;; python-pytest-memray                  ;not packaged yet in Guix
           python-setuptools
           python-setuptools-scm
           python-specutils
           python-sunpy-minimal))
    (propagated-inputs
     (list python-astropy
           python-gwcs
           python-numpy
           python-scipy
           ;; [optional]
           python-matplotlib
           python-mpl-animators
           python-reproject))
    (home-page "https://docs.sunpy.org/projects/ndcube/")
    (synopsis "Multi-dimensional contiguous and non-contiguous coordinate aware arrays")
    (description
     "@code{ndcube} is a package for manipulating, inspecting and visualizing
multi-dimensional contiguous and non-contiguous coordinate-aware data arrays.

It combines data, uncertainties, units, metadata, masking, and coordinate
transformations into classes with unified slicing and generic coordinate
transformations and plotting/animation capabilities.  It is designed to handle
data of any number of dimensions and axis types (e.g. spatial, temporal,
spectral, etc.) whose relationship between the array elements and the real
world can be described by @acronym{WCS, World Coordinate System}
translations.")
    (license license:bsd-2)))

;; A bare minimal package, mainly to use in tests and reduce closure
;; size. Tests are left out in the main package to slim down native-inputs.
(define-public python-ndcube-minimal
  (package/inherit python-ndcube
    (name "python-ndcube-minimal")
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-gwcs
           python-numpy
           python-scipy))))

(define-public python-ogadf-schema
  (package
    (name "python-ogadf-schema")
    (version "0.2.4.post1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ogadf_schema" version))
       (sha256
        (base32 "02v5r5vnr40ggp2mccxnx600gkl3mvv77zslpf9dj96jcd8pk117"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;no tests
    (native-inputs
     (list python-poetry-core
           python-setuptools))
    (propagated-inputs
     (list python-fits-schema-0.5.6))
    (home-page "https://github.com/open-gamma-ray-astro/ogadf-schema")
    (synopsis
     "Definition of the open gamma ray astronomy data formats using fits-schema")
    (description
     "This package provides schema definitions for the Data Formats For Gamma-Ray
Astronomy.")
    (license license:expat)))

(define-public python-openspace-api
  (package
    (name "python-openspace-api")
    (version "0.9.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "openspace_api" version))
       (sha256
        (base32 "02iqkgv3n3xzxkj94pwklll1vba6lnphmlbvbvkbgzkqk34r63ic"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;no tests
    (native-inputs
     (list python-setuptools))
    (home-page "https://openspaceproject.com")
    (synopsis "Python library to interface with OpenSpace using sockets")
    (description
     "Python library to interface with
@url{https://github.com/OpenSpace/OpenSpace, OpenSpace} using TCP sockets.")
    (license license:expat)))

(define-public python-orbitalpy
  (package
    (name "python-orbitalpy")
    ;; 0.7.0 was placed in 2015, project does not tag new releases any
    ;; longer. It's not the latest commit, which needs SciPy 1.13+.
    (properties '((commit . "d6d3fa4f0b372a1d0ed64c52765c22b74fbefca6")
                  (revision . "0")))
    (version (git-version "0.7.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/RazerM/orbital")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dpahlqy7xmdqbzs9hbz1x5sm8sv7g2krccaj3r4ykfarv8lbah7"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-represent
           python-scipy
           python-sgp4))
    (home-page "https://github.com/RazerM/orbital")
    (synopsis "High level orbital mechanics")
    (description
     "Orbital is a high level orbital mechanics package for Python.")
    (license license:expat)))

(define-public python-p-winds
  (package
    (name "python-p-winds")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ladsantos/p-winds")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ww9djjdxrmaxibvj45k0k67z0agpqrxpvhjvnxm7wg5z50zqpzk"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))    ;network access is required to fetch test data
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-flatstar
           python-numpy
           python-scipy))
    (home-page "https://github.com/ladsantos/p-winds")
    (synopsis "Parker wind models for planetary atmospheres")
    (description
     "Python implementation of Parker wind models for planetary atmospheres.
@code{p-winds} produces simplified, 1-D models of the upper atmosphere of a
planet, and perform radiative transfer to calculate observable spectral
signatures.

The scalable implementation of 1D models allows for atmospheric retrievals to
calculate atmospheric escape rates and temperatures.  In addition, the modular
implementation allows for a smooth plugging-in of more complex descriptions to
forward model their corresponding spectral signatures (e.g., self-consistent
or 3D models).")
    (license license:expat)))

(define-public python-petrofit
  (package
    (name "python-petrofit")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/PetroFit/petrofit")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07dri6r6ws82nn379gqvg899g576n8skhgp5fjg3qq38rp8dgl0k"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 28 passed, 2033 warnings
      #:test-flags
      ;; XXX: Project has no recent changes, 3 tests fail with error:
      ;; TypeError: only 0-dimensional arrays can be converted to Python
      ;; scalars.
      #~(list (string-append "--deselect=petrofit/tests/test_segmentation.py"
                             "::test_source_photometry")
              (string-append "--deselect=petrofit/tests/test_photometry.py"
                             "::test_radial_photometry")
              "--deselect=petrofit/tests/test_petrosian.py::test_grid_gen"
              ;; XXX: AssertionError: assert np.float64(0.151779) == 0.036798
              (string-append "--deselect=petrofit/tests/"
                             "test_segmentation.py::test_get_functions"))
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             ;; XXX: I'm not sure we need to propagate Jupyter requirements.
             (substitute* "pyproject.toml"
               (("'ipywidgets',") "")
               (("'jupyter',") "")
               (("'notebook',") "")))))))
    (native-inputs
     (list python-cython
           python-hatch-vcs
           python-hatchling
           python-pytest
           python-pytest-astropy-header
           python-pytest-randomly
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-extension-helpers
           python-matplotlib
           python-notebook
           python-numpy
           python-photutils
           python-pyyaml
           python-regions
           python-scikit-image
           python-scikit-learn
           python-scipy))
    (home-page "https://github.com/PetroFit/petrofit")
    (synopsis "Petrosian properties and fitting galaxy light profiles calculation")
    (description
     "PetroFit is a package for calculating Petrosian properties,
such as radii and concentration indices, as well as fitting galaxy light
profiles.  In particular, PetroFit includes tools for performing accurate
photometry, segmentations, Petrosian profiling, and Sérsic fitting.")
    (license license:bsd-3)))

(define-public python-photutils
  (package
    (name "python-photutils")
    (version "3.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/photutils")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ys3kxnvwrjd3wymspy1ibk6a33ppv8w6809v74gdxs23kbbvnzr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 7942 passed, 27 skipped
      #:test-flags
      #~(list "--pyargs" "photutils"
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Tests take about 1h to complete.
              "-k"
              (string-join
               (list "not test_alias_passband_changes_epsf"
                     "test_auto_choices_oversampled"
                     "test_build"
                     "test_build_step_with_epsf"
                     "test_extract_stars_nonfinite_weights"
                     "test_recentering_boxsize_oversampling_scaling"
                     "test_recentering_symmetry_offset_stars"
                     "test_refinement_excludes_failed_fits"
                     "test_refinement_progress_bar"
                     "test_refinement_steps"
                     "test_smoothing_kernel")
               " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "photutils"))))))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-pytest-asdf-plugin
           python-pytest-astropy
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-scipy
           ;; [optional]
           python-bottleneck
           python-gwcs
           python-matplotlib
           python-rasterio
           python-regions
           python-scikit-image
           python-shapely
           python-tqdm))
    (home-page "https://github.com/astropy/photutils")
    (synopsis "Source detection and photometry")
    (description
     "Photutils is an Astropy package for detection and photometry of
astronomical sources.")
    (license license:bsd-3)))

(define-public python-pint-pulsar
  (package
    (name "python-pint-pulsar")
    (version "1.1.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/nanograv/PINT")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0iij5l6mmas9rfa9c11mkd7f0r3cgzr7plq3v7sa7ql3c5dz6z4x"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 794 passed, 18 skipped, 13 deselected, 11 xfailed, 1 xpassed,
      ;;        710 warnings
      #:test-flags
      #~(list "-k" (string-join
                    ;; Tests failing with assertion on not correct precision
                    ;; or missing data files.
                    (list "not test_IERS_B_builtin_agree_with_IERS_Auto_dX"
                          "test_astropy_observatory"
                          "test_astropy_observatory"
                          "test_copy_fitter_object"
                          "test_copy_residuals"
                          "test_copy_toa_object"
                          "test_copy_wideband_fitter_object"
                          "test_ssb_cache_adjust"
                          "test_ssb_cache_clkcorr"
                          "test_ssb_cache_merge"
                          "test_time_construction_jds_exact[tdb]")
                    " and not ")
              ;; XXX: The most of the tests require additional data, select
              ;; files where they may run without it and check how to enable
              ;; more.
              "tests/test_Galactic.py"
              "tests/test_all_component_and_model_builder.py"
              "tests/test_astrometry.py"
              "tests/test_astropy_observatory.py"
              "tests/test_astropy_times.py"
              "tests/test_astropy_version.py"
              "tests/test_binary_generic.py"
              "tests/test_binconvert.py"
              "tests/test_compare.py"
              "tests/test_compare_model.py"
              "tests/test_compare_model_ecl_vs_icrs.py"
              "tests/test_convert_parfile.py"
              "tests/test_copy.py"
              "tests/test_covariance_matrix.py"
              "tests/test_datafiles.py"
              "tests/test_derived_quantities.py"
              "tests/test_derivedparams.py"
              "tests/test_dmxrange_add_sub.py"
              "tests/test_erfautils.py"
              "tests/test_eventstats.py"
              "tests/test_funcpar.py"
              "tests/test_leapsec.py"
              "tests/test_model_manual.py"
              "tests/test_numpy.py"
              "tests/test_observatory_envar.py"
              "tests/test_observatory_metadata.py"
              "tests/test_parfile.py"
              "tests/test_parunits.py"
              "tests/test_pb.py"
              "tests/test_phase.py"
              "tests/test_pickle.py"
              "tests/test_plk_widget.py"
              "tests/test_plot_utils.py"
              "tests/test_plrednoise.py"
              "tests/test_pmtransform_units.py"
              "tests/test_precision.py"
              "tests/test_prefix_param_inheritance.py"
              "tests/test_priors.py"
              "tests/test_process_parfile.py"
              "tests/test_pulsar_mjd.py"
              "tests/test_pulsar_position.py"
              "tests/test_reduced_precision.py"
              "tests/test_satobs.py"
              "tests/test_t2binary2pint.py"
              "tests/test_tcb2tdb.py"
              "tests/test_templates.py"
              "tests/test_variety_parfiles.py"
              "tests/test_version.py")))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-versioneer))
    (propagated-inputs
     (list python-astropy
           python-corner
           python-emcee
           python-jplephem
           python-loguru
           python-matplotlib
           python-nestle
           python-numdifftools
           python-numpy
           python-pyerfa
           python-scipy
           python-uncertainties))
    (home-page "https://github.com/nanograv/PINT")
    (synopsis "Software for high-precision pulsar timing")
    (description
     "PINT is not TEMPO3 - package providing a Pulsar Timing, written in
Python from scratch.
Features:
@itemize
@item a robust system to produce high-precision timing results that is
completely independent of TEMPO and Tempo2
@item a system that is easy to extend and modify due to a good design
and the use of a modern programming language, techniques, and libraries
@end itemize")
    (license license:bsd-3)))

(define-public python-pixell
  (package
    (name "python-pixell")
    (version "0.32.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/simonsobs/pixell")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0achbsfb9m2sg2gb0wxiph3gqbndrkcpp84mhdkqbl2q4rpby81v"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-time-based-tests
            (lambda _
              (substitute* "tests/test_pixell.py"
                (("assert time_eval") "#")))))))
    (native-inputs
     (list gfortran
           perl ; fortran/Makefile
           python-h5py
           python-meson
           python-pytest
           python-pyyaml))
    (propagated-inputs
     (list python-astropy
           python-dateutil
           python-ducc0
           python-ephem
           python-healpy
           python-matplotlib
           python-numba
           python-numpy
           python-pillow
           python-scipy))
    (home-page "https://pixell.readthedocs.io/")
    (synopsis "Tectangular pixel map manipulation and harmonic analysis")
    (description
     "pixell is a library for loading, manipulating and analyzing maps stored
in rectangular pixelization.  It is mainly intended for use with maps of the
sky (e.g. CMB intensity and polarization maps, stacks of 21 cm intensity maps,
binned galaxy positions or shear) in cylindrical projection, but its core
functionality is more general.")
    (license license:bsd-3)))

(define-public python-plasmapy
  (package
    (name "python-plasmapy")
    (version "2026.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/PlasmaPy/plasmapy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1zvsdmn2q4iqpm236sl2m4hrpfb9j7y69wv0jnxs0f2vm10pf4c8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 4320 passed, 30 skipped, 5 xfailed, 1 xpassed, 16 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "-k"
              (string-join
               ;; Tests require network access to get data files from
               ;; <https://github.com/PlasmaPy/PlasmaPy-data>.
               (list "not test_stopping_power_errors"
                     "test_stopping_power_interpolation"
                     "test_stopping_power_no_interpolation"
                     "test_NIST_particle_stopping"
                     ;; XXX: Not equal to tolerance <...>.
                     "test_relativistic_body"
                     "test_vals_stix_figs[kwargs1-expected1]"
                     "test_known1")
               " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (substitute* "pyproject.toml"
                ;; Make sure we have control over number of parallel tests.
                ((".*--numprocesses=.*") ""))))
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-lmfit
           python-matplotlib
           python-mpmath
           python-numpy
           python-packaging
           python-pandas
           python-requests
           python-scipy
           python-tqdm
           python-wrapt
           python-xarray))
    (home-page "https://docs.plasmapy.org/")
    (synopsis "Python package for plasma research and education")
    (description
     "PlasmaPy is Python package for plasma research and education.  PlasmaPy
intends to be for plasma science what Astropy is for astronomy — a collection
of functionality commonly needed by plasma scientists and researchers
globally, running within and leveraging the open source scientific Python
ecosystem.")
    (license license:bsd-3)))

(define-public python-poppy
  (package
    (name "python-poppy")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "poppy" version))
       (sha256
        (base32 "0vxz3slinmkyr57bgsk8k94sspl33x2h9afbvji4b355pfg6glir"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              "--ignore=docs/exts/numfig.py")))
    (native-inputs
     (list python-docutils
           python-pytest
           python-pytest-astropy
           python-pytest-xdist
           python-setuptools-scm))
    (propagated-inputs
     ;; XXX: With python-synphot (marked as optional) package added to the list
     ;; it tries to download from remote host during tests and fails. Overall
     ;; tests take up to 5-8min to pass.
     (list python-astropy
           python-matplotlib
           python-numexpr
           python-numpy
           python-scipy))
    (home-page "https://poppy-optics.readthedocs.io/")
    (synopsis "Physical Optics Propagation in Python")
    (description
     "@acronym{POPPY, Physical Optics Propagation in Python} is a Python package that
simulates physical optical propagation including diffraction.  It implements a
flexible framework for modeling Fraunhofer and Fresnel diffraction and point
spread function formation, particularly in the context of astronomical
telescopes.

POPPY was developed as part of a simulation package for the James Webb Space
Telescope, but is more broadly applicable to many kinds of imaging simulations.
It is not, however, a substitute for high fidelity optical design software such
as Zemax or Code V, but rather is intended as a lightweight alternative for
cases for which diffractive rather than geometric optics is the topic of
interest, and which require portability between platforms or ease of scripting.")
    (license license:bsd-3)))

(define-public python-psfr
  (package
    (name "python-psfr")
    (version "0.1.1")     ;no git tag for this version
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "psfr" version))
       (sha256
        (base32 "1jgh819n483yxjn678dy7w32djh15s21s79d9pgdva80xgrjaqlh"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))    ;XXX: tests cant load test data from psfr/Data
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-lenstronomy
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://github.com/sibirrer/psfr")
    (synopsis "Point Spread Function reconstruction")
    (description
     "This package provides a Telescope Images Point Spread Function
Reconstruction.

Features
@itemize
@item Iterative PSF reconstruction given cutouts of individual stars or other
point-like sources.
@item Sub-pixel astrometric shifts calculated and accounted for while
performing the PSF reconstruction.
@item PSF reconstruction available in super-sampling resolution.
@item Masking pixels, saturation levels and other options to deal with
artifacts in the data.
@end itemize")
    (license license:bsd-3)))

(define-public python-pvextractor
  (package
    (name "python-pvextractor")
    (version "0.5")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pvextractor" version))
       (sha256
        (base32 "18hy0w5ag3f1294pfr2ajg2qfb19vlqg48fxcbvnmrm5phq98084"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--pyargs" "pvextractor")
      #:phases
      #~(modify-phases %standard-phases
           (add-before 'check 'prepare-x
             (lambda _
               (system "Xvfb &")
               (setenv "DISPLAY" ":0")
               (setenv "HOME" "/tmp"))))))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-pyqt-6
           python-qtpy
           python-scipy
           python-spectral-cube))
    (native-inputs
     (list python-pytest-astropy
           python-setuptools-scm
           xorg-server-for-tests))
    (home-page "http://pvextractor.readthedocs.io")
    (synopsis "Position-Velocity diagram extractor")
    (description
     "The concept of the pvextractor package is simple - given a path defined
in sky coordinates, and a spectral cube, extract a slice of the cube along
that path, and along the spectral axis, producing a position-velocity or
position-frequency slice.")
    (license license:bsd-3)))

(define-public python-pvextractor-bootstrap
  (hidden-package
   (package
     (inherit python-pvextractor)
     (arguments
      (list #:tests? #f
            #:phases #~(modify-phases %standard-phases
                         (delete 'sanity-check))))
     (propagated-inputs '())
     (native-inputs
      (list python-setuptools
            python-wheel)))))

(define-public python-pyastronomy
  (package
    (name "python-pyastronomy")
    (version "0.25.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sczesla/PyAstronomy")
              (commit (string-append
                       "v_" (string-replace-substring version "." "-")))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kf7mi22m1pm7h41kbc9wpj6xv650zm3bj3qbh8as9a55pvkwpcv"))))
    (build-system pyproject-build-system)
    (arguments
     ;; See: <https://github.com/sczesla/PyAstronomy/issues/64>.
     (list #:tests? #f))
    (native-inputs
     (list python-ipython-minimal
           python-nbconvert
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-bidict
           python-numpy
           python-quantities
           python-scipy
           python-six)) ;hard dependency
    (home-page "https://pyastronomy.readthedocs.io/en/latest/")
    (synopsis "Collection of astronomy related tools for Python")
    (description
     "This package provides a collection of astronomy related tools for
Python.

The following subpackages are available:
@itemize
@item funcFit: A convenient fitting package providing support for minimization
and MCMC sampling.
@item modelSuite: A Set of astrophysical models (e.g., transit light-curve
modeling), which can be used stand-alone or with funcFit.
@item AstroLib: A set of useful routines including a number of ports from
IDL's astrolib.
@item Constants: The package provides a number of often-needed constants.
@item Timing: Provides algorithms for timing analysis such as the Lomb-Scargle
and the Generalized Lomb-Scargle periodogram
@item pyaGUI: A collection of GUI tools for interactive work.
@end itemize ")
    (license license:expat)))

(define-public python-pyavm
  (package
    (name "python-pyavm")
    (version "0.9.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astrofrog/pyavm")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xh8f4w8qiynnm4gssnwwwcml7i5v371fd7kp7a6cv9xp4rns1v6"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-astropy-minimal
           python-hatch-vcs
           python-hatchling
           python-numpy
           python-pillow
           python-pytest))
    (home-page "https://astrofrog.github.io/pyavm/")
    (synopsis "Simple pure-python AVM meta-data handling")
    (description
     "PyAVM is a module to represent, read, and write metadata following the
@acronym{AVM, Astronomy Visualization Metadata} standard provided by
@url{https://www.virtualastronomy.org/avm_metadata.php, vamp} project.")
    (license license:expat)))

(define-public python-pycpl
  (package
    (name "python-pycpl")
    (version "1.0.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/pycpl/pycpl-"
             version ".tar.gz"))
       (sha256
        (base32 "1i598snc9dkmdgk8f5dky1a7qz5lzh5q9kkvwi5yqnqd19sx7rc5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list cmake-minimal
           pkg-config
           pybind11
           python-pandas
           python-pytest
           python-scipy
           python-setuptools))
    (inputs
     (list cext
           cpl))
    (propagated-inputs
     (list python-astropy))
    (home-page "https://www.eso.org/sci/software/pycpl/")
    (synopsis "Python bindings for ESO's CPL")
    (description
     "PyCPL provides Python3 language bindings for the complete programming
API of the @acronym{European Southern Observatory, ESO} @acronym{Common
Pipeline Library, CPL} toolkit, including the CPL plugin interface.")
    (properties '((upstream-name . "pycpl")))
    (license license:bsd-3)))

(define-public python-pydl
  (package
    (name "python-pydl")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pydl" version))
       (sha256
        (base32 "0z08c05qf0ix4h348n0hhxixn1wipdm55g9z6qys24z41ywf69jh"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest-astropy
           python-pytest-mock
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-scipy))
    (home-page "https://github.com/weaverba137/pydl")
    (synopsis "IDL astronomy routines converted to Python")
    (description
     "This package consists of Python replacements for functions that are part
of the @url{https://www.nv5geospatialsoftware.com/Products/IDL, IDL} built-in
library or part of astronomical IDL libraries.  The emphasis is on reproducing
results of the astronomical library functions.  Only the bare minimum of IDL
built-in functions are implemented to support this.")
    (license license:bsd-3)))

(define-public python-pydrad
  (package
    (name "python-pydrad")
    ;; Not released yet, recommended installation method via git clone.
    (properties '((commit . "bf0d711206f877961e6c8a6f07ac99caafe7e863")
                  (revision . "0")))
    (version (git-version "0.1.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/rice-solar-physics/pydrad")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0djc74c66rrh6364gqr7rkprwnyrriyf6z07hzd3qq7d4ywlin61"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f          ;tests require network access
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "."))
                (close port)))))))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf-astropy
           python-astropy
           python-gitpython
           python-h5py
           python-jinja2
           python-matplotlib
           python-plasmapy
           python-scipy))
    (home-page "https://pydrad.readthedocs.io/")
    (synopsis "Python tools for setting up HYDRAD runs and parsing output")
    (description
     "This package provides some Python tools to configure and parse output
from the HYDrodynamics and RADiation (HYDRAD) code for field-aligned coronal
loop physics.")
    (license license:expat)))

(define-public python-pyerfa
  (package
    (name "python-pyerfa")
    (version "2.0.1.5")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyerfa" version))
       (sha256
        (base32 "1h7nw61wqx9qsznnl8qandixr6c1n3f65hyqwzanav44wi7v5mhp"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Remove bundled submodule library.
            (delete-file-recursively "liberfa")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Disable only one failing test:
      ;; AttributeError: __warningregistry__
      ;; See https://github.com/liberfa/pyerfa/issues/126
      #:test-flags #~(list "-k" "not test_errwarn_reporting")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'use-system-liberfa
            (lambda _
              (setenv "PYERFA_USE_SYSTEM_LIBERFA" "1")))
          (add-before 'check 'build-extensions
            (lambda _
              (invoke "python" "setup.py" "build_ext" "--inplace"))))))
    (native-inputs
     (list python-pytest-doctestplus
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list erfa))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/liberfa/pyerfa")
    (synopsis "Python bindings for ERFA")
    (description
     "PyERFA is the Python wrapper for the ERFA library (Essential
Routines for Fundamental Astronomy), a C library containing key algorithms for
astronomy, which is based on the SOFA library published by the International
Astronomical Union (IAU).  All C routines are wrapped as Numpy universal
functions, so that they can be called with scalar or array inputs.")
    (license license:bsd-3)))

(define-public python-pyesorex
  (package
    (name "python-pyesorex")
    (version "1.0.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/pyesorex/pyesorex-"
             version ".tar.gz"))
       (sha256
        (base32 "15whkb4d8aa2ypz2awsg7y7m8vfrxy4djg090167zs1zmi5snnmp"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-pycpl))
    (native-search-paths
     (list (search-path-specification
            (variable "PYESOREX_PLUGIN_DIR")
            (files '("lib/esopipes-plugins")))))
    (home-page "https://www.eso.org/sci/software/pycpl/pycpl-site/")
    (synopsis "Alternative Python CLI for ESO's Rex")
    (description
     "PyEsoRex is a command line tool which can serve as a drop-in replacement
of EsoRex, which can execute both, existing pipeline recipes implemented using
the @acronym{Common Pipeline Library, CPL} C API, and recipes implemented
using the PyCPL Python API.")
    (properties '((upstream-name . "pyesorex")))
    (license license:bsd-3)))

(define-public python-pyhalo
  (package
    (name "python-pyhalo")
    ;; 1.4.7 only works with a specific lenstronomy-fork
    (version "1.4.6")
    (source
     (origin
       (method url-fetch)
       ;; 1.4.6 is not tagged so cannot use git-fetch; 1.4.7 is though.
       (uri (pypi-uri "pyhalo" version))
       (sha256
        (base32 "0gwlcsgd4pd9smy8wx1bqk77bmd475plmqshj7r7czm8vh0w9lqr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 219 passed, 22679 warnings
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-setupup.py
            ;; XXX: ModuleNotFoundError: No module named 'pyHalo.cli'.
            (lambda _
              (substitute* "setup.py"
                ((".pyHalo=pyHalo.cli:main.*") ""))))
          (add-after 'unpack 'fix-trapz
            (lambda _
              (substitute*
                  (list "pyHalo/Halos/HaloModels/TNFW.py"
                        "pyHalo/Halos/tidal_truncation.py")
                ;; prevent TypeError: only 0-dimensional arrays can be converted
                ;; to Python scalars
                (("float\\(") "np.ndarray.item("))
              (substitute*
                  (find-files "." "\\.py$")
                ;; trapz is removed in NumPy 2.4.6, and is now called trapezoid.
                (("np.trapz\\(") "np.trapezoid("))))
          (add-before 'check 'pre-check
            (lambda _
              ;; RuntimeError: cannot cache function 'rotate': no locator
              ;; available for file '<...>/lenstronomy/Util/util.py'.
              (setenv "NUMBA_CACHE_DIR" "/tmp")
              ;; PermissionError: [Errno 13] Permission denied:
              ;; '/homeless-shelter'
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-click
           python-colossus
           python-h5py
           python-lenstronomy
           python-mcfit
           python-numpy
           python-scipy))
    (home-page "https://github.com/dangilman/pyHalo")
    (synopsis "Render populations of dark matter halos")
    (description
     "pyHalo renders full mass distributions for substructure lensing
simulations with gravitational lensing software package lenstronomy.  The main
purpose of the code is to quickly render full populations of dark matter
subhalos and line of sight halos for gravitational lensing simulations.  It
also transltes halo properties (mass, concentration, redshift, etc) into
angular units for lensing computations with lenstronomy.")
    (license license:expat)))

(define-public python-pyhdrl
  (package
    (name "python-pyhdrl")
    (version "1.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ftp.eso.org/pub/dfs/pipelines/libraries/pyhdrl/pyhdrl-"
             version ".tar.gz"))
       (sha256
        (base32 "0if3fnaip89sf49riy5sk2hlh4asz0k4wlvvilr132s238wg9wx0"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list cmake-minimal
           pkg-config
           pybind11
           python-pytest
           python-setuptools))
    (inputs
     (list cext
           cpl
           hdrl))
    (propagated-inputs
     (list python-pycpl))
    (home-page "https://www.eso.org/sci/software/pyhdrl/")
    (synopsis "Python bindings for the ESO HDRL C libraries")
    (description
     "PyHDRL provides a Python 3 API (language bindings) for the ESO High
Level Data Reduction Library (HDRL) using pybind11.  It allows for using the
ESO High Level Data Reduction Library in Python scripts, or directly in an
interactive Python session, and thus allows for using HDRL algorithms in
recipes implemented in Python as part of an instrument pipeline package.")
    (license license:gpl3+)))

(define-public python-pyindi-client
  (package
    (name "python-pyindi-client")
    (version "2.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyindi_client" version))
       (sha256
        (base32 "1fcv718pbcd3cl6myz265pwd3v0f93lk78zigj8i46gq2p5l478k"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-include-path
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* (list "setup.py" "setup.cfg")
                (("/usr/include/libindi")
                 (search-input-directory inputs "include/libindi")))))
          (add-before 'check 'pre-check
            (lambda _
              (system (string-append "indiserver"
                                     " indi_simulator_ccd"
                                     " indi_simulator_focus"
                                     " indi_simulator_gps"
                                     " indi_simulator_guide"
                                     " indi_simulator_wheel"
                                     " indi_simulator_telescope &")))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           swig))
    (inputs
     (list cfitsio
           indi
           libnova))
    (propagated-inputs
     (list python-bottle
           python-dbus
           python-requests))
    (home-page "https://github.com/indilib/pyindi-client")
    (synopsis "Third party Python API for INDI client")
    (description
     "This package provides an INDI Client Python API, auto-generated from the
official C++ API using SWIG.")
    (license license:gpl3+)))

(define-public python-pyirf
  (package
    (name "python-pyirf")
    (version "0.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cta-observatory/pyirf")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rnzfk92hhh2vaxbrl43wcfgmzkavfymn8py6wvn5kfi5mnw8r8c"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; Network access is required to run "python download_irfs.py".
         "-k" (string-append "not test_EnergyDispersionEstimator"
                             " and not test_EffectiveAreaEstimator_prod5"))))
    (native-inputs
     (list python-ogadf-schema
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-packaging
           python-scipy
           python-tqdm
           ;; [optional]
           python-gammapy))
    (home-page "https://github.com/cta-observatory/pyirf")
    (synopsis "Python IRF builder")
    (description
     "This package provides a python library to calculate @acronym{IACT,
Imaging Atmospheric Cherenkov Telescopes} @acronym{IRF, Instrument Response
Function} and Sensitivities.")
    (license license:expat)))

(define-public python-pyiri
  (package
    (name "python-pyiri")
    (version "0.1.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/victoriyaforsythe/PyIRI")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10fwj2h0vn1b8525qhfw607rsjq4q4fcpn2ya1v0iy3rzv6fvbxi"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-fortranformat
           python-matplotlib
           python-netcdf4
           python-numpy
           python-opt-einsum
           python-pandas
           python-scipy))
    (home-page "https://github.com/victoriyaforsythe/PyIRI")
    (synopsis "Python implementation of International Reference Ionosphere")
    (description
     "PyIRI is a Python implementation of the @acronym{International Reference
Ionosphere, IRI} model.  It provides fast, global, and altitude‑dependent
evaluation of ionospheric parameters using a new spherical harmonics (SH)
architecture.  The model supports multiple coordinate systems and efficiently
evaluates all grid points and time frames simultaneously.")
    (license license:expat)))

(define-public python-pykerr
  (package
    (name "python-pykerr")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cdcapano/pykerr")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k2kwxp9x7iyywbxpds79dad8s083wv4yh1ms0s014h4vf24pnnn"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (propagated-inputs (list python-h5py python-numpy python-scipy))
    (home-page "https://github.com/cdcapano/pykerr")
    (synopsis "QNM frequencies and spheroidal harmonics of Kerr black holes")
    (description
     "This package provides functions to get the frequency,
damping time, and spheroidal harmonics of Kerr black holes.  Solutions for the
@code{l=2} to @code{l=7} modes are provided, including all @code{m=[-l, ...,
l]} and up to 7 overtones (where @code{n=0} is the fundamental mode), for
dimensionless black hole spins up to +/- 0.9997.  Currently, only spin weights
of @code{s=-2} are supported.")
    (license license:gpl3)))

(define-public python-pymcfost
  (package
    (name "python-pymcfost")
    (version "0.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pymcfost" version))
       (sha256
        (base32 "0nr3s4pvdi4ihvq4jmaqpb09skb71y8xw7yvkxzlh1yb7gpd5zzh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; No parameter files found in <...>.
      #~(list "--deselect=tests/test_plot.py::test_compare_data_th_plot_T")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                ;; progressbar is not maintained, use alternative fork.
                (("progressbar") "progressbar2")))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-cmasher
           python-matplotlib
           python-numpy
           python-progressbar2
           python-scipy))
    (home-page "https://github.com/cpinte/pymcfost")
    (synopsis "Interface to the 3D radiative transfer code MCFOST")
    (description
     "Pymcfost is a Python interface to the 3D radiative transfer code
MCFOST.  The goal is to provide a simple and light interface to explore and
plot a single (or a few) model(s).")
    (license license:expat)))

(define-public python-pynbody
  (package
    (name "python-pynbody")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pynbody/pynbody")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0crxn5j9w5sraa5dbwkqd9f6dxdi21cv5iifcfnfy2bczbilvx98"))
       (modules '((guix build utils)))
       (snippet
        ;; Symlink goes to not existing directory.
        #~(for-each delete-file '("docs/testdata"
                                  "docs/tutorials/example_code/testdata")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 881 passed, 6 skipped, 1 deselected
      #:test-flags
      ;; XXX: testdata is distributed via Zenodo
      ;; <https://zenodo.org/records/17084976> with total size more than 2GiB,
      ;; refer to the helper script obtaining it
      ;; <pynbody/test_utils/__init__.py>. Run some portion of unittests only.
      #~(list "tests/chunk_test.py"
              "tests/completion_test.py"
              "tests/cosmology_test.py"
              "tests/derived_arrays_test.py"
              "tests/filter_test.py"
              "tests/hdf_bulk_read_test.py"
              "tests/hdf_read_strategy_test.py"
              "tests/import_test.py"
              "tests/plot_hist2d_test.py"
              "tests/simsnap_test.py"
              "tests/subarray_test.py"
              "tests/theoretical_profile_test.py"
              "tests/transformation_test.py"
              "tests/units_test.py"
              "tests/user_sph_operations_test.py"
              "tests/utils_test.py"
              "-k"
              ;; Failed: DID NOT RAISE
              "not test_interrupting_the_caller_stops_every_input_thread")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (mkdir-p "testdata/empty_folder_0001")
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-cython
           python-ipython-minimal
           python-pandas
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-certifi
           python-h5py
           python-matplotlib
           python-numpy
           python-osfclient
           python-scipy))
    (home-page "https://pynbody.readthedocs.io/latest/")
    (synopsis "Light-weight astronomical N-body/SPH analysis for Python")
    (description
     "@code{Pynbody} is an analysis framework for N-body and hydrodynamic
astrophysical simulations supporting PKDGRAV/Gasoline, Gadget, Gadget4/Arepo,
N-Chilada and RAMSES AMR outputs.")
    (license license:gpl3+)))

(define-public python-pypeit
  (package
    (name "python-pypeit")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pypeit/PypeIt")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14szspwxmf7mks6lr4n7l0nlfcipf9w2fzg4643c64x6lhy36qpf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; TODO: Astropy removed 'coordinates/data/sites.json' from the package
      ;; which forces to download site data during sanity-check, and check
      ;; phases, see: <https://github.com/astropy/astropy/pull/18649>,
      ;; <https://codeberg.org/guix/guix/issues/6371#issuecomment-10784417>.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (delete 'sanity-check)
          ;; XXX: See: <https://github.com/pypeit/PypeIt/issues/1786>.
          (add-after 'unpack 'remove-missing-scripts-entry-points
            (lambda _
              (substitute* "pyproject.toml"
                ((".*pypeit_install_ql_calibs.*") "")
                ((".*pypeit_ql_multislit.*") ""))))
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                ;; numpy>=2.4.1
                ((">=2.4.1") ">=2.3.1"))))
          (add-after 'install 'include-package-data
            ;; XXX: PyPI archive provides pypeit/data but during build from
            ;; Git it's ignored for some reason, add it manually.
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (copy-recursively "pypeit/data"
                                (string-append (site-packages inputs outputs)
                                               "/pypeit/data"))))
          (add-before 'check 'pre-check
            (lambda _
              (system "Xvfb &")
              (setenv "DISPLAY" ":0")
              (setenv "HOME" "/tmp")
              (setenv "MPLBACKEND" "agg"))))))
    (native-inputs
     (list python-cython
           python-specutils))
    (propagated-inputs
     (list python-astropy
           python-bottleneck
           python-configobj
           python-fast-histogram
           python-ginga
           python-ipython
           python-matplotlib
           python-numpy
           python-packaging
           python-pyerfa
           python-pygithub
           python-pyqt-6
           python-pyyaml
           python-qtpy
           python-scikit-learn
           python-scipy
           ;; [optional]
           python-scikit-image
           python-specutils))
    (home-page "https://github.com/pypeit/PypeIt")
    (synopsis "Spectroscopic Data Reduction Pipeline")
    (description
     "PypeIt is a Python package for semi-automated reduction of astronomical
spectroscopic data.  Its algorithms build on decades-long development of
previous data reduction pipelines by the developers.

It is designed to be used by both advanced spectroscopists with prior data
reduction expertise and astronomers with no prior experience of data
reduction.  It is highly configurable and designed to be applied to any
standard slit-imaging spectrograph, including long-slit, multi-slit, as well
as cross-dispersed echelle spectra.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure
;; size. Tests are left out in the main package to slim down native-inputs.
(define-public python-pypeit-minimal
  (package/inherit python-pypeit
    (name "python-pypeit-minimal")
    (arguments
     (substitute-keyword-arguments
         (package-arguments python-pypeit)
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))))

(define-public python-pyregion
  (package
    (name "python-pyregion")
    (version "2.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyregion" version))
       (sha256
        (base32 "09a98v3zk1vdjns1q64al58mapr4cns3nlnyi6b26wqi888qfjg8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? test-flags #:allow-other-keys)
              (with-directory-excursion #$output
                (apply invoke "pytest" "-vv" test-flags))))
          (add-before 'check 'post-check
            (lambda _
              (for-each delete-file-recursively
                        (find-files #$output "__pycache__" #:directories? #t)))))))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-pyparsing))
    (home-page "https://github.com/astropy/pyregion")
    (synopsis "Python parser for ds9 region files")
    (description
     "@code{pyregion} is a python module to parse ds9 region files.  It also
supports ciao region files.
Features:
@itemize
@item ds9 and ciao region files.
@item (physical, WCS) coordinate conversion to the image coordinate.
@item convert regions to matplotlib patches.
@item convert regions to spatial filter (i.e., generate mask images)
@end itemize")
    (license license:expat)))

(define-public python-pysat
  (package
    (name "python-pysat")
    (version "3.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pysat/pysat")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gm71zafigwc94s37wqyl86yjabpq6wx9izwxag74wg1ynhqyvf0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 494 passed, 2 skipped, 41 warnings
      #:test-flags
      #~(list "--durations=10" ; report 10 slowest tests
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; XXX: Dropping a big portion of test suite due to potential
              ;; abandonware of the project, see:
              ;; <https://github.com/pysat/pysat/issues/1232>.
              ;;
              ;; Most of the tests fail with errpr: pandas.errors.ParserError:
              ;; Error tokenizing data. C error: <...>.
              "--ignore=pysat/tests/test_constellation.py"
              "--ignore=pysat/tests/test_files.py"
              "--ignore=pysat/tests/test_instrument.py"
              "--ignore=pysat/tests/test_instrument_custom.py"
              "--ignore=pysat/tests/test_instrument_index.py"
              "--ignore=pysat/tests/test_instrument_padding.py"
              "--ignore=pysat/tests/test_instruments.py"
              "--ignore=pysat/tests/test_meta.py"
              "--ignore=pysat/tests/test_meta_labels.py"
              "--ignore=pysat/tests/test_methods_general.py"
              "--ignore=pysat/tests/test_methods_testing.py"
              "--ignore=pysat/tests/test_orbits.py"
              "--ignore=pysat/tests/test_registry.py"
              "--ignore=pysat/tests/test_utils.py"
              "--ignore=pysat/tests/test_utils_coords.py"
              "--ignore=pysat/tests/test_utils_files.py"
              "--ignore=pysat/tests/test_utils_io.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home-env
            (lambda _
              ;; No such file or directory: '/homeless-shelter/.pysat'
              (setenv "HOME" "/tmp")))
          (add-before 'check 'pre-check
            (lambda _
              (mkdir "pysatData")
              (invoke "python" "-c"
                      "import pysat; pysat.params['data_dirs'] = 'pysatData'"))))))
    (native-inputs
     (list python-pytest
           python-pytest-xdist
           python-setuptools))
    (propagated-inputs
     (list python-dask
           python-netcdf4
           python-numpy
           python-pandas
           python-portalocker
           python-scipy
           python-toolz
           python-xarray))
    (home-page "https://github.com/pysat/pysat")
    (synopsis "Supports science analysis across disparate data platforms")
    (description
     "The Python Satellite Data Analysis Toolkit (pysat) provides a simple and
flexible interface for robust data analysis from beginning to end - including
downloading, loading, cleaning, managing, processing, and analyzing
data.  Pysat's plug-in design allows analysis support for any data, including
user provided data sets.")
    (license license:bsd-3)))

(define-public python-pysatmadrigal
  ;; XXX: Project is unmaintained and potentially not compatible with NumPy 2
  ;; and Pandas 3.
  (package
    (name "python-pysatmadrigal")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pysat/pysatMadrigal")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x1sbx9xv9h1p85cryn2b9kbnxy0kb9xzfgxcvfrpfxa5ji4qwcp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 126 passed, 271 skipped, 59 deselected, 1304 warnings
      #:test-flags
      #~(list "--ignore=pysatMadrigal/tests/test_methods_general.py"
              "--ignore=pysatMadrigal/tests/test_methods_dmsp.py"
              ;; ValueError: unable to open url http://cedar.openmadrigal.org
              "-k" "not test_download and not test_remote_file_list")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-before 'check 'pre-check
            (lambda _
              (mkdir "pysatData")
              (invoke "python" "-c"
                      "import pysat; pysat.params['data_dirs'] = 'pysatData'"))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-h5py
           python-madrigalweb
           python-numpy
           python-packaging
           python-pandas
           python-pysat
           python-xarray))
    (home-page "https://github.com/pysat/pysatMadrigal")
    (synopsis "Madrigal instrument support for the pysat ecosystem")
    (description
     "This package provides functions to import data from the
@url{https://cedar.openmadrigal.org/, Madrigal} database (upper atmospheric
science database) into pysat.")
    (license license:bsd-3)))

(define-public python-pysatspaceweather
  (package
    (name "python-pysatspaceweather")
    (version "0.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pysat/pysatSpaceWeather")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gd6vzy2ikgkrff94qg52pysf1vp7h1p12p8in9j6f6n3cs1b0z2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 304 passed, 561 skipped, 61 deselected, 2503 warnings
      #:test-flags
      #~(list "-m" "not remote_data"
              "--ignore=pysatSpaceWeather/tests/test_methods_kp.py"
              ;; Network access is required.
              "-k" (string-join
                    (list "not test_download"
                          "test_historic_ace_no_data"
                          "test_historic_download_past_limit"
                          "test_missing_kp_file"
                          "test_missing_prelim_file"
                          "test_realtime_ace_bad_day"
                          ;; KeyError: 'f107'
                          "test_45day_forecast_data_length")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-before 'check 'pre-check
            (lambda _
              (mkdir "pysatData")
              (invoke "python" "-c"
                      "import pysat; pysat.params['data_dirs'] = 'pysatData'"))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-netcdf4
           python-numpy
           python-packaging
           python-pandas
           python-pysat
           python-requests
           python-xarray))
    (home-page "https://github.com/pysat/pysatSpaceWeather")
    (synopsis "Pysat support for Space Weather Indices")
    (description
     "This package provides pysatSpaceWeather - a Python module, which
contains routines to load common historic, real-time, and forecasted space
weather indices as pysat.Instrument objects.")
    (license license:bsd-3)))

(define-public python-pysiaf
  (package
    (name "python-pysiaf")
    (version "0.29.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/pysiaf")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04ynvwny6608mrxp54cw5lgjav7vg69alg1gyar1s1zykd75mm12"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 43 passed, 2 deselected
      #:test-flags
      ;; Disable 2 failing tests, see
      ;; <https://github.com/spacetelescope/pysiaf/issues/338>
      #~(list "-k" (string-append "not test_write_jwst_siaf_xlsx"
                                  " and not test_write_jwst_siaf_xml" ))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-lxml
           python-matplotlib
           python-numpy
           python-openpyxl
           python-requests
           python-scipy))
    (home-page "https://pysiaf.readthedocs.io/")
    (synopsis "Handling SIAF for space telescopes")
    (description
     "@code{pysiaf} is a Python package to access, interpret, maintain, and
generate @acronym{Handling of Science Instrument Aperture Files, SIAF}, in
particular for @acronym{JWST, James Webb Space Telescope}.  Tools for applying
the frame transformations, plotting, comparison, and validation are
provided.")
    (license license:bsd-3)))

(define-public python-pysiril
  (package
    (name "python-pysiril")
    (version "0.0.17")
    (source
     (origin
       (method git-fetch) ; not published on PyPI
       (uri (git-reference
             (url "https://gitlab.com/free-astro/pysiril")
             (commit (string-append
                      "V" (string-replace-substring version "." "_")))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w8zc6gm8a18l4rvjv22a0l6m2c45bzj1f2m6sbshaq9z30bm0vv"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; no tests
    (native-inputs
     (list python-setuptools))
    (home-page "https://siril.org/tutorials/pysiril/")
    (synopsis "Python interface to SiriL")
    (description
     "This package provides an extending scripting capabilities, present
natively in Siril.")
    (license license:gpl3)))

(define-public python-pysm3
  (package
    (name "python-pysm3")
    (version "3.4.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/galsci/pysm")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "120fyg7zs2jn260q5mzr0jkjiv7vbb9mq79lwhrjarwij3l23fa8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 75 passed, 2 skipped, 100 deselected
      #:test-flags
      ;; XXX: Tests requiring additional FITS files, check if they may be
      ;; packages:
      ;; - <http://www.astropy.org/astropy-data>
      ;; - <https://github.com/healpy/healpy-data>
      ;; - <https://healpy.github.io/healpy-data>
      ;; - <https://portal.nersc.gov/project/cmb/pysm-data>
      #~(list "-k" (string-join
                    (list "not test_bandpass_unit_conversion"
                          "test_bandpass_unit_conversion_CMB2MJysr"
                          "test_bandpass_unit_conversion_MJysr2KRJ"
                          "test_cmb_lensed"
                          "test_cmb_lensed_delens"
                          "test_cmb_lensed_l01"
                          "test_cmb_lensed_no_delens"
                          "test_cmb_lensed_with_patch_object"
                          "test_cmb_map"
                          "test_cmb_map_bandpass"
                          "test_co"
                          "test_co_model"
                          "test_d10_vs_d11"
                          "test_dust_model"
                          "test_dust_model_353"
                          "test_gnilc_857"
                          "test_healpix_output_nside"
                          "test_highfreq_dust_model"
                          "test_model"
                          "test_model_d12"
                          "test_no_quadrupole"
                          "test_presmoothed"
                          "test_print_quadrupole_amplitudes"
                          "test_quadrupole_corrected_freqs"
                          "test_read_map_mpi_pixel_indices"
                          "test_read_map_mpi_uniform_distribution"
                          "test_read_map_unit"
                          "test_read_map_unit_dimensionless"
                          "test_s6_vs_s5"
                          "test_sky_max_nside"
                          "test_sky_max_nside_highres"
                          "test_smoothing_healpix"
                          "test_smoothing_healpix_beamwindow"
                          "test_synch_44"
                          "test_synch_model_noscaling"
                          "test_synch_model_s7_44"
                          "test_synch_model_s7_noscaling"
                          "test_synchrotron_model"
                          ;; RuntimeError: This function has been removed. Use
                          ;; reproject.healpix2map(...method='harm').
                          "test_car_nosmoothing")
                    " and not ")
              "tests")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                ;; scipy >= 1.10, < 1.15
                ((" >= 1.10, < 1.15") ">=1.10")))))))
    (native-inputs
     (list nss-certs-for-test
           python-hatch-vcs
           python-hatchling
           python-nbval
           python-netcdf4
           python-pixell
           python-psutil
           python-pytest
           python-pytest-astropy
           python-setuptools-scm
           python-xarray))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-healpy
           python-numba
           python-numpy
           python-scipy
           python-toml))
    (home-page "https://pysm3.readthedocs.io/")
    (synopsis "Sky emission simulations for Cosmic Microwave Background experiments")
    (description
     "PySM generates full-sky simulations of Galactic emissions in intensity
and polarization relevant to @acronym{Cosmic Microwave Background, CMB}
experiments.  It is a large refactor of
@url{https://github.com/bthorne93/PySM_public, PySM 2} focused on reducing
memory usage, improving performance and run in parallel with MPI.")
    (license license:bsd-3)))

(define-public python-pyspedas
  (package
    (name "python-pyspedas")
    (version "2.1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spedas/pyspedas")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ifgbrswn829dqqjrz61qr52xd04s90rnd9ixz7yvrwj0kf72hxv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Netowrk access is required and set up of geopack.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-aioboto3
           python-astropy
           python-cdasws
           python-cdflib
           python-fsspec
           python-geopack
           python-hapiclient
           python-matplotlib
           python-netcdf4
           python-numpy
           python-pandas
           python-pywavelets
           python-requests
           python-s3fs
           python-scipy
           python-setuptools
           python-spacepy
           python-xarray))
    (home-page "https://spedas.org")
    (synopsis "Python Space Physics Environment Data Analysis Software")
    (description
     "The Python-based Space Physics Environment Data Analysis Software
(PySPEDAS) framework supports multi-mission, multi-instrument retrieval,
analysis, and visualization of heliophysics time series data.")
    (license license:expat)))

(define-public python-pysynphot
  ;; XXX: 2.0.0 was released in 2021 there are a lot of changes since that
  ;; time and it failed to build with python-astropy 6.0.0, use the latest
  ;; upstream commit for now.
  (let ((commit "a5e76c398f5b03192fa54659f81e7e1a929d9f7c")
        (revision "1"))
    (package
      (name "python-pysynphot")
      (version (git-version "2.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/spacetelescope/pysynphot")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1a1gr39jl0ivc9wviwlbn1hq542chd2psy23hjxpjrhq33ppa7bn"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        ;; tests: 189 passed, 213 skipped, 3 xfailed
        #:phases
        #~(modify-phases %standard-phases
            ;; NumPy2 should work even though not officially supported.
            ;; See <https://github.com/spacetelescope/pysynphot/pull/164>
            (add-after 'unpack 'relax-dependencies
              (lambda _
                (substitute* "setup.py"
                  (("'numpy<2'") "'numpy'"))))
            (add-before 'check 'set-env-data-path
              (lambda _
                (setenv "PYSYN_CDBS" (string-append #$output "/crds")))))))
      (native-inputs
       (list python-pytest
             python-pytest-remotedata
             python-setuptools
             python-setuptools-scm))
      (propagated-inputs
       (list python-astropy
             python-beautifulsoup4
             python-numpy
             python-pytest-astropy-header
             python-six))
      (home-page "https://github.com/spacetelescope/pysynphot")
      (synopsis "Python Synthetic Photometry Utilities")
      (description
       "Astrolib PySynphot (hereafter referred to only as pysynphot) is an
object-oriented replacement for STSDAS SYNPHOT synthetic photometry package in
IRAF.  @code{pysynphot} simulates photometric data and spectra as they are
observed with the Hubble Space Telescope (HST).  Passbands for standard
photometric systems are available, and users can incorporate their own filters,
spectra, and data.")
      (license license:bsd-3))))

(define-public python-pyvo
  (package
    (name "python-pyvo")
    (version "1.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/pyvo")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x9qwcvhap7bw86j1y3hfsdyw3kvsax8sglj6wgb4p3mgzkr82cv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 483 passed, 59 skipped, 1 xfailed
      #:test-flags
      #~(list "--pyargs" "pyvo")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest-astropy
           python-pytest-doctestplus
           python-pytest-timeout
           python-requests-mock
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-requests
           ;; [optioal]
           python-defusedxml
           python-pillow))
    (home-page "https://github.com/astropy/pyvo")
    (synopsis "Access Virtual Observatory data and services")
    (description
     "PyVO is a package providing access to remote data and services of the
Virtual observatory (VO) using Python.")
    (license license:bsd-3)))

(define-public python-pyxsim
  (package
    (name "python-pyxsim")
    (version "4.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyxsim" version))
       (sha256
        (base32 "1y6m8g1n9cky12avmpaqxqym8n5kwrs3m6r7wzcms9779r3sfla5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Tests require additional data, check if it may be packaged
      ;; separately, see tests/ci_install.sh.
      ;; - http://yt-project.org/data
      ;;   - enzo_tiny_cosmology 419MiB
      ;;   - GasSloshingLowRes 1GiB
      ;;   - FIRE_M12i_ref11 209MiB
      ;; - http://hea-www.cfa.harvard.edu/~jzuhone/
      ;;   - pyxsim22.tar.gz 12MiB
      #:tests? #f))
    (native-inputs
     (list python-cython
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-numpy
           python-scipy
           python-soxs
           python-tqdm
           python-unyt
           python-yt))
    (home-page "https://hea-www.cfa.harvard.edu/~jzuhone/pyxsim/")
    (synopsis "Simulating X-ray observations from astrophysical sources")
    (description
     "This package implements functionality for simulating X-ray emission from
astrophysical sources.

X-rays probe the high-energy universe, from hot galaxy clusters to compact
objects such as neutron stars and black holes and many interesting sources in
between.  pyXSIM makes it possible to generate synthetic X-ray observations of
these sources from a wide variety of models, whether from grid-based
simulation codes such as FLASH, Enzo, and Athena, to particle-based codes such
as Gadget and AREPO, and even from datasets that have been created 'by hand',
such as from NumPy arrays.  pyXSIM also provides facilities for manipulating
the synthetic observations it produces in various ways, as well as ways to
export the simulated X-ray events to other software packages to simulate the
end products of specific X-ray observatories.")
    (license license:bsd-3)))

(define-public python-raccoon
  (package
    (name "python-raccoon")
    (version "1.0.0")
    (source
     (origin
       ;; PyPi tarball lacks tests.
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ajshajib/raccoon")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hn8g7zxga47yhk4y9nrbnz0n7apflczlaszr79h4lg6b4v4h9f4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-join
                    ;; Three tests fail with error: AttributeError: module
                    ;; 'numpy' has no attribute 'trapezoid'.
                    (list "not test_clean_cube"
                          "test_clean_cube_with_min_n_amplitude_and_min_n_f"
                          "test_clean_cube_with_wiggle_detection_thresholds")
                    " and not "))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scipy
           python-statsmodels
           python-tqdm))
    (home-page "https://github.com/ajshajib/raccoon")
    (synopsis "Clean modulation due to resampling noise in the JWST/NIRSpec IFS spectra")
    (description
     "Package Raccoon cleans the \"wiggles\" (i.e., low-frequency sinusoidal
artifacts) in the JWST-NIRSpec IFS (integral field spectroscopy) data.  These
wiggles are caused by resampling noise or aliasing artifacts.")
    (license license:bsd-3)))

(define-public python-rad
  (package
    (name "python-rad")
    (version "1.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "rad" version))
       (sha256
        (base32 "1pdhbvginkd9b4w7lg0c6sgi22mb8nhgh6d6f3alsk3k49viqvw9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 5571 passed, 164 skipped, 27 xfailed
      #:test-flags
      ;; Tests try to detec version by Git tag.
      #~(list "--ignore=tests/test_versioning.py")))
    (native-inputs
     (list python-pytest
           python-crds-minimal
           python-pytest-asdf-plugin
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-astropy
           python-asdf-standard
           python-deepdiff
           python-pyyaml
           python-semantic-version))
    (home-page "https://github.com/spacetelescope/rad")
    (synopsis "Roman Attribute Dictionary")
    (description
     "@acronym{RAD, The Roman Attribute Dictionary} is package which defines
schemas for the Nancy Grace Roman Space Telescope shared attributes for
processing and archive.  These schemas are schemas for the ASDF file file
format, which are used by ASDF to serialize and deserialize data for the Nancy
Grace Roman Space Telescope.")
    (license license:bsd-3)))

(define-public python-radio-beam
  (package
    (name "python-radio-beam")
    (version "0.3.10")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "radio_beam" version))
       (sha256
        (base32 "0si78wmp3gmhfaw3i7sgx9wxfssm5wxgr4fzvj56w084yjsly8fj"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest-astropy python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-packaging
           python-scipy))
    (home-page "https://radio-beam.readthedocs.io/en/latest/")
    (synopsis "Operations for radio astronomy beams with Astropy")
    (description
     "Radio Beam is a simple toolkit for reading beam information from FITS
headers and manipulating beams.
Some example applications include:
@itemize
@item Convolution and deconvolution
@item Unit conversion (Jy to/from K)
@item Handle sets of beams for spectral cubes with varying resolution between
channels
@item Find the smallest common beam from a set of beams
@item Add the beam shape to a matplotlib plot
@end itemize")
    (license license:bsd-3)))

(define-public python-radiospectra
  (package
    (name "python-radiospectra")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sunpy/radiospectra")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bv9j9p0sarg8cqlfmj838m33mms0f7jmf483lnxx7i331j152b8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (substitute* "pytest.ini"
                ;; ModuleNotFoundError: No module named 'pyparsing.warnings'
                ((".*pyparsing.warnings.*") ""))))
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-pytest-doctestplus
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm
           python-sunpy-soar))
    (propagated-inputs
     (list python-cdflib
           python-matplotlib
           python-numpy
           python-scipy
           python-sunpy))
    (home-page "https://docs.sunpy.org/projects/radiospectra")
    (synopsis "Support for radio spectra on solar physics")
    (description
     "@code{radiospectra} provides support for some type of radio spectra in
solar physics.")
    (license license:bsd-2)))

(define-public python-regions
  (package
    (name "python-regions")
    (version "0.13")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "regions" version))
       (sha256
        (base32 "0p72cx2wbxyr7jwmvcfr4pblg4c8scvb9sydc57pwjxqplms09j0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1112 passed, 8 skipped, 13 xfailed
      #:test-flags
      #~(list "--pyargs" "regions"
              "--numprocesses" (number->string (parallel-job-count))
              ;; Points on cycle comparison is slightly defer.
              "-k" "not test_matches_shapely[point2-covers]")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "regions"))))))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-pytest-arraydiff
           python-pytest-astropy
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           ;; [optional]
           python-matplotlib
           python-shapely))
    (home-page "https://github.com/astropy/regions")
    (synopsis "Package for region handling")
    (description "Regions is an Astropy package for region handling.")
    (license license:bsd-3)))

(define-public python-regularizepsf
  (package
    (name "python-regularizepsf")
    (version "1.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/punch-mission/regularizepsf")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05gq4yjcl48jbv22xdhq0fr7yr7884zpkqmbbnd4lzb2dkkbkv7f"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 59 passed, 2 deselected, 26 warnings
      #:test-flags
      ;; ValueError: RICE_1 compression doesn't support 64 integers, but data
      ;; cannot be converted to 32 bits without overflow.
      #~(list (string-append "--deselect=tests/test_psf.py"
                             "::test_arraypsf_saves_and_loads[fits]")
              (string-append "--deselect=tests/test_transform.py"
                             "::test_transform_saves_and_loads[fits]"))))
    (native-inputs
     (list python-pytest
           python-pytest-mpl
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-matplotlib
           python-numpy
           python-scikit-image
           python-scipy
           python-sep))
    (home-page "https://github.com/punch-mission/regularizepsf")
    (synopsis "Point spread function modeling and regularization")
    (description
     "This package implements functionality of @acronym{Point Spread Function,
PSF} describing how the optical system spreads light from sources.")
    (license license:expat)))

(define-public python-reproject
  (package
    (name "python-reproject")
    (version "0.21.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/reproject")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09baxyglv327cvsjy7mp9xp4dkm6w78v8gb9afvixqqvj259bq92"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 2293 passed, 573 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              "--pyargs" "reproject"
              ;; Failed to download
              ;; <https://datacenter.iers.org/data/9/finals2000A.all>.
              "-k" (string-append "not test_solar_wcs"
                                  " and not test_negative_lon_cdelt"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (delete-file-recursively "reproject")
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-asdf
           python-cython
           python-extension-helpers
           python-gwcs
           python-pytest-astropy
           python-pytest-xdist
           python-pyvo
           python-setuptools-scm
           python-shapely
           python-sunpy-minimal
           python-tqdm))
    (propagated-inputs
     (list python-astropy
           python-astropy-healpix
           python-dask
           python-dask-image
           python-fsspec
           python-numpy
           python-pillow
           python-pyavm
           python-scipy
           python-zarr
           ;; [optional]
           python-shapely))
    (home-page "https://reproject.readthedocs.io")
    (synopsis "Astronomical image reprojection in Python")
    (description
     "This package provides a functionality to reproject astronomical images
using various techniques via a uniform interface, where reprojection is the
re-gridding of images from one world coordinate system to another e.g.
changing the pixel resolution, orientation, coordinate system.")
    (license license:bsd-3)))

(define-public python-roman-datamodels
  (package
    (name "python-roman-datamodels")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/roman_datamodels")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06zh3frg2mm5mq987i2jar10583h9pg3rgymqcpdsjgzb9b0ggiv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 6181 passed, 1 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-env
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pandas
           python-pytest
           python-pytest-doctestplus
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-astropy
           python-asdf-standard
           python-astropy
           python-gwcs
           python-lz4
           python-numpy
           python-pyarrow
           python-rad
           python-semantic-version))
    (home-page "https://github.com/spacetelescope/roman_datamodels")
    (synopsis "Roman Datamodels Support")
    (description
     "This package provides a Python package of Roman Datamodels for the
calibration pipelines started with the @acronym{JWST, James Webb Space
Telescope} calibration pipelines.  The goal for the JWST pipelines was motivated
primarily by the need to support FITS data files, specifically with isolating
the details of where metadata and data were located in the FITS file from the
representation of the same items within the Python code.  That is not a concern
for Roman since FITS format data files will not be used by the Roman calibration
pipelines.")
    (license license:bsd-3)))

(define-public python-roman-technical-information
  (package
    (name "python-roman-technical-information")
    (version "1.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "roman_technical_information" version))
       (sha256
        (base32 "1zlddw389zw9198yvymir1yf9prlk77minb5y8fcgmjkflz5vvj9"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f)) ;no tests
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-pyyaml))
    (home-page "https://github.com/RomanSpaceTelescope/roman-technical-information")
    (synopsis "Roman Space Telescope technical information")
    (description
     "This package provides technical information related to the Nancy Grace
Roman Space Telescope (Roman), its Wide Field Instrument (WFI), and its
Coronagraph technology demonstration (Coronagraph).")
    (license license:cc0)))

(define-public python-romancal
  (package
    (name "python-romancal")
    (version "1.2.0rc1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/romancal")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w0yrr7wdgxpqgpvqv34a22z6b7arpvx27mpyp9gw62z1yxig16x"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Tests fail during collection, requiring access to CRDS server.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("drizzle>=2.2.0,<2.3.0") "drizzle")
                (("roman_datamodels>=1.1,<1.2") "roman_datamodels")
                (("romanisim>=0.14,<0.15") "romanisim")))))))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-astropy
           python-astropy
           python-crds
           python-drizzle
           python-gwcs
           python-jsonschema
           python-numpy
           python-pandas
           python-photutils
           python-pyarrow
           python-requests
           python-roman-datamodels
           python-romanisim
           python-scipy
           python-spherical-geometry
           python-stcal
           python-stpipe
           python-stsci-imagestats
           python-tweakwcs
           ;; [optional]
           python-pysiaf
           ;; python-roman-photoz     ;not packed yet in Guix
           python-stpreview))
    (home-page "https://github.com/spacetelescope/romancal")
    (synopsis "Nancy Grace Roman Space Telescope observations processing library")
    (description
     "This package implements a functionality for calibration of science
observations from the Nancy Grace Roman Space Telescope.")
    (license license:bsd-3)))

(define-public python-romanisim
  (package
    (name "python-romanisim")
    (version "0.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/romanisim")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16zksyi0qgybx1v7fxa175f7k1xqwsqsdshi7izl9mh0gjqhgpfv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 113 passed, 2 skipped, 8 deselected, 4 warnings
      #:test-flags
      #~(list "--pyargs" "romanisim"
              ;; TODO: python-stpsf needs to be packaged with test data:
              ;; OSError: Couldn't read the version number from
              ;; /tmp/data/stpsf-data/version.txt. (Do you need to update the
              ;; STPSF data? See
              ;; https://stpsf.readthedocs.io/en/stable/installation.html#data-install
              ;; for a link to the latest version.)
              "--ignore-glob=*/tests/test_psf.py"
              "--ignore-glob=*/tests/test_image.py"
              ;; Network access is required.
              "-k" (string-join
                    (list "not test_exptime_array"
                          "test_inverse_then_linearity"
                          "test_make_dummy_catalog"
                          "test_make_gaia_stars"
                          "test_scaling"
                          "test_simulate_cps"
                          "test_simulate_vs_cps"
                          "test_wcs_crds_match")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "."))
                (close port))))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-cython
           python-ci-watson
           python-pytest
           python-pytest-doctestplus
           python-pytest-openfiles
           python-setuptools
           python-setuptools-scm
           python-stpsf))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-astropy-healpix
           python-astroquery
           python-crds
           python-defusedxml
           python-galsim
           python-gwcs
           python-numpy
           python-photutils
           python-roman-datamodels
           python-roman-technical-information))
    (home-page "https://github.com/spacetelescope/romanisim")
    (synopsis "Nancy Grace Roman Space Telescope WFI Simulator")
    (description
     "@code{romanisim} is a Galsim-based simulator of imaging data from the
@acronym{WFI,Wide Field Instrument} on the @url{https://roman.gsfc.nasa.gov/,
Nancy Grace Roman Space Telescope} (pronounced roman-eye-sim, stylized Roman
I-Sim).  It uses Galsim to render astronomical scenes, WebbPSF to model the
point spread function, and CRDS to access the calibration information needed
to produce realistic WFI images.")
    ;; LICENSE.rst Association of Universities for Research in Astronomy (AURA)
    (license license:bsd-3)))

(define-public python-sbpy
  (package
    (name "python-sbpy")
    (version "0.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sbpy" version))
       (sha256
        (base32 "1dvc9ihzziyw69a0h1f3wr7jzzp4v8zm9x71fasw4sx2i0vab21v"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 590 passed, 108 skipped, 287 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Unit conversions between flux density and Vega-based
              ;; magnitudes use the `astropy.units equivalency system
              ;; <https://docs.astropy.org/en/stable/units/equivalencies.html#unit-equivalencies>`_.
              ;; sbpy's :func:`~sbpy.units.spectral_density_vega` provides the
              ;; equivalencies, which astropy would use to convert the units.
              ;; The function requires a wavelength, frequency, or bandpass:
              "--deselect=docs/sbpy/units.rst::units.rst")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-pytest-doctestplus
           python-pytest-remotedata
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           ;; [optional]
           python-ads
           python-astroquery
           python-ginga
           python-photutils
           ;; python-pyoorb     ;not packed yet in Guix
           python-pyyaml
           python-scipy
           python-synphot))
    (home-page "https://sbpy.org")
    (synopsis "Python module for small-body planetary astronomy")
    (description
     "@code{sbpy} is a package for small-body planetary astronomy.  It is
meant to supplement functionality provided by @code{astropy} with functions
and methods that are frequently used in the context of planetary astronomy
with a clear focus on asteroids and comets.
Features:
@itemize
@item observation planning tools tailored to moving objects
@item photometry models for resolved and unresolved observations
@item wrappers and tools for astrometry and orbit fitting
@item spectroscopy analysis tools and models for reflected solar light and
emission from gas
@item cometary gas and dust coma simulation and analysis tools
@item asteroid thermal models for flux estimation and size/albedo estimation
@item image enhancement tools for comet comae and PSF subtraction tools
@item lightcurve and shape analysis tools
@item access tools for various databases for orbital and physical data, as
well as ephemerides services
@end itemize")
    (license license:bsd-3)))

(define-public python-sep
  (package/inherit libsep
    (name "python-sep")
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "test.py")))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-numpy))
    (synopsis "Python library for Source Extraction and Photometry")))

(define-public python-sgp4
  (package
    (name "python-sgp4")
    (version "2.27")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/brandon-rhodes/python-sgp4")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0k55j7ki2w4bv04hr7ds9pv69hkcg8a0br4wf9mfzp2bpkjajk42"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'custom
           #:test-flags #~(list "-m" "sgp4.tests")))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/brandon-rhodes/python-sgp4")
    (synopsis "Track earth satellite TLE orbits using SGP4")
    (description
     "This package provides a Python implementation for computations of the
position and velocity of an earth-orbiting satellite, given the satellite’s
@acronym{TLE, Two-line element set} orbital elements from a source like
@url{CelesTrak, https://celestrak.org/}.

It implements the most recent version of @acronym{SGP4, Simplified General
Perturbation models}, and is regularly run against the SGP4 test suite to make
sure that its satellite position predictions agree to within 0.1 mm with the
predictions of the standard distribution of the algorithm.  This error is far
less than the 1–3 km/day by which satellites themselves deviate from the ideal
orbits described in TLE files.")
    (license license:expat)))

(define-public python-sirilic
  (package
    (name "python-sirilic")
    (version "2.0.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.com/free-astro/sirilic")
              (commit (string-append "V." version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14agijhy85162rrnnxdvlfwpps1jl7ar0mkmvllzc208naxma61m"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;no tests
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'prepare-python-module-setuptools
            (lambda _
              (call-with-output-file "pyproject.toml"
                (lambda (port)
                  (format port "[build-system]
requires = ['setuptools']
build-backend = 'setuptools.build_meta'
[project]
name = 'sirilic'
version = ~s
description = ~s
[tool.setuptools.packages.find]
include = ['sirilic*']
namespaces = true"
                          #$version
                          #$(package-description this-package)))))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-requests
           python-wxpython))
    (home-page "https://gitlab.com/free-astro/sirilic")
    (synopsis "Acquisition files preparation software to process with SiriL")
    (description
     "This package provides a plugin for SiriL, see the installation guide on
the project's @url{https://gitlab.com/free-astro/sirilic/-/wikis/home, Wiki}.

SiriLic (SiriL's Interactif Companion) is a software for preparing
acquisition files (raw, Biases, Flat and Dark) for processing with SiriL
software.

Features:
@itemize
@item structuring the SiriL working directory into sub-folders
@item convert Raw, Biases , Dark or Flat files into SiriL sequence
@item automatically generate the SiriL script according to the files present
and the options
@item batch process multiple channel and sessions
@end itemize")
    (license license:gpl3)))

(define-public python-skyfield
  (package
    (name "python-skyfield")
    (version "1.55")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/skyfielders/python-skyfield")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1506xv93c6n2pynflbssn74d6cpdp4jadr22jx6zsi91mrk7kr4b"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 584 passed
      #:test-flags
      #~(list "-m" "assay" "--batch" "skyfield.tests")
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? test-flags #:allow-other-keys)
              (when tests?
                (with-directory-excursion "ci"
                  (apply invoke "python" test-flags))))))))
    (native-inputs
     (list nss-certs-for-test
           python-assay
           python-pandas-minimal
           python-pytz
           python-setuptools))
    (propagated-inputs
     (list python-certifi
           python-jplephem
           python-numpy
           python-sgp4))
    (home-page "https://rhodesmill.org/skyfield/")
    (synopsis "Astronomy for Python")
    (description
     "Skyfield computes positions for the stars, planets, and satellites in
orbit around the Earth.")
    (license license:expat)))

(define-public python-slitronomy
  (package
    (name "python-slitronomy")
    (version "0.3.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "slitronomy" version))
       (sha256
        (base32 "0hpffl0icf63ski1f0j06a0wnaawh5gy24w5a3h4rzgkp8rrmhck"))))
    (build-system pyproject-build-system)
    (arguments
     ;; TODO: Tests depend on lenstronomy, not packaged yet.
     (list #:tests? #f))
    (native-inputs
     (list python-pytest python-setuptools))
    (propagated-inputs
     (list python-configparser
           python-numpy))
    (home-page "https://github.com/aymgal/SLITronomy")
    (synopsis "Sparse Linear Inversion Technique for lenstronomy")
    (description
     "This package provides an Updated and improved version of the
@acronym{Sparse Lens Inversion Technique, SLIT}, developed within the
framework of lens modelling software lenstronomy.")
    (license license:expat)))

(define-public python-sncosmo
  (package
    (name "python-sncosmo")
    (version "2.13.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sncosmo/sncosmo")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16l3lizbya9b2mm10qb3yvjwf94shz3lx5ym0lic5adxxhnclykv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 84 passed, 4 skipped, 515 deselected
      #:test-flags
      ;; Network access is required.
      #~(list "-m" "not might_download"
              "--deselect=tests/test_models.py::test_G10"
              "--deselect=tests/test_models.py::test_C11")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp")
              (copy-recursively "sncosmo/tests" "tests")
              (delete-file-recursively "sncosmo" ))))))
    (native-inputs
     (list python-iminuit
           python-cython
           python-pytest
           python-pytest-xdist
           python-pytest-astropy
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-extinction
           python-h5py
           python-looseversion
           python-numpy
           python-pyyaml
           python-scipy))
    (home-page "https://sncosmo.readthedocs.org")
    (synopsis "Package for supernova cosmology based on astropy")
    (description
     "SNCosmo is a Python library for supernova cosmology analysis.  It aims
to make such analysis both as flexible and clear as possible.")
    (license license:bsd-3)))

(define-public python-sndata
  (package
    (name "python-sndata")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch) ; no tests data in the PyPI tarball
       (uri (git-reference
             (url "https://github.com/sncosmo/SNData")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jci6ry2b8jylda4v7zhl857pifslpnslrbj2207nz4hw43nz3mp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-join
                    ;; Network access is required for these tests.
                    (list "not test_duplicate_obj_id_strings"
                          "test_obj_id_as_str"
                          "test_coordinates_0_0"
                          "test_bad_table_id_err"
                          "test_cache_not_mutated"
                          "test_comments_not_in_metadata"
                          "test_get_zp"
                          "test_id_joining"
                          "test_ids_are_sorted"
                          "test_jd_time_format"
                          "test_join_id_string_error"
                          "test_minimal_metadata_keys"
                          "test_no_duplicate_aliases"
                          "test_no_empty_data_tables"
                          "test_no_empty_ids"
                          "test_paper_tables_are_parsed"
                          "test_sncosmo_registered_band_names"
                          "test_standard_column_names"
                          "test_unique_ids")
                    " and not "))))
    (native-inputs
     (list nss-certs-for-test
           python-cython
           python-poetry-core
           python-pytest))
    (propagated-inputs
     (list python-astropy
           python-beautifulsoup4
           python-numpy
           python-pandas
           python-pytz
           python-pyyaml
           python-requests
           python-sncosmo
           python-tqdm))
    (home-page "https://sndata.readthedocs.io/en/latest/")
    (synopsis "Interface for data published by various supernova surveys")
    (description
     "SNData provides an access to data releases published by a variety of
supernova (SN) surveys.  It is designed to support the development of scalable
analysis pipelines that translate with minimal effort between and across data
sets.  A summary of accessible data is provided below.  Access to additional
surveys is added upon request or as needed for individual research projects
undertaken by the developers.")
    (license license:gpl3+)))

(define-public python-so-noise-models
  (let ((commit "fac881eb5ee012673d8994443caa3c6ad7fac2b6")
        (revision "0"))
    (package
      (name "python-so-noise-models")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch) ; no release on PyPI
         (uri (git-reference
               (url "https://github.com/simonsobs/so_noise_models")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "02ridxr3a8dx2nwsv386fxin4qs5f7h6q5sk28n9jprgnmgzzsfa"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        #:tests? #f)) ; no tests
      (native-inputs
       (list python-setuptools))
      (propagated-inputs
       (list python-matplotlib
             python-numpy))
      (home-page "https://github.com/simonsobs/so_noise_models")
      (synopsis "Simons Observatory N(ell) noise models")
      (description
       "This package provides N(ell) noise curve projection code for the
Simons Observatory.  The intention is that the full history of noise models
will be provided to supplement published projections and simulations.")
      (license license:bsd-2))))

(define-public python-soxs
  (package
    (name "python-soxs")
    (version "5.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "soxs" version))
       (sha256
        (base32 "05rxp5avbpd80rs4gnf974g5w3ac158f1z06d4ascd8rsbn60yib"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Tests require additional data, check if it may be packed
      ;; separately, see tests/ci_install.sh.
      ;; - http://hea-www.cfa.harvard.edu/~jzuhone
      ;;   - soxs_test_data_16.tar.gz 235MiB
      #:tests? #f))
    (native-inputs
     (list python-cython
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-appdirs
           python-astropy
           python-h5py
           python-numpy
           python-pooch
           python-pyyaml
           python-regions
           python-scipy
           python-tqdm))
    (home-page "https://hea-www.cfa.harvard.edu/soxs/")
    (synopsis "Simulated Observations of X-ray Sources")
    (description
     "SOXS is a software suite which can create simulated X-ray observations
of astrophysical sources with almost any existing or planned X-ray
observatory.  The goal of SOXS is to provide a comprehensive set of tools to
design source models and convolve them with simulated models of X-ray
instruments.  This package was originally developed to support the
@url{https://www.lynxobservatory.org/,Lynx X-ray Observatory} mission concept,
but has evolved to support other missions as well.")
    ;; SOXS is licensed under the terms of the Modified BSD License (also
    ;; known as New or Revised BSD).
    (license license:bsd-3)))

(define-public python-space-dolphin
  (package
    (name "python-space-dolphin")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ajshajib/dolphin")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0h4x7kd48slzpa64abj0slfvc422jvzig3wb4ybli8ryjaf85ma4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 118 passed, 8 deselected, 2707 warnings
      #:test-flags
      #~(list "--ignore=test/test_ai/test_modeler.py"
              "--ignore=test/test_ai/test_vision.py"
              "--ignore=test/test_pipeline.py"
              "--ignore=test/test_util/test_jax_util.py"
              "--ignore=test/test_preprocessing/test_psf.py"    ;starred
              #$@(map (lambda (ls) (string-append "--deselect=test/"
                                                  (string-join ls "::")))
                      ;; Depends on Jax.
                      '(("test_processor/test_core.py" "TestProcessor"
                         "test_swim")
                        ;; TODO: Report upstram on failing tests.
                        ;; TypeError: ModelBandPlot.source_plot() missing 2
                        ;; required positional arguments: 'numPix' and
                        ;; 'deltaPix_source'
                        ("test_analysis/test_output.py" "TestOutput"
                         "test_plot_model_overview")
                        ;; TypeError: matplotlib.axes._axes.Axes.matshow() got
                        ;; multiple values for keyword argument 'vmax'
                        ("test_analysis/test_output.py" "TestOutput"
                         "test_plot_model_decomposition")
                        ;; TypeError: ModelBandPlot.source() got an unexpected
                        ;; keyword argument 'delta_pix'
                        ("test_analysis/test_output.py" "TestOutput"
                         "test_get_magnification_extended_source")
                        ;; AttributeError: 'LensEquationSolver' object has no
                        ;; attribute 'find_bright_image'. Did you mean:
                        ;; 'findBrightImage'?
                        ("test_analysis/test_output.py" "TestOutput"
                         "test_get_magnification_point_source")
                        ;; Network access is required.
                        ("test_processor/test_files.py" "TestFileSystem"
                         "test_get_trained_model_file_path")
                        ;; ModuleNotFoundError: No module named 'jax'
                        ("test_processor/test_config.py" "TestModelConfig"
                         "test_get_kwargs_likelihood"))))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;;  RuntimeError: cannot cache function 'rotate': no locator
              ;;  available for file '<...>/lenstronomy/Util/util.py'.
              (setenv "NUMBA_CACHE_DIR" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-corner
           python-emcee
           python-gdown
           python-h5py
           python-lenstronomy
           python-matplotlib
           python-numpy
           python-photutils
           python-psfr
           python-ruamel.yaml
           python-schwimmbad
           python-scipy
           ;; python-starred-astro ;depends on python-jax
           ;; python-tensorflow
           python-tqdm))
    (home-page "https://github.com/ajshajib/dolphin")
    (synopsis "Automated pipeline for lens modeling based on lenstronomy")
    (description
     "This package implements a functionality of AI-powered automated pipeline
for lens modeling, with lenstronomy as the modeling engine.

Features:
@itemize
@item AI-automated forward modeling for large samples of galaxy-scale lenses
@item flexible: supports both fully automated and semi-automated (with user
tweaks) modes
@item multi-band lens modeling made simple
@item supports both galaxy–galaxy and galaxy–quasar systems
@item effortless syncing between local machines and @acronym{High-Performance
Computing Cluster, HPCC}
@end itemize")
    (license license:bsd-3)))

(define-public python-spacepy
  (package
    (name "python-spacepy")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacepy/spacepy")
              (commit (string-append "release-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i9657j4qll3f8z20n9md93yh35n0vjj32k522bdqxq5pda8dng0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests:
      #:test-flags
      #~(list "--ignore=developer/"
              ;; Tests depend on https://cdf.gsfc.nasa.gov/.
              "--ignore=tests/test_all.py"
              "--ignore=tests/test_coordinates.py"
              "--ignore=tests/test_datamodel.py"
              "--ignore=tests/test_irbempy.py"
              "--ignore=tests/test_pycdf.py"
              "--ignore=tests/test_pycdf_istp.py"
              "--ignore=tests/test_time.py"
              ;; AssertionError: Lists differ: ['[sp[38 chars]cePy UNRELEASED
              ;; default test entry: value\n', [38 chars]]\n'] != ['[sp[38
              ;; chars]cePy 0.7.0 default test entry: value\n', '#tes[33
              ;; chars]]\n']
              (string-append "--deselect=tests/test_base.py::"
                             "SpacepyConfigTests::"
                             "testWriteDefaultsMultipleSections"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "spacepy"))))))
    (native-inputs
     (list gfortran
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-matplotlib
           python-numpy
           python-dateutil
           python-scipy))
    (home-page "https://github.com/spacepy/spacepy")
    (synopsis "Tools for Space Science Applications")
    (description
     "SpacePy is a package for Python, targeted at the space sciences, that
aims to make basic data analysis, modeling and visualization easier.  It
builds on the capabilities of NumPy and MatPlotLib packages.")
    (license license:psfl)))

(define-public python-spacetrack
  (package
    (name "python-spacetrack")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "spacetrack" version))
       (sha256
        (base32 "14qmlnvjh74b9cy9m1km8y56ib8rfh3cd63vkzjb98jnny3mwhr1"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatchling
           python-pytest
           python-pytest-httpx2
           python-trio))
    (propagated-inputs
     (list python-anyio
           python-filelock
           python-httpx2
           python-logbook
           python-outcome
           python-platformdirs
           python-represent
           python-rush))
    (home-page "https://github.com/python-astrodynamics/spacetrack")
    (synopsis "Python client for space-track.org")
    (description
     "@code{spacetrack} is a python module for @url{https://www.space-track.org/,
Space-Track} which promotes space flight safety, protection of the space
environment and the peaceful use of space worldwide by sharing space
situational awareness services and information with international satellite
owners/operators, academia and other entities.")
    (license license:expat)))

(define-public python-specreduce
  (package
    (name "python-specreduce")
    (version "1.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astropy/specreduce")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14c625a7mg0sznavkmjx1cbxwdrc41fwjsvj4xvyyg7ibx7qikwa"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 129 passed, 25 skipped
      #:test-flags
      #~(list "--pyargs" "specreduce"
              ;; Network access is required to download test data from
              ;; <https://raw.githubusercontent.com/pypeit/pypeit
              ;; /release/pypeit/data//arc_lines/lists/HeI_lines.dat>.
              "--ignore=specreduce/tests/test_tilt_correction.py"
              "--ignore=specreduce/tests/test_tilt_solution.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-home
            (lambda _
              ;; Relax matplotlib warning: ... because the default path
              ;; (/homeless-shelter/.config/matplotlib) is not a writable
              ;; directory ...
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-photutils
           python-pypeit-minimal
           python-pytest
           python-pytest-astropy
           python-pytest-mock
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-gwcs
           python-matplotlib
           python-numpy
           python-scipy
           python-specutils))
    (home-page "https://specreduce.readthedocs.io/")
    (synopsis "Spectroscopic Reductions")
    (description
     "This package implements functionality of spectroscopic reduction in
observations from Optical and @acronym{Near-infrared spectroscopy,NIR}
instruments.")
    (license (list license:bsd-3     ; licenses/LICENSE.rst, same as python-astropy
                   license:expat)))) ; licenses/KOSMOS_LICENSE

(define-public python-spectral-cube
  (package
    (name "python-spectral-cube")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/radio-astro-tools/spectral-cube")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01czj584fffs2py6mwg90kyqi7pi1bisq9kvgq5cw9x1vhxbgw8v"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; When --numprocesses is porvided tests fail randomly with error:
      ;; "thread(s) were leaked from test".
      #~(list "--pyargs" "spectral_cube")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "spectral_cube"))))))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-regions
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-casa-formats-io
           python-dask
           python-joblib
           python-numpy
           python-packaging
           python-radio-beam
           python-tqdm
           ;; [optional]
           python-distributed
           python-fsspec
           python-reproject
           python-scipy
           python-zarr))
    (home-page "https://spectral-cube.readthedocs.io/en/latest/")
    (synopsis "Library for reading and analyzing astrophysical spectral data cubes")
    (description
     "The spectral-cube package provides an easy way to read, manipulate,
analyze, and write data cubes with two positional dimensions and one spectral
dimension, optionally with Stokes parameters.

It provides the following main features:
@itemize
@item A uniform interface to spectral cubes, robust to the wide range of
conventions of axis order, spatial projections, and spectral units that exist
in the wild.
@item Easy extraction of cube sub-regions using physical coordinates.
@item Ability to easily create, combine, and apply masks to datasets.
@item Basic summary statistic methods like moments and array aggregates.
@item Designed to work with datasets too large to load into memory.
@end itemize")
    (license license:bsd-3)))

(define-public python-specutils
  (package
    (name "python-specutils")
    (version "2.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "specutils" version))
       (sha256
        (base32 "132hsjka0k0gkv2ikrps0l2zsy2md71r7gq5sxsjvsdygiwarqnv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 584 passed, 130 skipped, 1 deselected, 3 xfailed
      #:test-flags
      #~(list "--pyargs" "specutils"
              ;; Disabling test requiring access to download
              ;; <https://datacenter.iers.org/data/9/finals2000A.all>.
              ;; XXX: Check if test data may be packed as standalone package.
              "--deselect=tests/test_spectral_axis.py::test_create_spectral_axis")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home-env
            (lambda _
              ;; Tests require HOME to be set.
              ;;  Permission denied: '/homeless-shelter'
              (setenv "HOME" "/tmp")))
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "specutils"))))))
    (native-inputs
     (list python-matplotlib
           python-pytest-asdf-plugin
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm
           python-spectral-cube))
    (propagated-inputs
     (list python-asdf
           python-asdf-astropy
           python-astropy
           python-gwcs
           python-ndcube-minimal
           python-numpy
           python-scipy))
    (home-page "https://specutils.readthedocs.io/")
    (synopsis "Package for spectroscopic astronomical data")
    (description
     "@code{specutils} is a Python package for representing, loading,
manipulating,and analyzing astronomical spectroscopic data.  The generic data
containers and accompanying modules provide a toolbox that the astronomical
community can use to build more domain-specific packages.  For more details
about the underlying principles, see
@url{https://github.com/astropy/astropy-APEs/blob/main/APE13.rst, APE13}.")
    (license license:bsd-3)))

(define-public python-spherical-geometry
  (package
    (name "python-spherical-geometry")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/spherical_geometry")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "120wzvi6hf6n1qj0lpa1h2akdic4nk1nphgwglgib216az77xwfa"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Remove bundled library.
            (delete-file-recursively "libqd")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "spherical_geometry")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'preparations
            (lambda _
              ;; Use our own libraries in place of bundles.
              (setenv "USE_SYSTEM_QD" "1"))))))
    (native-inputs
     (list python-gwcs
           python-pytest
           python-pytest-astropy-header
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list qd))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/spacetelescope/spherical_geometry")
    (synopsis "Python astronimical package for handling spherical polygons")
    (description
     "The @code{spherical_geometry} library is a Python package for handling
spherical polygons that represent arbitrary regions of the sky.")
    ;; LICENSE.rst Association of Universities for Research in Astronomy (AURA)
    ;; QD_LIBRARY_LICENSE.rst for bandeled QD source
    (license license:bsd-3)))

(define-public python-spinifex
  (package
    (name "python-spinifex")
    (version "2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.astron.nl/RD/spinifex")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lz280ri9dxc9lpxhq5bd3pd500aari2d8db1s4ig48kac231d6i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 58 passed, 1 skipped, 11 deselected
      #:test-flags
      ;; Tests requiring remove data from
      ;; <http://cabrera.upc.es/upc_ionex_GPSonly-RINEXv3>.
      #~(list #$@(map (lambda (test) (string-append "--deselect=tests/" test))
                      (list "test_examples.py::test_example_notebook"
                            "test_fits_tools.py::test_get_integrated_rm_from_fits"
                            "test_fits_tools.py::test_get_metadata_from_fits"
                            "test_fits_tools.py::test_get_rm_from_fits"
                            "test_ionex_download.py::test_chapman_download"
                            "test_ionospheric.py::test_get_ionosphere"
                            "test_tomion.py::test_ionosphere_tomion"
                            "test_tomion.py::test_ionosphere_tomion_dual"
                            "test_tomion.py::test_ionosphere_tomionmultiple_days")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (substitute* "pyproject.toml"
                ((".*ignore::coverage.exceptions.CoverageWarning.*")
                 "")))))))
    (native-inputs
     (list python-hatch-vcs
           python-hatchling
           python-nbconvert
           python-pytest
           python-pytest-asyncio))
    (propagated-inputs
     (list python-astropy
           python-eval-type-backport
           python-fitscube
           python-h5py
           python-nest-asyncio
           python-numpy
           python-ppigrf
           python-pydantic
           python-pyiri
           python-requests
           python-unlzw-cython
           ;; [optional]
           python-casacore))
    (home-page "https://git.astron.nl/RD/spinifex")
    (synopsis "Correcting ionospheric Faraday rotation")
    (description
     "This package provides a pure Python tooling for ionospheric analyses in
radio astronomy, e.g. getting total electron content and rotation measure.")
    (license license:asl2.0)))

(define-public python-spisea
  (package
    (name "python-spisea")
    (version "2.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/MovingUniverseLab/SPISEA")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pb6xf851vc9js7wb8hh9cf7xk7fmzn66f1rxd55zyhbpkcvphyw"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Tests require additional data, see
      ;; <https://spisea.readthedocs.io/en/latest/getting_started.html>.
      ;; - https://archive.stsci.edu/hlsps/reference-atlases/
      ;;   - hlsp_reference-atlases_hst_multi_everything_multi_v10_sed.tar 741MiB
      ;; - https://archive.stsci.edu/hlsps/reference-atlases/
      ;;   - hlsp_reference-atlases_hst_multi_star-galaxy-models_multi_v3_synphot2.tar 84MiB
      #:tests? #f))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-pysynphot
           python-scipy))
    (home-page "https://spisea.readthedocs.io/en/stable/index.html")
    (synopsis "Stellar Population Synthesis Modeling")
    (description
     "SPISEA is an python package that generates single-age,
single-metallicity populations (i.e. star clusters). It gives the user control
over many parameters:

@itemize
@item cluster characteristics (age, metallicity, mass, distance)
@item total extinction, differential extinction, and extinction law
@item stellar evolution and atmosphere models
@item stellar multiplicity and Initial Mass Function
@item initial-Final Mass Relation
@item photometric filters
@end itemize")
    ;; Licensed under a 3-clause BSD style license - see LICENSE.rst
    ;; spisea/_astropy_init.py:
    (license (list license:gpl3+ license:bsd-3))))

(define-public python-statmorph
  ;; 0.7.2 (2026-02-10); the project might be not compatible with
  ;; python-photutils@3.1.1, there are not updates or available patches.
  ;; See: <https://github.com/vrodgom/statmorph/issues/18>.
  (package
    (name "python-statmorph")
    (version "0.7.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "statmorph" version))
       (sha256
        (base32 "1hab5yq0xjc3fzyd177bwsgainqzaxpdw423r73nzc5yqiqz9ji4"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-photutils
           python-scikit-image
           python-scipy
           ;; [optional]
           python-matplotlib))
    (home-page "https://github.com/vrodgom/statmorph")
    (synopsis "Non-parametric morphological diagnostics of galaxy images")
    (description
     "The package @code{statmorph} implements functionality of calculating
non-parametric morphological diagnostics of galaxy images (e.g., Gini-M_{20}
and CAS statistics), as well as fitting 2D Sérsic profiles.")
    (license license:bsd-3)))

(define-public python-stcal
  ;; 1.20.0 (2026-08-13); to support drizzle >= 3 and tweakwcs >= 9.
  (let ((commit "0d7730acb4d9831ae40787d5a916701d2eb4498f")
        (revision "1"))
  (package
    (name "python-stcal")
    (version (git-version "1.20.0" revision commit))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stcal")
              (commit commit)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bs3zmkml382fiz82k8i8ia9sz6fhvjmn8m714265msx7l3p53a7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 713 passed, 12 warnings
      #:test-flags
      #~(list "--pyargs" "stcal"
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Network access is required for the most of the tests to
              ;; download test data from
              ;; <s3://stpubdata/gaia/gaia_dr3/public/hats/gaia/>.
              "--ignore=tests/test_tweakreg.py"
              "tests")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "PYTHONPATH" ".")
              (delete-file-recursively "src"))))))
    (native-inputs
     (list python-cython
           python-psutil
           python-pytest
           python-pytest-xdist
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-astropy-healpix
           python-drizzle
           python-gwcs
           python-numpy
           python-pyarrow
           python-requests
           python-scikit-image
           python-scipy
           python-shapely
           python-spherical-geometry
           python-stsci-imagestats
           python-tweakwcs))
    (home-page "https://github.com/spacetelescope/stcal")
    (synopsis "STScI tools and algorithms used in calibration pipelines")
    (description "STScI tools and algorithms used in calibration pipelines.")
    (license license:bsd-3))))

(define-public python-stdatamodels
  (package
    (name "python-stdatamodels")
    (version "6.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stdatamodels")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d4iml3v20aba5fcicnd1dw6s028bbqxx4isfpjvksq5mq52l53i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1966 passed, 4 xfailed
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Disable tests requiring access to CRDS servers to download
              ;; ~500MiB of data.
              (string-append "--deselect=tests/jwst/datamodels/"
                             "test_schema_against_crds.py"
                             "::test_crds_selectors_vs_datamodel")
              ;; asdf.exceptions.AsdfFutureWarning: In the future failed node
              ;; conversion will by default generate a warning instead of an
              ;; error. Set AsdfConfig.warn_on_failed_conversion to True to
              ;; opt-in to the new behavior, or to False to silence this
              ;; warning.
              (string-append "--deselect=tests/jwst/transforms/"
                             "test_unsupported.py::test_load_unsupported"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "."))
                (close port))))
          (add-before 'check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-crds-minimal
           python-psutil
           python-pytest
           python-pytest-asdf-plugin
           python-pytest-doctestplus
           python-pytest-xdist
           python-scipy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-asdf-astropy
           python-asdf-transform-schemas
           python-astropy
           python-gwcs
           python-numpy))
    (home-page "https://github.com/spacetelescope/stdatamodels")
    (synopsis "STScI DataModel classes used in calibration pipelines")
    (description
     "Provides @code{DataModel}, which is the base class for data models
implemented in the @acronym{JWST, James Webb Space Telescope} and
@acronym{Roman, Nancy Grace Roman Space Telescope} calibration software.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure
;; size. Tests are left out in the main package to slim down native-inputs.
(define-public python-stdatamodels-minimal
  (package/inherit python-stdatamodels
    (name "python-stdatamodels-minimal")
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))))

(define-public python-stingray
  (package
    (name "python-stingray")
    (version "2.3.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stingray" version))
       (sha256
        (base32 "06zaykdxa3ky7smxl7aca5gm31asiw8n8w4n631z8016c4w7h7xc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-ipython-minimal
           python-objgraph
           python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm
           python-sgp4
           python-skyfield))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scipy
           ;; [optional]
           python-corner
           python-emcee
           ;; python-etils        ;not packaged yet in Guix
           python-fsspec
           python-h5py
           ;; python-jax          ;not packaged yet in Guix
           ;; python-jaxns        ;not packaged yet in Guix
           python-jplephem
           ;; python-lightkurve   ;not packaged yet in Guix
           python-numba
           python-numcodecs
           python-pandas
           python-pint-pulsar
           python-pyarrow
           ;; python-pyfftw       ;not packaged yet in Guix
           python-pyyaml
           python-statsmodels
           ;; python-tfp-nightly  ;not packaged yet in Guix
           ;; python-tinygp       ;not packaged yet in Guix
           python-typing-extensions
           ;; python-ultranest    ;not packaged yet in Guix
           python-xarray))
    (home-page "https://stingray.science")
    (synopsis "Time Series Methods For Astronomical X-ray Data")
    (description
     "Stingray is a Python library designed to perform times series analysis
and related tasks on astronomical light curves.  It supports a range of
commonly-used Fourier analysis techniques, as well as extensions for analyzing
pulsar data, simulating data sets, and statistical modelling.  Stingray is
designed to be easy to extend, and easy to incorporate into data analysis
workflows and pipelines.

It provides:
@itemize
@item a library of time series methods, including power spectra, cross
spectra, covariance spectra, lags, and so on;

@item a set of scripts to load FITS data files from different missions;

@item a light curve and event list simulator, with the ability to simulate
different kinds of variability and more complicated phenomena based on the
impulse response of given physical events (e.g. reverberation).
@end itemize")
    (license license:expat)))

(define-public python-stpipe
  (package
    (name "python-stpipe")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stpipe")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "019nk4kqwk3346mhagfcnlcrlplly4km1hhvjwzqm59whgq42h3b"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Replace reference to external configobj.
            (substitute* (find-files "." "\\.py$")
              (("from astropy.extern import configobj")
               "import configobj")
              (("from astropy.extern.configobj import validate")
               "import validate")
              (("from astropy.extern.configobj.configobj import ")
               "from configobj import ")
              (("from astropy.extern.configobj.validate import ")
               "from validate import "))))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 285 passed, 25 deselected
      #:test-flags
      #~(list #$@(map (lambda (test)
                        (string-append "--deselect=tests/test_step.py::"
                                       test))
                      ;; FileNotFoundError: Unable to fetch schema from
                      ;; non-file URL:
                      ;; http://stsci.edu/schemas/stpipe/step_config-1.1.0
                      (list "test_build_config_pipe_config_file"
                            "test_build_config_pipe_kwarg"
                            "test_build_config_step_config_file"
                            "test_build_config_step_kwarg"
                            "test_step_from_commandline_par_precedence"
                            "test_step_list_args"))
              #$@(map (lambda (test)
                        (string-append "--deselect=tests/"
                                       "test_asdf_parameters.py::"
                                       test))
                      (list "test_asdf_from_call"
                            "test_asdf_roundtrip_pipeline"
                            "test_export_config[step_obj0-expected0]"
                            "test_from_command_line"
                            "test_from_command_line_override"
                            "test_reftype"
                            "test_saving_pars"
                            "test_step_from_asdf"
                            "test_step_from_asdf_api_override"
                            "test_step_from_asdf_noname"))
              "--deselect=tests/test_config.py::test_step_config_from_asdf"
              "--deselect=tests/test_config.py::test_step_config_from_legacy_asdf"
              "--deselect=tests/test_config.py::test_step_config_to_asdf")))
    (native-inputs
     (list python-pytest
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm
           python-stdatamodels))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-crds
           python-importlib-metadata
           python-pyyaml))
    (home-page "https://github.com/spacetelescope/stpipe")
    (synopsis "STScI framework for calibration pipeline software")
    (description
     "This package provides base classes and command-line tools for
implementing calibration pipeline software.")
    ;; LICENSE Association of Universities for Research in Astronomy (AURA)
    (license license:bsd-3)))

(define-public python-stpreview
  (package
    (name "python-stpreview")
    (version "0.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stpreview" version))
       (sha256
        (base32 "1z7zpqyg7rl2sf311idzwckdshm86mkbbpknvq90gkxmqdaqas9q"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;depends on python-roman-datamodels@0.28
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-astropy
           python-gwcs
           python-matplotlib
           python-numpy
           python-scikit-image))
    (home-page "https://github.com/spacetelescope/stpreview")
    (synopsis "Build downsampled previews of STScI")
    (description
     "This package provides build downsampled previews of Space Telescope products.")
    (license license:bsd-3)))

(define-public python-stpsf
  (package
    (name "python-stpsf")
    (version "2.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stpsf" version))
       (sha256
        (base32 "0vrrx7zjj4zpachj2zn92rgn7lfnzps32hyhkbxlmg043aq3a1pj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
       ;; XXX: Tests and installation require 100MiB archive, upstream does
       ;; not provide any version to pin particular data file per release,
       ;; check if they can apply any tag.
       ;;
       ;; See: <https://stpsf.readthedocs.io/en/stable/installation.html>,
       ;; <https://github.com/spacetelescope/stpsf/issues/76>.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("numpy>=1.21.6,<2.4.0") "numpy")))))))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-astroquery
           python-matplotlib
           python-numpy
           python-photutils
           python-poppy
           python-pysiaf
           python-scipy
           python-synphot))
    (home-page "https://stpsf.readthedocs.io")
    (synopsis "Creates simulated point spread functions for Space Telescopes)")
    (description
     "STPSF produces simulated PSFs for the James Webb Space Telescope, NASA's
flagship infrared space telescope.  STPSF can simulate images for any of the four
science instruments plus the fine guidance sensor, including both direct
imaging, coronagraphic, and spectroscopic modes.")
    (license license:bsd-3)))

(define-public python-stregion
  (package
    (name "python-stregion")
    (version "1.1.12")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stregion" version))
       (sha256
        (base32 "0clcv76x8pj61dvyh9pa6gp3kskc9g11i1fi559ax2qa2pgqhh1n"))))
    (build-system pyproject-build-system)
    (arguments
     ;; AttributeError: module 'astropy.io.fits' has no attribute 'CardList'
     ;; AttributeError: 'WCS' object has no attribute 'wcs_pix2sky'
     (list #:tests? #f)) ;depends on deprecated Astropy functions
    (native-inputs
     (list python-cython
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-numpy
           python-pyparsing))
    (home-page "https://github.com/spacetelescope/stregion")
    (synopsis "Python parser for DS9 region files")
    (description
     "This package implements a functionality to parse
@url{https://github.com/SAOImageDS9/SAOImageDS9, DS9} region files.")
    (license license:expat)))

(define-public python-stsci-image
  (package
    (name "python-stsci-image")
    (version "2.3.11")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stsci_image" version))
       (sha256
        (base32 "0wvqvpq9hfmpjf0w6kbgk6rc3jmshdnxk8s8q61rkfwjl11vi90b"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'build-extensions
            (lambda _
              ;; Cython extensions have to be built before running the tests.
              (invoke "python" "setup.py" "build_ext" "--inplace"))))))
    (native-inputs
     (list python-pytest python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-numpy
           python-scipy))
    (home-page "https://github.com/spacetelescope/stsci.image")
    (synopsis "Image array manipulation functions")
    (description
     "This package provides a Python module to various @acronym{STScI, Space
Telescope Science Institute} image array manipulation functions.")
    (license license:bsd-3)))

(define-public python-stsci-imagestats
  (package
    (name "python-stsci-imagestats")
    (version "1.8.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stsci_imagestats" version))
       (sha256
        (base32 "0gn0qqpv2qwl4c9sf8783xkwawk1xjhv3dk28gx82fp0bqalz4kg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "stsci.imagestats")))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://stsciimagestats.readthedocs.io/en/latest/")
    (synopsis "Compute sigma-clipped statistics on data arrays")
    (description
     "@code{stsci.imagestats} is a package designed to compute various
statistics on image data using sigma-clipping iterations.  It is designed to
replicate core behaviour of the IRAF's
@url{http://stsdas.stsci.edu/cgi-bin/gethelp.cgi?imstatistics, imstatistics
task}.")
    (license license:bsd-3)))

(define-public python-stsci-skypac
  (package
    (name "python-stsci-skypac")
    (version "1.0.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stsci.skypac")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09gq2cw4xi1wh4hkzxjlmxilhgigirjpz7wqyl283zyp65i5ar31"))))
    (build-system pyproject-build-system)
    (arguments
     ;; TODO: I could not make doctest to find package by pyassing "--pyargs"
     ;; with "stsci.skypac", "stsci:skypac" or "stsci/skypac.
     (list #:tests? #f))
    (native-inputs
     (list ;; python-pytest
           ;; python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-spherical-geometry
           python-stsci-imagestats
           python-stsci-tools
           python-stwcs))
    (home-page "https://stsci-skypac.readthedocs.io/en/latest")
    (synopsis "Sky matching on image mosaic")
    (description
     "This package implements a functionality to match sky on image mosaic.")
    (license license:bsd-3)))

(define-public python-stsci-stimage
  (package
    (name "python-stsci-stimage")
    (version "0.3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stsci.stimage")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1rm9k14grgcnv6nj5wwqsfxvcylnf35zv547c1n96r6yhd6pkqph"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'build-extensions
            (lambda _
              (invoke "python" "setup.py" "build_ext" "--inplace"))))))
    (native-inputs
     (list python-pytest python-setuptools python-setuptools-scm))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://stscistimage.readthedocs.io/en/latest/")
    (synopsis "STScI image processing")
    (description
     "This package provides an astronomical Python package with image
processing functions: @code{xyxymatch}, @code{geomap}.")
    (license license:bsd-3)))

(define-public python-stsci-tools
  (package
    (name "python-stsci-tools")
    (version "4.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "stsci_tools" version))
       (sha256
        (base32 "1274p0vlr24nr2v1mp3fac874pgnda802j1d24hvx9hh8vbbvs33"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-astropy-header
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-packaging))
    (home-page "https://stscitools.readthedocs.io/en/latest")
    (synopsis "Collection of STScI utility functions")
    (description
     "This package provides a collection of @acronym{Space Telescope Science
Institute, STScI} utility functions.")
    (license license:bsd-3)))

(define-public python-stsynphot
  (package
    (name "python-stsynphot")
    (version "1.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stsynphot_refactor")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15jxb2b1172xlh041bvs8316qmqbg26nxjgfyxvl8280zwyqiwvh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Tests fails on missing file, it might need to be downloaded,
      ;; disable them for now.  astropy.utils.exceptions.AstropyUserWarning:
      ;; Failed to load Vega spectrum from
      ;; /grp/redcat/trds/calspec/alpha_lyr_stis_010.fits;
      ;;
      ;; Data is available by the lnks: <https://ssb.stsci.edu/trds/calspec/>,
      ;; <https://archive.stsci.edu/hlsp/reference-atlases>.
      #:tests? #f))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-beautifulsoup4
           python-matplotlib
           python-numpy
           python-scipy
           python-synphot))
    (home-page "https://github.com/spacetelescope/stsynphot_refactor")
    (synopsis "Synthetic photometry using Astropy for HST and JWST")
    (description
     "This package provides a replacement for IRAF STSDAS SYNPHOT and ASTROLIB
PYSYNPHOT, utilizing Astropy covering instrument specific portions of the old
packages for HST.")
    (license license:bsd-3)))

(define-public python-stwcs
  (package
    (name "python-stwcs")
    (version "1.7.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/stwcs")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0378c2xf5m7rgsg66nkanfa8xz5chf7rldfj0lld2akm1vs5hqgn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 54 passed, 1 skipped, 5 deselected, 2 warnings
      #:test-flags
      #~(list #$@(map (lambda (ls) (string-append "--deselect=stwcs/tests/"
                                                  (string-join ls "::")))
                      ;; Network access is required to reach <mast.stsci.edu>.
                      '(("test_altwcs.py" "TestAltWCS"
                         "test_repeated_updatewcs_use_db")
                        ("test_astrometrydb.py" "TestAstrometryDB"
                         "test_new_obs")
                        ("test_astrometrydb.py" "test_db_connection")
                        ("test_astrometrydb.py" "test_db_timeout")
                        ;; AssertionError: assert 'GSC240' == None
                        ("test_astrometrydb.py" "TestAstrometryDB"
                         "test_success_offsets"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-lxml
           python-numpy
           python-requests
           python-stsci-tools))
    (home-page "https://stwcs.readthedocs.io/en/latest/")
    (synopsis "WCS based distortion models and coordinate transformation")
    (description
     "STWCS provides support for WCS distortion models and coordinate
transformation for the imaging instruments on the @acronym{Hubble Space
Telescope, HST}).")
    (license license:bsd-3)))

(define-public python-sunkit-dem
  ;; It is not released and has no git tags either.
  (let ((commit "fdb2fa245f047cfac0fda34624e521bef71c8fa6")
        (revision "0"))
    (package
      (name "python-sunkit-dem")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/sunpy/sunkit-dem")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1gaja95r96nv5n998v8frjjz5kry9vp8isk59fr1ky311yrxpdjd"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'remove-missing-scripts-entry-points
              (lambda _
                (substitute* "pyproject.toml"
                  (("open_astronomy_package_template_example.*") ""))))
            (add-before 'sanity-check 'set-home
              (lambda _
                (setenv "HOME" "/tmp"))))))
      (native-inputs
       (list python-pytest
             python-pytest-astropy
             python-setuptools
             python-setuptools-scm))
      (propagated-inputs
       (list python-ndcube
             python-sunpy))
      (home-page "https://github.com/sunpy/sunkit-dem")
      (synopsis "Computing differential emission measures")
      (description
       "@code{sunkit-dem} is a package for computing differential emission
measures using multiple methods with a common API.")
      (license license:bsd-3))))

(define-public python-sunkit-image
  (package
    (name "python-sunkit-image")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sunpy/sunkit-image/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11l6vf62b5pmv687rkr9abkwdwcgj2xqydqczziky6v3114106nf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              ;; One test fails with assertion, probably in NumPy array
              ;; precision calculation: np.allclose and
              ;; sunpy.map.mapbase.GenericMap are not matched.
              "--deselect=sunkit_image/tests/test_radial.py::test_fnrgf")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-home
            (lambda _
              ;; For tests: Permission denied: '/homeless-shelter'
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-dask
           python-pytest-astropy
           python-pytest-mpl
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scikit-image
           python-scipy
           python-sunpy))
    (home-page "https://github.com/sunpy/sunkit-image/")
    (synopsis "Solar Physics image processing toolbox")
    (description
     "This package provides an image processing toolbox for Solar Physics.")
    (license license:bsd-2)))

(define-public python-sunkit-magex
  (package
    (name "python-sunkit-magex")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sunkit_magex" version))
       (sha256
        (base32 "0316pqxxsy217wiqwb0k0dpnmmn2847fsyjw8hr4iwxlj8nyk1ja"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count))))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-pytest-arraydiff
           python-pytest-doctestplus
           python-pytest-xdist
           python-reproject
           python-setuptools
           python-setuptools-scm
           python-streamtracer
           python-sympy))
    (propagated-inputs
     (list python-astropy
           python-numpy
           python-scikit-image
           python-scipy
           python-sunpy))
    (home-page "https://docs.sunpy.org/projects/sunkit-magex")
    (synopsis "Solar Magnetic field Extrapolation")
    (description
     "This package provides a set of tools for the modelling of magnetic field
data.  It is a SunPy affiliated package and is built on top of @code{sunpy}
and @code{astropy}.")
    ;; This project is Copyright (c) The SunPy Community and licensed under
    ;; the terms of the GNU GPL v3+ license.  This package is based upon the
    ;; Openastronomy packaging guide which is licensed under the BSD 3-clause
    ;; license. See the licenses folder for more information.
    (license (list license:gpl3+ license:bsd-3))))

(define-public python-sunkit-spex
  (package
    (name "python-sunkit-spex")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sunpy/sunkit-spex")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0l619zs1ym6jznnbfiisb2qyyiz54xznkgazp4cnnhmcgqh3w93w"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--ignore=sunkit_spex/legacy/"
              ;; Network access is required
              "--ignore=sunkit_spex/models/physical/tests/test_thermal.py"
              "--ignore=sunkit_spex/models/physical/tests/test_thermal.py"
              "--ignore=sunkit_spex/models/physical/thermal.py"
              #$@(map (lambda (test)
                        (string-append "--deselect=sunkit_spex/models/"
                                       "physical/tests/" test))
                      (list "test_albedo.py::test_get_albedo_matrix"
                            "test_albedo.py::test_albedo_model"
                            "test_albedo.py::test_albedo_idl"))
              ;; astropy.units.errors.UnitConversionError: 'Angstrom' (length)
              ;; and '' (dimensionless) are not convertible
              (string-append "--deselect="
                             "sunkit_spex/spectrum/tests/test_spectrum.py"
                             "::test_gwcs_from_array_1d_wavelength")
              (string-append "--deselect="
                             "sunkit_spex/spectrum/tests/test_spectrum.py"
                             "::test_gwcs_from_array_3d_cube")
              ;; XXX: Maby this: <https://github.com/sunpy/ndcube/issues/913>.
              (string-append "--deselect="
                             "sunkit_spex/models/physical/albedo.py"
                             "::sunkit_spex.models.physical.albedo"
                             ".get_albedo_matrix"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            ;; See: <https://github.com/sunpy/ndcube/issues/913>, resolved by
            ;; <https://github.com/spacetelescope/gwcs/pull/635> and it's part
            ;; of python-gwst@1.0.3.
            (lambda _
              (substitute* "pyproject.toml"
                (("gwcs>=0.26.0,<1.0.0") "gwcs>=0.26.0,<=1.0.3"))))
          (add-before 'check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-doctestplus
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-gwcs
           python-matplotlib
           python-ndcube
           python-numpy
           python-parfive
           python-scipy
           python-sunpy
           python-xarray))
    (home-page "https://github.com/sunpy/sunkit-spex")
    (synopsis "Solar X-ray spectroscopy tool")
    (description
     "This package provides a tooling for solar X-ray spectroscopy based on
SunPy.")
    (license license:bsd-3)))

(define-public python-sunpy
  (package
    (name "python-sunpy")
    (version "8.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sunpy/sunpy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04133ahzdzagm9v8xhxvphz8bdm6ryh0rbzrmns2a6f1r1iz78dk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 2981 passed, 15 skipped, 3 xfailed, 3029 warnings
      #:test-flags
      #~(list "-m" "not remote_data"
              "--pyargs" "sunpy"
              "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Test introduces a time bomb and fails with error: ValueError:
              ;; interpolating from IERS_Auto using predictive values that are
              ;; more than 30.0 days old.
              "-k" "not test_print_params")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-manifest.in
            ;; See: <https://codeberg.org/guix/guix/issues/4393>.
            (lambda* (#:key name source inputs #:allow-other-keys)
              (let ((port (open-file "MANIFEST.in" "w")))
                (for-each
                 (lambda (file)
                   (display "include " port)
                   (display file port)
                   (display "\n" port))
                 (find-files "sunpy"))
                (close port))))
          (add-before 'build 'set-HOME
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "sunpy"))))))
    (native-inputs
     (list nss-certs-for-test
           python-aiohttp
           python-extension-helpers
           python-hvpy
           python-jplephem
           python-pytest-asdf-plugin
           python-pytest-astropy
           python-pytest-mock
           python-pytest-mpl
           python-pytest-run-parallel
           python-pytest-xdist
           python-responses
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-fsspec
           python-numpy
           python-packaging
           python-parfive
           python-pyerfa
           python-requests
           ;; [optional]
           opencv
           python-aiobotocore
           python-asdf
           python-asdf-astropy
           python-beautifulsoup4
           python-boto3
           python-cdflib
           python-contourpy
           python-dask
           python-dateutil
           python-drms
           python-fsspec
           python-glymur
           python-h5netcdf
           python-h5py
           python-lxml
           python-matplotlib
           python-mpl-animators
           python-pandas
           python-reproject
           python-scikit-image
           python-scipy
           ;; python-spiceypy   ;not packaged yet in Guix
           python-tqdm
           python-zeep))
    (home-page "https://sunpy.org")
    (synopsis "Python library for Solar Physics")
    (description
     "SunPy is package for solar physics and is meant to be a free alternative
to the @url{https://sohowww.nascom.nasa.gov/solarsoft/, SolarSoft} data
analysis environment.

It includes an interface for searching and downloading data from multiple data
providers, data containers for image and time series data, commonly used solar
coordinate frames and associated transformations, as well as other
functionality needed for solar data analysis.")
    (license license:bsd-2)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-sunpy-minimal
  (package/inherit python-sunpy
    (name "python-sunpy-minimal")
     (arguments
      (substitute-keyword-arguments arguments
        ((#:tests? #t #t) #f)))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy-minimal
           python-fsspec
           python-mpl-animators
           python-parfive
           python-pyerfa
           python-requests))))

(define-public python-sunpy-soar
  (package
    (name "python-sunpy-soar")
    ;; 1.12.0 (2025-12-10); to support SunPy 8+.
    (properties '((commit . "324f4513b15b6770e4d8806fc87b99714c391c87")
                  (revision . "0")))
    (version (git-version "1.12.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sunpy/sunpy-soar")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x07anqpnkw165f6vxphyfi08jdykwplr9153pf2xg4r29q1slkc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 57 passed, 26 deselected, 1 xfailed, 63 warnings
      #:test-flags
      ;; Disable tests requiring network access to download test data from
      ;; <http://soar.esac.esa.int> and <http://docs.virtualsolar.org>.
      #~(list "-k" (string-join
                    (list "not test_can_handle_with_distance_and_time"
                          "test_can_handle_with_distance_no_time"
                          "test_distance_out_of_bounds_warning"
                          "test_distance_search_insitu"
                          "test_distance_search_remote_sensing"
                          "test_distance_time_search"
                          "test_download_path"
                          "test_insitu_search"
                          "test_invalid_detector"
                          "test_no_instrument"
                          "test_no_results"
                          "test_search"
                          "test_search_detector_instrument_dimension_2"
                          "test_search_detector_instrument_dimension_4"
                          "test_search_low_latency"
                          "test_search_soop"
                          "test_search_wavelength_detector_column"
                          "test_soar_server_down"
                          "test_wavelength_column_wavelength_exists"
                          "test_wavelength_range"
                          "test_wavelength_single"
                          "test_when_soar_provider_passed"
                          "test_when_wrong_provider_passed")
                    " and not ")
                ;; Skipping registering the sunpy_soar client in favour of the
                ;; client included in sunpy >= 8.0. Uninstall or do not import
                ;; the sunpy_soar package to remove this warning.
              "-W" "ignore::sunpy.util.exceptions.SunpyUserWarning")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home-env
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-matplotlib
           python-pytest
           python-pytest-doctestplus
           python-responses
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-requests
           python-sunpy))
    (home-page "https://docs.sunpy.org/projects/soar")
    (synopsis "Solar Orbiter Archive plugin for SunPy")
    (description
     "This package provides a @code{sunpy} FIDO plugin for accessing data in the
@acronym{Solar Orbiter Archive, SOAR}.")
    (license license:bsd-2)))

(define-public python-sunraster
  (package
    (name "python-sunraster")
    (version "0.7.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sunraster" version))
       (sha256
        (base32 "11i4kssm9r2364s35jjy29y42qlcdxaf8h64l9ggrqgbg02anckz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              "--ignore=docs/data_types/raster.rst"
              "--ignore=docs/data_types/spectrogram.rst")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-home-env
            (lambda _
              ;; PermissionError: [Errno 13] Permission denied:
              ;; '/homeless-shelter'
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-pytest-astropy
           python-pytest-doctestplus
           python-pytest-xdist
           python-setuptools
           python-setuptools-scm
           python-sunpy-minimal))
    (propagated-inputs
     (list python-astropy
           python-ndcube
           python-numpy))
    (home-page "https://docs.sunpy.org/projects/sunraster/en/stable/")
    (synopsis "Solar mission spectral data tool")
    (description
     "sunraster is an Python library that provides the tools to read in and
analyze spectrogram data.")
    (license license:bsd-2)))

(define-public python-suntime
  (package
    (name "python-suntime")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/SatAgro/suntime")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1rl0bn80z7gbiqan6i45gryxv4xw5kpbzv29hjk8675mmidk516m"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'custom
           #:test-flags #~(list "tests.py")))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-dateutil))
    (home-page "https://github.com/SatAgro/suntime")
    (synopsis "Sunset and sunrise time calculation python library")
    (description
     "Python library doing sunrise and sunset time calculation.  Takes a
WGS84 (GPS) latitude/longitude as input as well as an UTC or local datetime
object.")
    (license license:lgpl3+)))

(define-public python-swiftemulator
  (package
    (name "python-swiftemulator")
    (version "1.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "swiftemulator" version))
       (sha256
        (base32 "0vfwl8qm7il8nki61pw2gl38vnkdcs4dn7vg6lj7zkka2pf7zqqb"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Module name has been changed upstream.
            (substitute* (find-files "." "\\.py$")
              (("pyDOE") "pydoe"))))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-attrs
           python-corner
           python-emcee
           python-george
           python-numpy
           python-pydoe
           python-pyyaml
           python-salib
           python-scikit-learn
           python-tqdm
           python-unyt
           python-velociraptor))
    (home-page "https://github.com/SWIFTSIM/emulator")
    (synopsis "SWIFT simulation cosmological emulator")
    (description
     "This package provides a Gaussian process emulator for creating synthetic
model data across high dimensional parameter spaces, initially developed for
use with the @url{http://swift.dur.ac.uk/, SWIFT} simulation code.")
    (license (list license:gpl3+
                   license:lgpl3+))))

(define-public python-swiftgalaxy
  (package
    (name "python-swiftgalaxy")
    (version "3.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/SWIFTSIM/swiftgalaxy")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k82fz3m7kjygv111z6n9i5ippkz5x98b3rkz8am76mdkm8hgvl8"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;tests need to download remote datasets
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-h5py
           python-numpy
           python-scipy
           python-swiftsimio
           python-unyt))
    (home-page "https://github.com/SWIFTSIM/swiftgalaxy")
    (synopsis "Code abstraction of objects (galaxies) in simulations")
    (description
     "SWIFTGalaxy is an astrophysics module that extends
@url{http://swiftsimio.readthedocs.org/, SWIFTSimIO} tailored to analyses of
particles belonging to individual galaxies simulated with
@url{https://swift.strw.leidenuniv.nl/, SWIFT}.  It inherits from and extends
the functionality of the @code{SWIFTDataset}.  It understands the content of
halo catalogues (supported:
@url{https://ui.adsabs.harvard.edu/abs/2019PASA...36...21E/abstract,
Velociraptor}, @url{https://caesar.readthedocs.io/en/latest/, Caesar},
@url{https://github.com/SWIFTSIM/SOAP, SOAP}) and therefore which particles
belong to a galaxy or other group of particles, and its integrated properties.
The particles occupy a coordinate frame that is enforced to be consistent,
such that particles loaded on-the-fly will match e.g.  rotations and
translations of particles already in memory.  Intuitive masking of particle
datasets is also enabled.  Utilities to make working in cylindrical and
spherical coordinate systems more convenient are also provided.  Finally,
tools to iterate efficiently over multiple galaxies are also provided.")
    (license license:gpl3+)))

(define-public python-swiftsimio
  (package
    (name "python-swiftsimio")
    (version "12.1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/SWIFTSIM/swiftsimio")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17vjmg94mj3wwiv7jb1ngq9vyyywz3073pz1gcn7riy8y3q24a8j"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;tests need to download remote datasets
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-numba
           python-numpy
           python-unyt))
    (home-page "https://github.com/SWIFTSIM/swiftsimio")
    (synopsis "SWIFTsim I/O routines for Python")
    (description
     "@code{swiftsimio} is a toolkit for reading data produced by the
@url{https://swift.strw.leidenuniv.nl/,SWIFT} astrophysics simulation code.
It is used to ensure that all data have a symbolic unit attached, and can be
used for visualisation.  Another key feature is the use of the cell metadata
in @code{SWIFT} snapshots to enable efficient reading of sub-regions.")
    (license (list license:lgpl3+
                   license:gpl3+))))

(define-public python-swiftsimsoap
  (package
    ;; XXX: The project is called SOAP, and it is not present on PyPI, name
    ;; package as swiftsimsoap to prevent collusion.
    (name "python-swiftsimsoap")
    ;; There is not correct version tag or PyPI release, use the latest commit
    ;; from master HEAD.
    (properties '((commit . "15e5299ae48cf095c35653f3f450e71b22328089")
                  (revision . "3")))
    (version (git-version "1.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/SWIFTSIM/SOAP")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lnhv5zl7xa8irbkf6q4491lq0h5rfrrlr2fgyxskr5z0ns91x76"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Tests need wget, potentially to download remove data.
      #~(list "--ignore=tests/test_read_vr.py"
              "--ignore=tests/test_subhalo_rank.py")))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-matplotlib
           python-mpi4py
           python-numpy
           python-psutil
           python-scipy
           python-unyt
           python-virgodc))
    (home-page "https://github.com/SWIFTSIM/SOAP")
    (synopsis "Spherical Overdensity Aperture Processor")
    (description
     "This repository contains programs which can be used to compute
properties of halos in spherical apertures in
@url{https://swift.strw.leidenuniv.nl/, SWIFT} snapshots.  The resulting
output halo catalogues can be read using the
@url{https://swiftsimio.readthedocs.io/en/latest/, swiftsimio} Python
package.")
    (license (list license:lgpl3+
                   license:gpl3+))))

(define-public python-synthesizar
  (package
    (name "python-synthesizar")
    ;; Not released yet, recommended installation method via git clone.
    (properties '((commit . "77aab1767e25bc10a200e1b26270da1de20922c2")
                  (revision . "0")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/wtbarnes/synthesizAR")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yakp5bpjws0x9y35wv16q378bgz02jmsk9vrzwqw2003r4vnw1n"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'sanity-check)
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-asdf
           python-matplotlib
           python-ndcube
           python-scipy
           python-sunpy
           python-xarray
           python-zarr
           ;; [optional]
           python-aiapy
           python-dask
           python-distributed
           python-ebtelplusplus
           python-fiasco
           python-plasmapy
           python-pydrad
           python-sunkit-image
           python-xrtpy))
    (home-page "https://synthesizar.readthedocs.io/en/latest/")
    (synopsis "Optically-thin emission forward modeling")
    (description
     "synthesizAR is a Python package for building synthetic solar/stellar
active regions comprised of coronal loops.  The package allows one to build up
a forward-modeled observation of an active region, starting with an observed
magnetogram and ending with an synthetic observational data product.

synthesizAR is designed to be modular and extensible.  Extensions for new
hydrodynamic codes, emission models, or instruments can be easily dropped in.
The goal of synthesizAR is to provide an easy-to-use and efficient pipeline
for forward-modeling hydrodynamic results from end to end.")
    (license license:bsd-3)))

(define-public python-synphot
  (package
    (name "python-synphot")
    (version "1.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/synphot_refactor")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dxfwhxv8wnnksj3hgh0k4rqzqwvjndwncbqfzp234hqg9isyz0q"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 410 passed, 29 skipped, 4 xfailed
      #:test-flags
      #~(list "--pyargs" "synphot"
              ;; Not harmful deprecation warning as synphot is compatible with
              ;; specutils now, remove or silent error in the next refresh
              ;; cycle.
              ;;
              ;; See: <https://github.com/spacetelescope/synphot_refactor/issues/411>.
              "-W" "ignore::astropy.utils.exceptions.AstropyDeprecationWarning")))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-dust-extinction
           python-numpy
           python-scipy
           python-specutils))
    (home-page "https://github.com/spacetelescope/synphot_refactor")
    (synopsis "Synthetic photometry using Astropy")
    (description
     "This package provides a replacement for IRAF STSDAS SYNPHOT and ASTROLIB
PYSYNPHOT, utilizing Astropy and covering the non-instrument specific portions
of the old packages.")
    (license license:bsd-3)))

(define-public python-tables-io
  (package
    (name "python-tables-io")
    (version "1.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/LSSTDESC/tables_io")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x9dlvj4qwb5w6klgvlyax8854rawpr2pdar12kkgwrvdfrihjpr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 133 passed, 19 skipped, 1 deselected
      #:test-flags
      ;; Test depends on missing optional python-rustfits.
      #~(list (string-append "--deselect=tests/io_utils/test_read.py"
                             "::test_read_fits_edge_cases"))))
    (native-inputs
     (list python-mpi4py
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-click
           python-deprecated
           python-h5py
           python-numpy
           python-pandas
           python-tables
           ;; [optional]
           python-astropy
           python-pyarrow
           #;python-rustfits))                     ;not packaged yet in Guix
    (home-page "https://github.com/LSSTDESC/tables_io")
    (synopsis "Input/output and conversion functions for tabular data")
    (description
     "@code{tables_io} provides an interface for a variety of non-ASCII file
formats that are commonly used within the @url{https://lsstdesc.org/, LSST
DESC collaboration}.  It allows users to read in data from multiple types of
files through one convenient interface.")
    (license license:expat)))

(define-public python-tweakwcs
  (package
    (name "python-tweakwcs")
    (version "0.9.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/spacetelescope/tweakwcs")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jhn9mnh5lckdd6xpi7l4w0kc8pfiirh3fflcvqcbvlnhxlivc81"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-scipy-minimal
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-gwcs
           python-numpy
           python-packaging
           python-spherical-geometry
           python-stsci-imagestats
           python-stsci-stimage))
    (home-page "https://tweakwcs.readthedocs.io/en/latest/")
    (synopsis
     "Algorithms for matching and aligning catalogs and for tweaking the WCS")
    (description
     "@code{tweakwcs} is a package that provides core algorithms for computing
and applying corrections to @code{WCS} objects such as to minimize mismatch
between image and reference catalogs.  Currently only aligning images with
@code{FITS WCS} and @code{JWST gWCS} are supported.")
    (license license:bsd-3)))

(define-public python-twobody
  (package
    (name "python-twobody")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/adrn/twobody")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1v6bd7maarx99siv9iac2k590cc8lan1rlmf2s1b4lw3hnh2hifp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "twobody")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "twobody"))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-pytest-astropy
           python-scipy-minimal
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-numpy))
    (home-page "https://github.com/adrn/twobody")
    (synopsis "Solving the gravitational two-body problem")
    (description
     "@code{twobody} is a Python package for computing orbits and astronomical
observables for binary stars, exoplanets, and other gravitational two-body
systems.")
    (license license:expat)))

(define-public python-utilities-awetzel
  (package
    (name "python-utilities-awetzel")
    (version "1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "utilities_awetzel" version))
       (sha256
        (base32 "0jblk4afsalnkkwppw2x0yv1s894jkrgwbb0fcv30sy87ppq0h5v"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;no tests
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-h5py
           python-matplotlib
           python-numpy
           python-scipy))
    (home-page "https://bitbucket.org/awetzel/utilities")
    (synopsis "General routines for analyzing astrophysical data sets")
    (description
     "Python package of utility functions that are useful in analyzing various
datasets, in particular, catalogs of particles or galaxies/halos from
cosmological simulations.")
    (license license:expat)))

(define-public python-uvcombine
  (package
    (name "python-uvcombine")
    (version "1.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "uvcombine" version))
       (sha256
        (base32 "1fby4gidk4r9h2ivx5vqii6sbvsn4wjw6zv4bqjcqm27d53n6hi9"))
       (snippet
        #~(begin
            (use-modules (guix build utils))
            ;; They are not part of the Python package and break tests.
            (delete-file-recursively "examples")))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-scikit-image
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-packaging
           python-radio-beam
           python-reproject
           python-scipy
           python-spectral-cube
           python-tqdm))
    (home-page "https://uvcombine.readthedocs.io/en/latest/")
    (synopsis "Combination of high|low resolution radio astronomical data")
    (description
     "@code{uvcombine} provides tools for combining high-resolution images
with missing large angular scales (Fourier-domain short-spacings) with
low-resolution images containing the short/zero spacing.")
    (license license:bsd-3)))

(define-public python-velociraptor
  (package
    (name "python-velociraptor")
    (version "0.21.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/SWIFTSIM/velociraptor-python")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hwwjxly1gdvvzbgjbdv7x4x7xyhgaxl372pdaxr0dmw26460c95"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; See: <https://github.com/SWIFTSIM/velociraptor-python/issues/117>.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'sanity-check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-astropy
           python-h5py
           python-numpy
           python-swiftsimio
           python-unyt))
    (home-page "https://github.com/SWIFTSIM/velociraptor-python")
    (synopsis "VELOCIraptor catalogue reading routines")
    (description
     " VELOCIraptor-Python is a python toolkit for reading
@url{http://github.com/pelahi/velociraptor-stf, VELOCIraptor} outputs, with a
particular focus on integration with the
@url{https://github.com/SWIFTSIM/SWIFT, SWIFT} cosmological simulation code.

It allows for automatic association of symbolic units (using unyt) with halo
properties, extraction of individual haloes to a SWIFTsimIO dataset, and
includes tools to help create both publication-ready and quick figures.")
    (license license:gpl3+)))

(define-public python-viresclient
  (package
    (name "python-viresclient")
    (version "0.16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ESA-VirES/VirES-Python-Client")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1plnjb6x8221q5ivnzjrvqvig7lb54rdvywzcg04msc3v3kwmdk6"))))
    (build-system pyproject-build-system)
    ;; tests: 9 passed
    (native-inputs
     (list python-flit-core
           python-pytest))
    (propagated-inputs
     (list python-cdflib
           python-h5py
           python-jinja2
           python-netcdf4
           python-pandas
           python-requests
           python-tables
           python-tqdm
           python-xarray))
    (home-page "https://viresclient.readthedocs.io/en/latest/")
    (synopsis "Python client for interacting with a VirES server")
    (description
     "This package provides a Python client for interacting with a
@code{VirES} server, of which there are two: VirES for
@url{https://vires.services, Swarm} and VirES for
@url{https://aeolus.services, Aeolus}")
    (license license:expat)))

(define-public python-virgodc
  (package
    (name "python-virgodc")
    (version "1.0.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jchelly/VirgoDC")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1axhiiafvbld4k6pgid22drhhpxfpjyy0abcczmcggv5m5ghxqc2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir-python
            (lambda _
              (chdir "python"))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-h5py
           python-mpi4py
           python-numpy))
    (home-page "https://github.com/jchelly/VirgoDC")
    (synopsis "Read routines and examples for the Virgo Data Centre")
    (description
     "This package provides facilities for reading various formats used to
store snapshots, group catalogues and merger trees in Virgo Consortium
simulations, including older binary formats which can otherwise be difficult
to deal with.

It also provides a collection of MPI parallel algorithms which can be useful
for dealing with particle data and a few related utility functions.")
    (license license:gpl3)))

(define-public python-wiimatch
  (package
    (name "python-wiimatch")
    (version "0.3.2")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "wiimatch" version))
              (sha256
               (base32
                "15kq7z30m9i286ncs9xvpaq3dq1p5fa47jz21prq146qwr7j6dm8"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-numpy python-scipy))
    (native-inputs (list python-pytest python-pytest-doctestplus
                         python-setuptools-scm))
    (home-page "https://github.com/spacetelescope/wiimatch")
    (synopsis
     "Optimal matching of weighted N-dimensional image intensity data")
    (description
     "@code{wiimatch} is a package that provides core computational algorithms
for optimal @code{matching} of weighted N-dimensional image intensity data
using (multivariate) polynomials.")
    (license license:bsd-3)))

(define-public python-xrtpy
  (package
    (name "python-xrtpy")
    (version "0.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/HinodeXRT/xrtpy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mqqp4jnypnjiblcf658i27j38wdf6cqmggpsnnhpr07brngy40c"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 818 passed, 2 skipped, 995 deselected
      #:test-flags
      ;; Remote data is required to run these tests.
      #~(list "-k" (string-join
                    (list "not test_EffectiveArea_contamination_on_CCD"
                          "test_EffectiveArea_contamination_on_filter1"
                          "test_EffectiveArea_contamination_on_filter2"
                          "test_EffectiveArea_filter_name"
                          "test_astropy_time_input"
                          "test_binning_case"
                          "test_ccd_contam_data_loads"
                          "test_deconvolve"
                          "test_effective_area_compare_idl"
                          "test_lightleak"
                          "test_response_length_matches_filters"
                          "test_responses_for_different_abundance_models"
                          "test_responses_for_different_dates"
                          "test_shape_and_units_consistency"
                          "test_standard_case"
                          "test_temperature_response")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-astropy
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-astropy
           python-matplotlib
           python-numpy
           python-scikit-image
           python-scipy
           python-sunpy))
    (home-page "https://xrtpy.readthedocs.io/en/latest/")
    (synopsis "X-Ray Telescope data analyzing Python library")
    (description
     "XRTpy is a Python package being developed for the analysis of
observations made by the @url{https://xrt.cfa.harvard.edu/, X-Ray
Telescope} (XRT) on the Hinode spacecraft.")
    (license license:bsd-2)))

(define-public python-yt
  (package
    (name "python-yt")
    (version "4.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "yt" version))
       (sha256
        (base32 "02rvs1555y482vf54ivl5wjiziskybnmbxbq6xn46fslqa4km270"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:build-backend "setuptools.build_meta"
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Failed: 'yield' keyword is allowed in fixtures, but not in
              ;; tests (test_recipe)
              "--ignore=doc/source/cookbook/tests/test_cookbook.py"
              "-k" (string-join
                    ;; Tests requiring networking.
                    (list "not test_load_sample_timeout"
                          "test_unknown_filename"
                          "test_typo_filename"
                          "test_data_dir_broken"
                          "test_registry_byte_size_dtype"
                          "test_registry_byte_size_sign"
                          ;; AssertionError: Arrays are not equal
                          "test_field_cut_off_axis_octree"
                          ;; UserWarning: pkg_resources is deprecated as an
                          ;; API
                          "test_glue_data_object")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'prepare-test-environment
            (lambda _
              (setenv "HOME" "/tmp")
              (invoke "python" "setup.py" "build_ext" "--inplace"))))))
    (native-inputs
     (list nss-certs-for-test
           python-cython
           python-pyaml
           python-pytest
           python-pytest-mpl
           python-pytest-xdist
           python-setuptools
           python-sympy))
    (propagated-inputs
     (list python-cmyt
           python-ewah-bool-utils
           python-ipywidgets
           python-matplotlib
           python-more-itertools
           python-numpy
           python-packaging
           python-pillow
           python-tomli-w
           python-tqdm
           python-unyt
           ;; [optional]
           ;; python-arm-pyart ; not packed yet
           ;; python-f90nml
           ;; python-firefly
           ;; python-miniball
           ;; python-pyx
           ;; python-ratarmount
           python-astropy
           python-cartopy
           python-glue-core
           python-h5py
           python-netcdf4
           python-pandas
           python-pooch
           python-regions
           python-requests
           python-xarray))
    (home-page "http://yt-project.org/")
    (synopsis "Analyzing and visualizing volumetric data framework")
    (description
     "This package provides a structured, variable-resolution meshes,
 unstructured meshes, and discrete or sampled data such as particles.  Focused on
 driving physically-meaningful inquiry, it has been applied in domains such as
 astrophysics, seismology, nuclear engineering, molecular dynamics, and
 oceanography.")
    (license (list
              ;; COPYING.txt: for Python code.
              ;;
              ;; yt uses a shared copyright model. Each contributor maintains
              ;; copyright over their contributions to yt. But, it is important
              ;; to note that these contributions are typically only changes to
              ;; the repositories. Thus, the yt source code, in its entirety is
              ;; not the copyright of any single person or institution. Instead,
              ;; it is the collective copyright of the entire yt Development
              ;; Team. If individual contributors want to maintain a record of
              ;; what changes/contributions they have specific copyright on,
              ;; they should indicate their copyright in the commit message of
              ;; the change, when they commit the change to one of the yt
              ;; repositories.
              license:bsd-3
              ;; yt/frontends/artio/artio_headers/LICENSE: for C code.
              license:lgpl3))))

(define-public python-yt-astro-analysis
  ;; XXX: The project might be unmaintained.
  (package
    (name "python-yt-astro-analysis")
    (version "1.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "yt_astro_analysis" version))
       (sha256
        (base32 "0dy96084wvb7ccnnp22b6wacyjzn1n62i4mwq0q7nkp90bzx44a2"))))
    (build-system pyproject-build-system)
    (arguments
     ;; Tests are broken during collection time: RuntimeWarning: numpy.ndarray
     ;; size changed, may indicate binary incompatibility. Expected 16 from C
     ;; header, got 96 from PyObject.
     (list #:tests? #f))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-h5py
           python-numpy
           python-packaging
           python-yt))
    (home-page "https://github.com/yt-project/yt_astro_analysis")
    (synopsis "YT astrophysical analysis modules")
    (description
     "This package provides an @code{yt} extension package for astrophysical
analysis.  This package contains functionality for:

@itemize
@item halo finding and analysis
@item lightcones
@item planning cosmological simulations for making lightcones and lightrays
@item exporting to the RADMC-3D radiation transport code
@item creating PPV FITS cubes
@end itemize")
    (license (list license:bsd-3 license:lgpl3))))

(define-public python-zodipy
  (package
    (name "python-zodipy")
    (version "1.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             ;; XXX: Upstream is not stable with version style
             ;; <https://github.com/Cosmoglobe/zodipy/issues/48>
             (url "https://github.com/Cosmoglobe/zodipy")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13l1bhzvgzcbj8wsx4m87v2ys32x23rkm66y1fh6z08h72w3zrqq"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-poetry-core
           python-pytest))
    (propagated-inputs
     (list python-astropy
           python-jplephem
           python-numpy
           python-scipy))
    (home-page "https://github.com/Cosmoglobe/zodipy")
    (synopsis "Zodiacal emission simulations")
    (description
     "ZodiPy is an package for simulating zodiacal light in intensity for
arbitrary solar system observers.")
    (license license:gpl3+)))

(define-public qfits
  (package
    (name "qfits")
    (version "6.2.0")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append "ftp://ftp.eso.org/pub/qfits/qfits-" version ".tar.gz"))
       (sha256
        (base32 "0m2b21mim3a7wgfg3ph2w5hv7mdvr03jmmhzipc0wcahijglcw9j"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "CFLAGS=-g -O2"
                             " -Wno-error=implicit-function-declaration"))))
    (home-page "https://www.eso.org/sci/software/eclipse/qfits/")
    (synopsis "C library offering access to astronomical FITS files")
    (description
     "@code{qfits} is a C library giving access to FITS file internals, both
for reading and writing.")
    (license license:gpl2+)))

(define-public scamp
  (package
    (name "scamp")
    (version "2.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/scamp")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12iccq0b9g8pmranja5rmayrlxbayy1h6w6v9grs764gf85g2wql"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "CPPFLAGS=-fcommon"
              "--enable-openblas"
              "--enable-plplot"
              (string-append "--with-curl-incdir="
                             #$(this-package-input "curl") "/include")
              (string-append "--with-curl-libdir="
                             #$(this-package-input "curl") "/lib")
              (string-append "--with-fftw-incdir="
                             #$(this-package-input "fftwf") "/include")
              (string-append "--with-fftw-libdir="
                             #$(this-package-input "fftwf") "/lib")
              (string-append "--with-openblas-incdir="
                             #$(this-package-input "openblas") "/include")
              (string-append "--with-openblas-libdir="
                             #$(this-package-input "openblas") "/lib")
              (string-append "--with-plplot-incdir="
                             #$(this-package-input "plplot") "/include")
              (string-append "--with-plplot-libdir="
                             #$(this-package-input "plplot") "/lib"))))
    (native-inputs
     (list autoconf
           automake
           libtool
           pkg-config
           python-astropy
           python-numpy
           python-wrapper))
    (inputs
     (list curl fftwf openblas plplot))
    (home-page "https://www.astromatic.net/software/scamp/")
    (synopsis "Compute astrometric solutions")
    (description
     "@acronym{Software for Calibrating AstroMetry and Photometry,SCAMP} is a
software that computes astrometric projection parameters from source
catalogues derived from @url{http://fits.gsfc.nasa.gov/,FITS} images.  The
computed solution is expressed according to the
@url{http://www.atnf.csiro.au/people/mcalabre/WCS/index.html,WCS} standard.
The main features of SCAMP are:

@itemize
@item compatibility with @code{SExtractor} FITS or Multi-Extension FITS
catalogue format in input
@item generation of WCS-compliant and @code{SWarp}-compatible FITS image
headers in output
@item automatic grouping of catalogues on the sky
@item selectable on-line astrometric reference catalogue
@item automatic determination of scale, position angle, flipping and
coordinate shift using fast pattern-matching
@item various astrometric calibration modes for single detectors and detector
arrays
@item combined astrometric solutions for multi-channel/instrument surveys
@item highly configurable astrometric distortion polynomials
@item correction for differential chromatic refraction
@item proper motion measurements
@item multi-threaded code that takes advantage of multiple processors
@item @url{http://www.ivoa.net/documents/VOTable,VOTable}-compliant XML output
of meta-data
@item @url{http://en.wikipedia.org/wiki/XSLT,XSLT} filter sheet provided for
convenient access to metadata from a regular web browser
@end itemize")
    (license license:gpl3+)))

(define-public sextractor
  (package
    (name "sextractor")
    (version "2.29.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/sextractor")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zszk9r4x48y1r44z25ffrka0rllmlsik4ckxjn9rmx4pbzkyhmn"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         "--enable-openblas"
         (string-append "--with-cfitsio-incdir="
                        #$(this-package-input "cfitsio") "/include")
         (string-append "--with-cfitsio-libdir="
                        #$(this-package-input "cfitsio") "/lib")
         (string-append "--with-fftw-incdir="
                        #$(this-package-input "fftwf") "/include")
         (string-append "--with-fftw-libdir="
                        #$(this-package-input "fftwf") "/lib")
         (string-append "--with-openblas-incdir="
                        #$(this-package-input "openblas") "/include")
         (string-append "--with-openblas-libdir="
                        #$(this-package-input "openblas") "/lib"))))
    (native-inputs
     (list autoconf automake libtool))
    (inputs
     (list cfitsio fftwf openblas))
    (home-page "https://www.astromatic.net/software/sextractor")
    (synopsis "Extract catalogs of sources from astronomical images")
    (description
     "SExtractor is a program that builds a catalogue of objects from an
astronomical image.  Although it is particularly oriented towards reduction of
large scale galaxy-survey data, it can perform reasonably well on moderately
crowded star fields.")
    (license license:gpl3+)))

(define-public sgp4
  ;; Version tag v1.0 is dated to <2021-01-11>, use the latest commit instead.
  (let ((commit "6a448b4850e5fbf8c1ca03bb5f6013a9fdc1fd91")
        (revision "2"))
    (package
      (name "sgp4")
      (version (git-version "1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/dnwrnr/sgp4")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "15q8sain87cbppmzq66y6gp6bvm3kdd1bcchrl59rcvjp0w51wl1"))))
      (build-system cmake-build-system)
      (arguments
       (list
        ;; FIXME: Tests evaluated via runtest binary, but it's failing even
        ;; when SGP4-VER.TLE file was copied next to it during install phase.
        ;;
        ;; There are 2 more binaries are created after build phase -
        ;; passpredict and sattrack which are failing to execute after
        ;; install, strace output:
        ;;
        ;; strace: exec: Exec format error
        ;;
        #:tests? #f))
      (home-page "https://github.com/dnwrnr/sgp4")
      (synopsis "Simplified perturbations models library")
      (description
       "This is a library implementing the simplified perturbations model.
It can be used to calculate the trajectory of satellites.")
      (license license:asl2.0))))

(define-public siril
  (package
    (name "siril")
    (version "1.4.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/free-astro/siril")
             (commit version)))
       (sha256
        (base32 "0fyngx46i5cd0n8n091irg82mh1df5mw01ah0ad9vr3qdq73bydl"))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Remove bundled libraries.
            (for-each delete-file-recursively
                      (list "subprojects/healpix_cxx"
                            ;; TODO: Package htmesh, it's included in KSarts
                            ;; - URL: <https://invent.kde.org/education/kstars>
                            ;; - File: <kstars/htmesh>
                            ;; "subprojects/htmesh"
                            ;;
                            ;; TODO: Package kplot - Cairo plotting library
                            ;; <https://github.com/kristapsdz/kplot>.
                            ;; "subprojects/kplot"
                            "subprojects/librtprocess"
                            "subprojects/wcslib"
                            "subprojects/yyjson"))))))
    (build-system meson-build-system)
    (arguments
     (list
      #:glib-or-gtk? #t
      #:configure-flags
      #~(list "--wrap-mode=nodownload")
      #:imported-modules `(,@%meson-build-system-modules
                           (guix build glib-or-gtk-build-system))
      #:modules '((guix build meson-build-system)
                  ((guix build glib-or-gtk-build-system)
                   #:prefix glib-or-gtk:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'generate-gdk-pixbuf-loaders-cache-file
            (assoc-ref glib-or-gtk:%standard-phases
                       'generate-gdk-pixbuf-loaders-cache-file))
          (add-after 'install 'wrap-program
            (lambda* _
              (wrap-program (string-append #$output "/bin/siril")
                ;; Wrapping GDK_PIXBUF_MODULE_FILE to load icons in pure
                ;; environments.
                `("GDK_PIXBUF_MODULE_FILE" =
                  (,(getenv "GDK_PIXBUF_MODULE_FILE")))))))))
    (native-inputs
     (list cmake-minimal
           git
           (list glib "bin") ; for glib-compile-resources
           libconfig
           pkg-config))
    (inputs
     (list bash-minimal ;for wrap-program
           cfitsio
           curl
           exiv2
           ffmpeg
           ffms2
           fftwf
           gdk-pixbuf
           gsl
           gtk+
           gtksourceview-4
           healpix-cxx
           json-glib
           lcms

           ;; XXX: It downloads script and data during start up, check if they
           ;; may be presented as packages with wrapped environment variables
           ;; src/io/siril_git.c
           ;; <https://gitlab.com/free-astro/siril-scripts>
           ;; <https://gitlab.com/free-astro/siril-spcc-database>.
           libgit2

           libheif
           libjxl
           libraw
           (librsvg-for-system)
           librtprocess
           libxisf
           lz4
           opencv
           pugixml
           wcslib
           yyjson))
    (home-page "https://siril.org/")
    (synopsis "Image processing software for amateur astronomy")
    (description
     "This package provides an astronomical image processing tool - SIRIL.  It
is specially tailored for noise reduction and improving the signal/noise ratio
of an image from multiple captures, as required in astronomy.  SIRIL can align
automatically or manually, stack and enhance pictures from various file
formats, even image sequence files (films and SER files).  It works well with
limited system resources, like in embedded platforms, but is also very fast
when run on more powerful computers and provides conversion to FITS from a
large number of image formats.")
    (license license:gpl3+)))

(define-public ska-sdp-func
  (package
    (name "ska-sdp-func")
    (version "1.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/ska-telescope/sdp/ska-sdp-func")
             (commit version)))
       (sha256
        (base32 "0blk4sfy2kl544d7iahcd9awvlg3xvwcm5qmis6h4xiw7xgj7psf"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DBUILD_INFO=ON"
              "-DFIND_CUDA=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-failing-tests
            (lambda _
              (substitute* "tests/CMakeLists.txt"
                ;; Two tests fail with SegFAilt: "Cannot allocate GPU memory:
                ;; The processing function library was compiled without CUDA
                ;; support".
                (("clean") "# clean")
                ;; test_weighting fails with error: sdp_weighting_uniform:
                ;; Expected 'output_weight' not to be read-only.
                (("visibility") "# visibility")))))))
    (home-page "https://developer.skao.int/projects/ska-sdp-func/en/latest/")
    (synopsis "SDP Processing Function Library")
    (description
     "This package provides a Square Kilometre Array (SKA) Science Data
Processor (SDP) function library for radio astronomy.")
    (license license:bsd-3)))

(define-public python-ska-sdp-func
  (package/inherit ska-sdp-func
    (name "python-ska-sdp-func")
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; Ignore tests requiring CUDA.
         "--ignore=tests/visibility/test_tiled_functions.py"
         "--ignore=tests/visibility/test_opt_weighting.py"
         ;; We don't want benchmark tests.
         "--ignore=tests/fourier_transforms/test_swiftly_bench.py"
         ;; Skip tests failing with errors:
         ;; UnboundLocalError: local variable 'psf' referenced before assignment
         ;; AttributeError: 'NoneType' object has no attribute 'asnumpy'
         "-k" "not test_hogbom_clean and not test_ms_clean_cornwell")))
    (native-inputs
     (list cmake
           python-pytest
           python-scipy
           python-setuptools))
    (propagated-inputs
     (list python-numpy))))

(define-public skymaker
  (package
    (name "skymaker")
    (version "3.10.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/skymaker")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kcy0lfm25gihahpr41ghhw3b8znzczzg9rrlkfih043h2pfsm5l"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         "CPPFLAGS=-fcommon"
         (string-append
          "--with-fftw-libdir=" #$(this-package-input "fftwf") "/lib")
         (string-append
          "--with-fftw-incdir=" #$(this-package-input "fftwf") "/include"))))
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (inputs
     (list fftwf))
    (home-page "https://www.astromatic.net/software/skymaker")
    (synopsis "Astronomical image simulator")
    (description
     "SkyMaker is a program that simulates astronomical images.  It accepts
object lists in ASCII generated by the Stuff program to produce realistic
astronomical fields.  SkyMaker is part of the
@uref{https://www.astromatic.net/projects/efigi, EFIGI} development project.")
    (license license:gpl3+)))

(define-public splash
  (package
    (name "splash")
    (version "4.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/danieljprice/splash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "180zc93185mpvyjrbnrc9jjh96jqgxzlcb4y2yl88dg220ajrlqd"))))
    (build-system gnu-build-system)
    (arguments
     ;; FIXME: Tests failed
     ;; Issue submitted upstream https://github.com/danieljprice/splash/issues/67
     ;;
     ;; make: *** No rule to make target 'test_interpolate3D.o', needed by 'test1'.  Stop.
     ;;
     (list #:tests? #f
           #:parallel-build? #f ;parallel build fails
           #:make-flags #~(list "SYSTEM=gfortran" "PREFIX="
                                (string-append "GIZA_DIR="
                                               #$(this-package-input "giza"))
                                (string-append "DESTDIR="
                                               #$output))
           #:phases #~(modify-phases %standard-phases
                        (delete 'configure)
                        (add-before 'install 'create-install-dirrectories
                          (lambda _
                            (mkdir-p (string-append #$output "/bin")))))))
    (native-inputs
     (list gfortran
           pkg-config
           perl
           python-wrapper))
    (inputs
     (list cairo
           cfitsio
           giza))
    (home-page "https://users.monash.edu.au/~dprice/splash/")
    (synopsis "Astrophysical visualisation tool for smoothed particle hydrodynamics")
    (description
     "SPLASH is visualisation tool for Smoothed Particle Hydrodynamics (SPH)
simulations in one, two and three dimensions, developed mainly for
astrophysics.  It uses a command-line menu but data can be manipulated
interactively in the plotting window.")
    (license license:gpl2+)))

(define-public spot-nik
  (package
    (name "spot-nik")
    (version "1.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/naojsoft/spot")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1psd8sdapwjmc8may6zxn6fih1fn7cf54iwlixmf68k6nkgd2asn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Network access is required to get data set from
      ;; <https://ssd.jpl.nasa.gov/ftp/eph/planets/bsp/de421.bsp>.
      #:tests? #f))
    (native-inputs
     (list python-setuptools-scm))
    (inputs
     (list python-astropy
           python-astroquery
           python-ginga
           python-jplephem
           python-matplotlib
           python-pandas
           python-dateutil
           python-requests
           python-skyfield
           python-pyqt-6
           python-pyside-6))
    (home-page "https://github.com/naojsoft/spot")
    (synopsis "Site Planning and Observation Tool")
    (description
     "SPOT (Site Planning and Observation Tool) is a graphical tool for
planning and conducting astronomical observations at a site. ")
    (license license:bsd-3)))

(define-public stackistry
  (package
    (name "stackistry")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/GreatAttractor/stackistry")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rz29v33n0x0k40hv3v79ym5ylch1v0pbph4i21809gz2al5p7dq"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ; No test target
      #:make-flags
      #~(list
         (string-append
          "SKRY_INCLUDE_PATH=" #$(this-package-input "libskry") "/include")
         (string-append
          "SKRY_LIB_PATH=-L" #$(this-package-input "libskry") "/lib")
         (string-append
          "LIBAV_INCLUDE_PATH=" #$(this-package-input "ffmpeg") "/include"))
      #:phases
      #~(modify-phases %standard-phases
          ;; no configure and tests are provided
          (delete 'configure)
          (add-after 'unpack 'fix-paths
            (lambda _
              (substitute* "src/main.cpp"
                (("\"\\.\\.\", \"lang\"")
                 "\"../share/stackistry\", \"lang\""))
              (substitute* "src/utils.cpp"
                (("\"\\.\\.\", \"icons\"")
                 "\"../share/stackistry\", \"icons\""))))
          (replace 'install
            ;; The Makefile lacks an ‘install’ target.
            (lambda _
              (let* ((out #$output)
                     (bin (string-append out "/bin"))
                     (icons (string-append out "/share/stackistry/icons"))
                     (lang (string-append out "/share/stackistry/lang")))
                (copy-recursively "bin" bin)
                (copy-recursively "icons" icons)
                (copy-recursively "lang" lang)))))))
    (native-inputs
     (list pkg-config))
    (inputs
     (list gtkmm-3 libskry ffmpeg-4))
    (home-page "https://github.com/GreatAttractor/stackistry")
    (synopsis "Astronomical lucky imaging/image stacking tool")
    (description
     "Stackistry implements the lucky imaging principle of astronomical
imaging: creating a high-quality still image out of a series of many (possibly
thousands) low quality ones (blurred, deformed, noisy).  The resulting image
stack typically requires post-processing, including sharpening (e.g. via
deconvolution).  Such post-processing is not performed by Stackistry.")
    (license license:gpl3+)))

(define-public statcont
  (let ((commit "54786adababe822de1971a713d4860637dd3a9f4")
        (revision "0"))
    (package
      (name "statcont")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/radio-astro-tools/statcont")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "09m97fz57yn17smqp5b28b50hv93naqcvpnqkfnk2yjg4mxmvl5a"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        #:phases
        #~(modify-phases %standard-phases
            (replace 'check
              ;; statcont expects .dat files (ispec) under "data/" directory
              ;; and accepts file name without ".dat" extension.
              (lambda* (#:key tests? #:allow-other-keys)
                (when tests?
                  (setenv "HOME" "/tmp")
                  (mkdir "data")
                  (for-each
                   (lambda (dat)
                     (let* ((file (basename dat))
                            (ispec (substring file 0 (- (string-length file) 4))))
                       (copy-file dat (string-append "data/" file))
                       (invoke "statcont" "--ispec" ispec "--noise" "1")))
                   (find-files "tests" "\\.dat$"))))))))
      (native-inputs
       (list python-pytest
             python-pytest-astropy
             python-pytest-doctestplus
             python-setuptools
             python-setuptools-scm))
      (inputs
       (list python-astropy
             python-numpy
             python-scipy
             python-matplotlib))
      (home-page "https://hera.ph1.uni-koeln.de/~sanchez/statcont")
      (synopsis "Continuum measurement tools for crowded-line spectra")
      (description
       "STATCONT is a python-based tool designed to determine the continuum
emission level in line-rich spectral data.  The tool inspects the intensity
distribution of a given spectrum and automatically determines the continuum
level by using differeng statistical approaches.  The different methods
included in STATCONT have been tested against synthetic data.  We conclude
that the sigma-clipping algorithm provides the most accurate continuum level
determination, together with information on the uncertainty in its
determination.

 This uncertainty is used to correct the final continuum emission level,
resulting in the here-called 'corrected sigma-clipping method' or cSCM.  The
cSCM has been tested against synthetic data cubes reproducing typical
conditions found in astronomical line-rich sources.  In general, we obtain
accuracies of < 10 % in the continuum determination, and < 5 % in most cases.
The main products of STATCONT are the continuum emission level, together with
its uncertainty, and data cubes containing only spectral line emission, i.e.
continuum-subtracted data cubes.  STATCONT also includes the option to
estimate the spectral index or variation of the continuum emission with
frequency.")
      (license license:bsd-3))))

(define-public stellarium
  (package
    (name "stellarium")
    (version "26.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Stellarium/stellarium")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14kfsn77jphvfla45h2r51s2xcj98x51njsap9d6a5qbnjwvjjkq"))))
    (build-system qt-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DENABLE_TESTING=ON"
              (string-append "-DCMAKE_CXX_FLAGS=-isystem "
                             #$(this-package-input "qtpositioning") "/include/qt6"
                             " -isystem "
                             #$(this-package-input "qtserialport") "/include/qt6"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'set-offscreen-display
            (lambda _
              (setenv "QT_QPA_PLATFORM" "offscreen")
              (setenv "HOME" "/tmp"))))))
    (inputs
     (list calcmysky
           eigen
           glm
           gpsd
           indi
           libnova
           md4c
           nlopt
           openssl
           qtbase
           qtcharts
           qtlocation
           qtmultimedia
           qtpositioning
           qtserialport
           qtsvg
           qttranslations
           qtwayland
           qtwebengine
           qxlsx
           zlib))
    (native-inputs
     (list doxygen
           gettext-minimal
           graphviz
           mesa
           perl
           python-wrapper
           qttools))
    (home-page "https://stellarium.org/")
    (synopsis "Planetarium and 3D sky viewer")
    (description
     "Stellarium shows a realistic sky in 3D, just like what you see with the
naked eye, binoculars, or a telescope.  It can be used to control telescopes
over a serial port for tracking celestial objects.")
    (license license:gpl2+)))

(define-public stiff
  (package
    (name "stiff")
    (version "2.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/astromatic/stiff")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1iffrncag1w6nd9c6v3dlx9m79nfg6ph42i0gsvlq8pvjph7s6pa"))))
    (build-system gnu-build-system)
    (arguments
     (list #:configure-flags
           #~(list "CFLAGS=-O2 -g -fcommon")))
    (inputs
     (list libtiff zlib libjpeg-turbo))
    (home-page "https://www.astromatic.net/software/stiff/")
    (synopsis "Convert scientific FITS images to TIFF format")
    (description
     "STIFF is a program that converts scientific @acronym{FITS, Flexible Image
Transport System} images to the more popular TIFF format for illustration
purposes.")
    (license license:gpl3+)))

(define-public stuff
  ;; XXX: No version tag available in GitHub.
  ;; See: https://github.com/astromatic/stuff/issues/6
  (let ((commit "9cf363216a0d5c3d41b3dc759994feee3be0fc4e")
        (revision "0"))
    (package
      (name "stuff")
      (version (git-version "2.0.1" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/astromatic/stuff")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1n7f2f7llwf1fbliypblia3xyrh69yy1rqbwwhz897qd92fxnl5i"))))
      (build-system gnu-build-system)
      (native-inputs
       (list autoconf automake libtool pkg-config))
      (home-page "https://www.astromatic.net/software/stuff")
      (synopsis "Astronomical catalogue simulation")
      (description
       "Stuff is a program that simulates \"perfect\" astronomical
catalogues. It generates object lists in ASCII which can read by the SkyMaker
program to produce realistic astronomical fields.  Stuff is part of the
@uref{https://www.astromatic.net/projects/efigi, EFIGI} development project.")
      (license license:gpl3+))))

(define-public sunwait
  (package
    (name "sunwait")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://github.com/risacher/sunwait")
         (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mzc8bb7zzl1ch3v7w08vw2v50yjxvr7phyb78njpq89wy6hsrxz"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ; no tests provided
      #:make-flags
      #~(list (string-append "CC=" #$(cc-for-target)))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure) ; no configure script is provided
          (replace 'install
            (lambda _
              (install-file "sunwait"
                            (string-append #$output "/bin")))))))
    (home-page "https://github.com/risacher/sunwait")
    (synopsis "Sunrise and sunset times calculation")
    (description
     "Sunwait calculates sunrise or sunset times with civil, nautical,
astronomical and custom twilights.  The sun's position is calculated using
time, and position - latitude and longitude should be specified on the command
line.

Features:

@itemize
@item calculates sunrise and sunset for given coordinates
@item can wait for sunrise/sunset, or return DAY or NIGHT codes
@item works with Windows Task Scheduler (or cron)
@item supports custom twilight angles
@item used to automate domestic lighting with Arduino transmitter and radio
controlled sockets
@end itemize")
    (license license:gpl3)))

(define-public swarp
  (package
    (name "swarp")
    (version "2.41.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/swarp")
             (commit (string-append version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00463r5rd4xl74xs4h1n4gl2qk7v9p5nw9x05pbzgh8jm77q90qq"))))
    (build-system gnu-build-system)
    (native-inputs
     (list automake autoconf libtool pkg-config))
    (inputs
     (list cfitsio))
    (home-page "https://www.astromatic.net/software/swarp")
    (synopsis "FITS image resampling and co-addition")
    (description
     "SWarp is a program that resamples and co-adds together FITS images using
any arbitrary astrometric projection defined in the WCS standard.")
    (license license:gpl3+)))

(define-public tangos
  (package
    (name "tangos")
    (version "1.13.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pynbody/tangos")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1cwi6p6jr6rsm9dy33cn1ss5ilxj31xj97xm6kazmyp15cynxrxy"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 512 passed, 1 skipped, 1 deselected, 288 warnings
      #:test-flags
      ;; OSError: File PosixPath('test_simulations/test_tipsy/tiny.000640'):
      ;; format not understood or does not exist
      #~(list "--deselect=tests/test_bh_reader.py::test_bhlog" )
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-broken-scripts
            (lambda _
              ;; TODO: Report upstram.
              ;; I could not find "Simpy" module, see:
              ;; - URL: <https://github.com/pynbody/tangos/commit>
              ;; - commit: 7de987e27d756278c4571dc65f36d377027fa29d
              ;; - comment: #commitcomment-167855052
              (delete-file "tangos/scripts/preprocess_bh.py")
              (substitute* "setup.py"
                ;; ModuleNotFoundError: No module named
                ;; 'tangos.scripts.bh_timelink'
                ((".*tangos_bh_timelink =.*") "")
                ;; It looks this script uses not a publicly available module:
                ;; import Simpy.BlackHoles.orbit.
                ((".*tangos_preprocess_bh =.*") ""))))
         (add-before 'check 'pre-check
           (lambda _
             (setenv "HOME" "/tmp")
             (setenv "TANGOS_TESTING_DB_BACKEND" "sqlite"))))))
    (native-inputs
     (list python-pymysql
           python-pynbody
           python-pyquery
           python-pytest
           python-webtest
           python-yt))
    (inputs
     (list python-hupper
           python-matplotlib
           python-more-itertools
           python-numpy
           python-packaging
           python-pastedeploy
           python-plaster
           python-plaster-pastedeploy
           python-psycopg2
           python-pymysql
           python-pyparsing
           python-pyramid
           python-pyramid-debugtoolbar
           python-pyramid-jinja2
           python-pyramid-retry
           python-pyramid-tm
           python-repoze-lru
           python-scipy
           python-setuptools
           python-sqlalchemy
           python-tblib
           python-tqdm
           python-translationstring
           python-venusian
           python-waitress
           python-webob
           python-zope-deprecation
           python-zope-interface
           python-zope-sqlalchemy))
    (home-page "https://github.com/pynbody/tangos")
    (synopsis "Agile numerical galaxy organisation system")
    (description
     "TANGOS is a tool to build a database (along the lines of
@url{http://icc.dur.ac.uk/Eagle/database.php, Eagle} or
@url{https://www.cosmosim.org/cms/documentation/projects/multidark-bolshoi-project/,
MultiDark}) for cosmological and zoom simulations.

Features:
@itemize
@item designed to store and manage results from custom analysis code
@item provides web and Python interfaces
@item science-focussed queries across entire merger trees, without requiring
any knowledge of SQL
@item manages the process of populating the database with science data,
including auto-parallelising custom analysis
@item customization with multiple Python modules such as @code{pynbody} or
@code{yt} to process raw simulation data
@item supports file-based database SQLite, server-based MySQL and PostgreSQL
@end itemize")
    (license license:bsd-3)))

(define-public tempo
  (package
    (name "tempo")
    (version "13.103")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://sourceforge/tempo/tempo-"
                           version ".tar.gz"))
       (sha256
        (base32 "1ghml56sd7rhwymrlqlvj3g12hjyqvk2sjl08rqlf5y7dwdp0nvl"))))
    (build-system gnu-build-system)
    (native-inputs
     (list gfortran))
    (home-page "https://github.com/nanograv/tempo")
    (synopsis "Pulsar timing data analysis program")
    (description
     "Tempo analyzes pulsar timing data.  Pulse times of arrival (TOAs),
pulsar model parameters, and coded instructions are read from one or more
input files.  The TOAs are fitted by a pulse timing model incorporating
transformation to the solar-system barycenter, pulsar rotation and spin-down
and, where necessary, one of several binary models.  Program output includes
parameter values and uncertainties, residual pulse arrival times, chi-squared
statistics, and the covariance matrix of the model.  In prediction
mode,ephemerides of pulse phase behavior (in the form of polynomial
expansions) are calculated from input timing models.")
    (license license:gpl2+)))

(define-public tempo2
  (package
    (name "tempo2")
    (version "2026.04.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://bitbucket.org/psrsoft/tempo2")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vwsp06anvq5lw3lrz18hwxd62iflgh0a8g22kvm1j6aicw3zixj"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-pathes
            (lambda _
              (substitute* (list "bootstrap" "plugin/make_build_settings.sh")
                (("/bin/bash") (which "bash"))
                (("/bin/echo") "echo"))))
          (add-before 'configure 'set-t2runtime-path
            (lambda _
              (setenv "TEMPO2" (string-append #$output "/share/runtime"))))
          (add-after 'install 'install-t2runtime-files
            (lambda _
              (copy-recursively "T2runtime"
                                (string-append #$output "/share/runtime")))))))
    (native-inputs
     (list autoconf
           automake
           gfortran
           libtool
           pkg-config))
    (home-page "https://bitbucket.org/psrsoft/tempo2")
    (synopsis "High precision pulsar timing tool")
    (description
     "Tempo2 is a pulsar timing package, based on the old FORTRAN TEMPO code
to address some shortcomings in that code for high precision pulsar timing.
See related paper
@url{https://ui.adsabs.harvard.edu/abs/2006MNRAS.369..655H/abstract}.")
    (license license:gpl3+)))

(define-public tenmon
  (package
    (name "tenmon")
    (version "20261023")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitea.nouspiro.space/nou/tenmon")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10a95y8zdaw8lfbi8qb87ynznk6z5ydvyl1ak3v8x3jahznzirv9"))))
    (build-system qt-build-system)
    (arguments
     (list
      #:qtbase qtbase
      #:tests? #f ;no test target
      #:phases
      #~(modify-phases %standard-phases
          ;; libxisf is expected to be found as git submodule, link it before
          ;; build.
          (add-after 'unpack 'link-libxisf
            (lambda _
              (rmdir "libXISF")
              (symlink #+(package-source (this-package-native-input "libxisf"))
                       (string-append (getcwd) "/libXISF")))))))
    (native-inputs
     (list git-minimal/pinned
           libxisf
           pkg-config ))
    (inputs
     (list cfitsio
           glu
           gsl
           libexif
           libraw
           qtbase
           qtcharts
           qtdeclarative
           qtsvg
           qtwayland
           wcslib
           zstd
           (list zstd "lib")))
    (home-page "https://nouspiro.space/?page_id=206")
    (synopsis "FITS and XISF image viewer, converter and indexer")
    (description
     "FITS/XISF image viewer with multithreaded image loading.  It is intended
primarily for viewing astro photos and images with support of following
formats:

@itemize
@item FITS 8, 16 bit integer and 32 bit float
@item XISF 8, 16 bit integer and 32 bit float
@item RAW CR2, DNG, NEF
@item JPEG, PNG, BMP, GIF, PBM, PGM, PPM and SVG images
@end itemize

Features:
@itemize
@item using same stretch function as PixInsight
@item OpenGL accelerated drawing
@item index and search FITS XISF header data
@item quick mark images and then copy/move marked files
@item convert FITS <-> XISF
@item convert FITS/XISF -> JPEG/PNG
@item image statistics mean, media, min, max
@item support for WCS
@item thumbnails
@item convert CFA images to colour - debayer
@item color space aware
@end itemize")
    (license license:gpl3+)))

(define-public termtrack
  (package
    (name "termtrack")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/trehn/termtrack")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g0q793lmzpv38yccp6951g4cg9rn4vby90f2dp405fl7l7cq5cx"))))
    (build-system pyproject-build-system)
    (arguments '(#:tests? #f))   ;no tests
    (native-inputs
     (list python-setuptools))
    (inputs
     (list python-pillow
           python-pyshp
           python-requests
           python-skyfield))
    (home-page "https://github.com/trehn/termtrack")
    (synopsis "Track satellites in your terminal")
    (description
     "@code{termtrack} is @acronym{CLI, Command Line Interface} which tracks
orbiting objects (such as the International Space Station) directly in
terminal.")
    (license license:gpl3)))

(define-public unsio
  ;; There is no versioned tag, use the latest commit.
  (let ((commit "ac48210ec24432ec3ad330c4203e7eb21876a921")
        (revision "1"))
    (package
      (name "unsio")
      (version (git-version "1.3.3" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://gitlab.lam.fr/infrastructure/unsio")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0diiiflwz5yw2hpk3xj5x5iviyfibim4lhs02qn07hfw86qi9vn2"))
                (modules '((guix build utils)))
                (snippet
                  ;; force installation into lib/ instead of lib64/
                  #~(substitute* "cmake/DetectCpackGenerator.cmake"
                      (("lib64") "lib")))))
      (build-system cmake-build-system)
      (arguments
       (list #:tests? #f ; no tests
             #:build-type "Release" ; to improve performance
             #:configure-flags #~(list "-DCMAKE_CXX_STANDARD=14")))
      (inputs (list gfortran hdf5 perl sqlite zlib))
      (home-page "https://projets.lam.fr/projects/unsio/wiki")
      (synopsis "Input and output routines for n-body file formats")
      (description
       "@acronym{UNSIO, Universal Nbody Snapshot Input Output} provides
an API for performing input and output operations on different kinds of
n-body file formats (nemo, Gadget binaries 1 and 2, Gadget hdf5, Ramses).")
      (license license:cecill))))

(define-public uraniborg
  (package
    (name "uraniborg")
    (version "0.0.15")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/astronexus/uraniborg")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0wniyp6rw2gcv1plqdqqx8l9qa1yr2rap6yhhq628ynj846v0xk4"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "bitbucket.org/dpnash/uraniborg"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'patch-config
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (substitute* "consts.go"
                  (("DEFAULT_BASE_DIR = \".\"")  (format #f "DEFAULT_BASE_DIR = ~s" #$output))
                  (("\"config\"") (format #f "~s" "etc/uraniborg"))
                  (("\"data\"") (format #f "~s" "share/uraniborg/data"))
                  (("\"charts\"") (format #f "~s" "share/uraniborg/charts"))
                  (("\"fonts\"") (format #f "~s" "share/uraniborg/fonts")))
                (substitute* (find-files "config" ".*\\.yaml$")
                  (("fonts/") (string-append #$output "/share/uraniborg/fonts/"))))))
          (add-after 'install 'install-runtime-files
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (let ((etc (string-append #$output "/etc/uraniborg"))
                      (data (string-append #$output "/share/uraniborg/data"))
                      (charts (string-append #$output "/share/uraniborg/charts"))
                      (fonts (string-append #$output "/share/uraniborg/fonts")))
                  (copy-recursively "config" etc)
                  (copy-recursively "charts" charts)
                  (copy-recursively "fonts" fonts)
                  (system* "gunzip" "data/athyg_33_subset.csv.gz")
                  (install-file "data/athyg_33_subset.csv" data)))))
          (delete 'check)
          (add-after 'install-runtime-files 'post-install-check
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (when tests?
                (with-directory-excursion (string-append "src/" import-path)
                  (invoke "go" "test" "-v" "./..."))))))))
    (native-inputs
     (list go-codeberg-org-astronexus-brahe
           go-dario-cat-mergo
           go-github-com-fogleman-gg
           go-github-com-fsnotify-fsnotify
           go-gopkg-in-yaml-v3))
    (home-page "https://codeberg.org/astronexus/uraniborg")
    (synopsis "CLI star chart application for the AT-HYG catalog")
    (description
     "@code{uraniborg} is a CLI visualization tool and star chart \"engine\"
for the Augmented Tycho + HYG (AT-HYG) star catalog.  The
@url{https://codeberg.org/astronexus/athyg, AT-HYG} catalog consists of stars
from the Tycho-2 star catalog, augmented with additional distance and velocity
information from Gaia DR3, as well as the \"classic\" / historical information
from the HYG catalog.

@code{uraniborg} lets you view the sky from both the solar system and from any
star in the AT-HYG catalog with a known distance (over 2.5 million stars
currently).

Base directory containing custom config, data, charts and fonts may be
adjusted with command line option @code{-b}, by default set to store path.")
    (license (list license:asl2.0    ;; Roboto fonts
                   license:silofl1.1 ;; Noto Sans fonts
                   license:gpl3+))))

(define-public uranimator
  ;; No release or version tags.
  (let ((commit "d96f0084c029667f313ec72aade9968fa5bb506e")
        (revision "1"))
    (package
      (name "uranimator")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://codeberg.org/astronexus/uranimator.git")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1yf1ghzzpnh0v1ra6dv4l135jgbs28pzadqig8cy8bwi9jq5wlrn"))))
      (build-system go-build-system)
      (arguments
       (list
        #:install-source? #f
        #:import-path "codeberg.org/astronexus/uranimator"))
      (native-inputs
       (list go-codeberg-org-astronexus-brahe
             go-github-com-jessevdk-go-flags
             go-gonum-org-v1-gonum
             go-gopkg-in-yaml-v3))
      (home-page "https://codeberg.org/astronexus/uranimator")
      (synopsis "Create sets of astro .png files that can be turned into animations")
      (description
       "@code{uranimator} is a CLI tool that works with your existing
@url{https://codeberg.org/astronexus/uraniborg,(code uraniborg)} install to
create animations.  See how the sky evolves over a million years or what
traveling to a star 100 light years away looks like.")
      (license license:agpl3))))

(define-public wcslib
  (package
    (name "wcslib")
    (version "8.10")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.atnf.csiro.au/computing/software/wcs/"
                           "wcslib-releases/"
                           "wcslib-" version ".tar.bz2"))
       (sha256
        (base32 "13dxgc3rfdjn47rg5kzi91f9nnbf948nj4sny08299d9dlqd755k"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "C/flexed")))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "--with-cfitsiolib="
                             #$(this-package-input "cfitsio") "/lib")
              (string-append "--with-cfitsioinc="
                             #$(this-package-input "cfitsio") "/include"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'install-license-files) ; installed by ‘make install’
          (add-before 'configure 'patch-/bin/sh
            (lambda _
              (substitute* "makedefs.in"
                (("/bin/sh") "sh")))))))
    ;; TODO: Fix build with gfortran and pack missing optional pgplot.
    ;; (inputs (list gfortran pgplot))
    (inputs
     (list cfitsio))
    (native-inputs
     (list flex))
    (home-page "https://www.atnf.csiro.au/computing/software/wcs/")
    (synopsis "Library which implements the FITS WCS standard")
    (description "The FITS \"World Coordinate System\" (@dfn{WCS}) standard
defines keywords and usage that provide for the description of astronomical
coordinate systems in a @dfn{FITS} (Flexible Image Transport System) image
header.")
    (license license:lgpl3+)))

;;; The version is required for julia-wcs-jll and julia-wcs.  They do not
;;; support version higher than 7.x.
(define-public wcslib-7.12
  (package
    (inherit wcslib)
    (version "7.12")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.atnf.csiro.au/computing/software/wcs/"
                           "wcslib-" version ".tar.bz2"))
       (sha256
        (base32 "1m3bx6gh5w3c7vvsqcki0x20mg8lilg13m0i8nh7za89w58dxy4w"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "C/flexed")))))
    (properties '((hidden? . #t)))))

(define-public wcslib-8.6
  (package
    (inherit wcslib)
    (name "wcslib")
    (version "8.6")
    (source
     (origin
       (inherit (package-source wcslib))
       (method url-fetch)
       (uri (string-append "https://www.atnf.csiro.au/computing/software/wcs/"
                           "wcslib-releases/"
                           "wcslib-" version ".tar.bz2"))
       (sha256
        (base32 "0nndcz82qvfx3hhhw0bylyrydnc23a8bqhp71w4yz6d10lv44c70"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "C/flexed")))))))

(define-public wcstools
  (package
    (name "wcstools")
    (version "3.9.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "http://tdc-www.harvard.edu/software/wcstools/wcstools-"
             version ".tar.gz"))
       (sha256
        (base32 "125hqzspvqrx6372smzsmxwg06ib2arjc5awnwnq53w1xdq6jpsj"))
       (patches (search-patches "wcstools-extend-makefiles.patch"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ;No tests provided.
      #:make-flags
      #~(list (string-append "CC=" #$(cc-for-target))
              (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure))))
    (home-page "http://tdc-www.harvard.edu/software/wcstools/")
    (synopsis "Handle the WCS of a FITS image")
    (description
     "WCSTools is a set of software utilities, written in C, which create,
display and manipulate the world coordinate system of a FITS or IRAF image,
using specific keywords in the image header which relate pixel position within
the image to position on the sky.  Auxiliary programs search star catalogs and
manipulate images.")
    (license license:gpl2+)))

(define-public webbpsf-data
  (package
    (name "webbpsf-data")
    (version "1.5.0")
    (source
     (origin
       (method url-fetch)
       ;; 73.9MiB archive
       (uri "https://stsci.box.com/shared/static/qxpiaxsjwo15ml6m4pkhtk36c9jgj70k.gz")
       (file-name (string-append "webbpsf-data-" version ".tar.gz"))
       (sha256
        (base32 "0lnzjvn9276v00p5g4894jgdb9mw4mr89q64l7ywikz9khk3j5gc"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan #~'(("." "share/webbpsf-data"))))
    (home-page "https://webbpsf.readthedocs.io/en/stable/installation.html")
    (synopsis "JWST pupil shape, instrument throughputs, and aperture positions data files")
    (description
     "This package contains FIT and CSV files required for WebbPSF
installation and distributed separately from it.")
    (license license:bsd-3)))

(define-public weightwatcher
  (package
    (name "weightwatcher")
    (version "1.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/astromatic/weightwatcher")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0701z6bdqq32jv7ga3n6jh27q684ni0hbfjm1mak7rh0qqx089gi"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "CFLAGS=-fcommon")))      ; fix build with GCC 10
    (home-page "https://www.astromatic.net/software/weightwatcher")
    (synopsis "Weight-map/flag-map multiplexer and rasteriser")
    (description
     "Weightwatcher is a program hat combines weight-maps, flag-maps and
polygon data in order to produce control maps which can directly be used in
astronomical image-processing packages like Drizzle, Swarp or SExtractor.")
    (license license:gpl3+)))

(define-public xplanet
  (package
    (name "xplanet")
    (version "1.3.1")
    (source
     (origin
       (method url-fetch)
       (uri
        (string-append
         "mirror://sourceforge/xplanet/xplanet/"
         version "/xplanet-" version ".tar.gz"))
       (sha256
        (base32 "1rzc1alph03j67lrr66499zl0wqndiipmj99nqgvh9xzm1qdb023"))
       (patches
        (search-patches
         "xplanet-1.3.1-cxx11-eof.patch"
         "xplanet-1.3.1-libdisplay_DisplayOutput.cpp.patch"
         "xplanet-1.3.1-libimage_gif.c.patch"
         "xplanet-1.3.1-xpUtil-Add2017LeapSecond.cpp.patch"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         ;; No NASA JPL cspice support.
         "--without-cspice"
         (string-append "CPPFLAGS=-I" #$(this-package-input "netpbm")
                        "/include/netpbm"))))
    (native-inputs
     (list pkg-config))
    (inputs
     (list freetype
           giflib
           libice
           libjpeg-turbo
           libpng
           libtiff
           libx11
           libxscrnsaver
           netpbm
           pango
           zlib))
    (home-page "https://xplanet.sourceforge.net/")
    (synopsis "Planetary body renderer")
    (description
     "Xplanet renders an image of a planet into an X window or file.
All of the major planets and most satellites can be drawn and different map
projections are also supported, including azimuthal, hemisphere, Lambert,
Mercator, Mollweide, Peters, polyconic, orthographic and rectangular.")
    (license license:gpl2+)))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above in alphabetical order.
;;;
