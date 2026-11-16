;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2022, 2023, 2024, 2025 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2013, 2015, 2017, 2018, 2021 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2016-2026 Nicolas Goaziou <mail@nicolasgoaziou.fr>
;;; Copyright © 2014, 2018 Mark H Weaver <mhw@netris.org>
;;; Copyright © 2016, 2018, 2019, 2021, 2023 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2017, 2020-2022 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2017–2021 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2017 Marius Bakke <mbakke@fastmail.com>
;;; Copyright © 2017, 2019, 2021, 2022 Eric Bavier <bavier@posteo.net>
;;; Copyright © 2019 Mathieu Othacehe <m.othacehe@gmail.com>
;;; Copyright © 2020 Björn Höfling <bjoern.hoefling@bjoernhoefling.de>
;;; Copyright © 2020 Jakub Kądziołka <kuba@kadziolka.net>
;;; Copyright © 2020 Vincent Legoll <vincent.legoll@gmail.com>
;;; Copyright © 2020, 2021, 2023, 2024, 2025 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2021 Lars-Dominik Braun <ldb@leibniz-psychology.org>
;;; Copyright © 2022 宋文武 <iyzsong@envs.net>
;;; Copyright © 2022 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2023 Mehmet Tekman <mtekman89@gmail.com>
;;; Copyright © 2025-2026 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2025 Nigko Yerden <nigko.yerden@gmail.com>
;;; Copyright © 2025 Skylar Hill <stellarskylark@posteo.net>
;;; Copyright © 2025 Janneke Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2025 Andy Tai <atai@atai.org>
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

(define-module (gnu packages algebra)
  #:use-module (gnu packages)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages toolkits)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages image)
  #:use-module (gnu packages java)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages multiprecision)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages ocaml)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages pulseaudio)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages ruby)
  #:use-module (gnu packages shells)
  #:use-module (gnu packages tex)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages text-editors)
  #:use-module (gnu packages xiph)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (guix build-system ant)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system r)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix hg-download)
  #:use-module (guix svn-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (ice-9 match))


(define-public mpfrcx
  (package
   (name "mpfrcx")
   (version "0.6.3")
   (source (origin
            (method url-fetch)
            (uri (string-append
                  "http://www.multiprecision.org/downloads/mpfrcx-"
                  version ".tar.gz"))
            (sha256
             (base32
              "1545vgizpypqi2rrriad0ybqv0qwbn9zr0ibxpk00gha9ihv7acx"))))
   (build-system gnu-build-system)
   (propagated-inputs
     (list gmp mpfr mpc)) ; Header files are included by mpfrcx.h.
   (synopsis "Arithmetic of polynomials over arbitrary precision numbers")
   (description
    "Mpfrcx is a library for the arithmetic of univariate polynomials over
arbitrary precision real (mpfr) or complex (mpc) numbers, without control
on the rounding.  For the time being, only the few functions needed to
implement the floating point approach to complex multiplication are
implemented.  On the other hand, these comprise asymptotically fast
multiplication routines such as Toom–Cook and the FFT.")
   (license license:lgpl3+)
   (home-page "https://www.multiprecision.org/mpfrcx/")))

(define-public gf2x
  (package
    (name "gf2x")
    (version "1.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.inria.fr/gf2x/gf2x")
                    (commit (string-append name "-" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "04g5jg0i4vz46b4w2dvbmahwzi3k6b8g515mfw7im1inc78s14id"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "CFLAGS=-g -O2 -Wno-error=implicit-function-declaration")))
    (native-inputs (list autoconf automake libtool))
    (synopsis "Arithmetic of polynomials over binary finite fields")
    (description
     "The gf2x library provides arithmetic of polynomials over finite fields
of characteristic 2.  It implements the multiplication, squaring and
greatest common divisor operations.")
    (home-page "https://gitlab.inria.fr/gf2x/gf2x")
    (license license:gpl3+)))

(define-public cm
  (package
   (name "cm")
   (version "0.4.4")
   (source (origin
            (method url-fetch)
            (uri (string-append
                  "https://www.multiprecision.org/downloads/cm-"
                  version ".tar.gz"))
            (sha256
             (base32
              "0zkdl4cka32jclhajm7wdpkyzjq1335l58janjisv88a1di9gyy6"))))
   (build-system gnu-build-system)
   (propagated-inputs
     (list mpfrcx zlib)) ; Header files included from lib/cm.h.
   (inputs
     (list flint pari-gp))
   (synopsis "CM constructions for elliptic curves")
   (description
    "The CM software implements the construction of ring class fields of
imaginary quadratic number fields and of elliptic curves with complex
multiplication via floating point approximations, and the elliptic curve
primality proving algorithm (ECPP).  It consists of libraries
that can be called from within a C program and of executable command
line applications.")
   (license license:gpl3+)
   (home-page "https://www.multiprecision.org/cm/")))

(define-public fplll
  (package
    (name "fplll")
    (version "5.5.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/fplll/fplll")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0m38c1h5586aykac1yy5753a2ygggasrhmmrk092lcnl55ldgy2s"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (propagated-inputs ; header files pulled in by fplll/defs.h
     (list gmp mpfr))
    (home-page "https://github.com/fplll/fplll")
    (synopsis "Library for LLL-reduction of euclidean lattices")
    (description
     "fplll contains implementations of several lattice algorithms.
The implementation relies on floating-point orthogonalization, and LLL
is central to the code, hence the name.

It includes implementations of floating-point LLL reduction
algorithms, offering different speed/guarantees ratios.  It contains
a @emph{wrapper} choosing the estimated best sequence of variants in
order to provide a guaranteed output as fast as possible.  In the case
of the wrapper, the succession of variants is oblivious to the user.

It includes an implementation of the BKZ reduction algorithm,
including the BKZ-2.0 improvements (extreme enumeration
pruning, pre-processing of blocks, early termination).  Additionally,
Slide reduction and self dual BKZ are supported.

It also includes a floating-point implementation of the
Kannan-Fincke-Pohst algorithm that finds a shortest non-zero lattice
vector.  For the same task, the GaussSieve algorithm is also available
in fplll.  Finally, it contains a variant of the enumeration algorithm
that computes a lattice vector closest to a given vector belonging to
the real span of the lattice.")
    (license license:lgpl2.1+)))

(define-public python-fpylll
  (package
    (name "python-fpylll")
    (version "0.6.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "fpylll" version))
       (sha256
        (base32
         "1k9fcfcf0p0z0szd1f5973mg9ixl51vmhifc684l2sm4mpc607bi"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (inputs
     (list fplll gmp mpfr pari-gp))
    (propagated-inputs
     (list python-cysignals python-cython python-flake8 python-numpy))
    (home-page "https://github.com/fplll/fpylll")
    (synopsis "Python interface for fplll")
    (description "fpylll is a Python wrapper for fplll.")
    (license license:gpl2+)))

(define pari-galdata
  ;; version from 2008-04-12
  (origin
    (method url-fetch)
    ;; no versioning, old files seem to be moved to `old/...' on update
    (uri "https://pari.math.u-bordeaux.fr/pub/pari/packages/galdata.tgz")
    (sha256
     (base32
      "1pch6bk76f1i6cwwgm7hhxi5h71m52lqayp4mnyj0jmjk406bhdp"))))

(define pari-seadata-small
  ;; version from 2009-06-18
  (origin
    (method url-fetch)
    (uri "https://pari.math.u-bordeaux.fr/pub/pari/packages/seadata-small.tgz")
    (sha256
     (base32
      "13qafribxwkz8h3haa0cng7arz0kh7398br4y7vqs9ib8w9yjnxz"))))

(define-public pari-gp
  (package
    (name "pari-gp")
    (version "2.17.4")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://pari.math.u-bordeaux.fr/pub/pari/unix/pari-"
                    version ".tar.gz"))
              (sha256
               (base32
                "0lsbra48dkp9k5n4k7kg0dvnp4f6mchbrb9z9cw7s04iqfcisr82"))))
    (build-system gnu-build-system)
    (native-inputs (list (texlive-local-tree)))
    (inputs (list gmp libx11 perl readline))
    (arguments
     (list
      #:test-target "dobench"
      #:phases
      #~(modify-phases %standard-phases
          (replace 'configure
            (lambda _
              (invoke "./Configure"
                      "--mt=pthread"
                      (string-append "--prefix=" #$output))))
          (add-after 'install 'install-data
            (lambda _
              (invoke "tar" "-xvf" #$pari-galdata)
              (invoke "tar" "-xvf" #$pari-seadata-small)
              (copy-recursively "data/" (string-append
                                         #$output
                                         "/share/pari")))))))
    (synopsis "PARI/GP, a computer algebra system for number theory")
    (description
     "PARI/GP is a widely used computer algebra system designed for fast
computations in number theory (factorisations, algebraic number theory,
elliptic curves...), but it also contains a large number of other useful
functions to compute with mathematical entities such as matrices,
polynomials, power series, algebraic numbers, etc., and a lot of
transcendental functions.
PARI is also available as a C library to allow for faster computations.")
    (license license:gpl2+)
    (home-page "https://pari.math.u-bordeaux.fr/")))

(define-public gp2c
  (package
   (name "gp2c")
   (version "0.0.15")
   (source (origin
            (method url-fetch)
            (uri (string-append
                  "https://pari.math.u-bordeaux.fr/pub/pari/GP2C/gp2c-"
                  version ".tar.gz"))
            (sha256
              (base32
                "0vcy33n2wr6h1iw40wpx26yrkiqq2vfql3fdxyd1pn852q4g9av5"))))
   (build-system gnu-build-system)
   (native-inputs (list perl))
   (inputs (list pari-gp))
   (arguments
    '(#:configure-flags
      (list (string-append "--with-paricfg="
                           (assoc-ref %build-inputs "pari-gp")
                           "/lib/pari/pari.cfg"))))
   (synopsis "PARI/GP, a computer algebra system for number theory")
   (description
    "PARI/GP is a widely used computer algebra system designed for fast
computations in number theory (factorisations, algebraic number theory,
elliptic curves...), but it also contains a large number of other useful
functions to compute with mathematical entities such as matrices,
polynomials, power series, algebraic numbers, etc., and a lot of
transcendental functions.
PARI is also available as a C library to allow for faster computations.

GP2C, the GP to C compiler, translates GP scripts to PARI programs.")
   (license license:gpl2)
   (home-page "https://pari.math.u-bordeaux.fr/")))

(define-public paritwine
  (package
    (name "paritwine")
    (version "0.2.3")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://www.multiprecision.org/downloads/" name
                    "-" version
                    ".tar.gz"))
              (sha256
               (base32
                "0f2xnngjl224954c5lcy738fn6jv5f5rn60j0wl5pxcbppgqd6gd"))))
    (build-system gnu-build-system)
    (propagated-inputs (list pari-gp
                             gmp
                             mpfr
                             mpc
                             cmh
                             flint)) ; referenced in src/paritwine.h
    (synopsis "Glue library between PARI/GP and other mathematics libraries")
    (description
     "PariTwine is a glue library between the system for computer algebra
and number theory PARI/GP and a number of other mathematics libraries,
currently GMP, GNU MPFR, GNU MPC, FLINT and CMH.")
    (license license:gpl2+)
    (home-page "https://www.multiprecision.org/paritwine/index.html")))

(define-public cmh
  (package
    (name "cmh")
    (version "1.1.2")
    (source (origin
              (method url-fetch)
              ;; Git repo at <https://gitlab.inria.fr/cmh/cmh>.
              (uri (string-append
                    "https://www.multiprecision.org/downloads/cmh-" version
                    ".tar.gz"))
              (sha256
               (base32
                "1x138v1b3qr2jvzqpwwwgdm98r267jq2w5h9s938qa3b7p7k66cz"))))
    (build-system gnu-build-system)
    (inputs (list gmp
                  mpfr
                  mpc
                  mpfrcx
                  fplll
                  pari-gp))
    (synopsis "Igusa class polynomial computations")
    (description
     "The CMH software computes Igusa (genus 2) class polynomials, which
parameterize the CM points in the moduli space of 2-dimensional abelian
varieties, i.e. Jacobians of hyperelliptic curves.
It can also be used to compute theta constants at arbitrary
precision.")
    (license license:gpl3+)
    (home-page "https://www.multiprecision.org/cmh/home.html")))

(define-public giac
  (package
    (name "giac")
    (version "2.0.0-21")
    (source
     (origin
       (method url-fetch)
       ;; "~parisse/giac" is not used because the maintainer regularly
       ;; overwrites the release tarball there, introducing a checksum
       ;; mismatch every time.  See
       ;; <https://www-fourier.ujf-grenoble.fr/~parisse/debian/dists/stable/main/source/README>
       (uri (string-append
              "https://www-fourier.ujf-grenoble.fr/~parisse/debian/dists/"
              "stable/main/source/giac_" version ".tar.gz"))
       (sha256
        (base32 "1j6bip76hhqvycapf7xy26y0b8g5zzx4gwkfsr7bf6m2h71a2zry"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:modules '((ice-9 ftw)
                  (guix build utils)
                  (guix build gnu-build-system))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-bin-cp
            ;; Some Makefiles contain hard-coded "/bin/cp".
            (lambda _
              (substitute* (cons "micropython-1.12/xcas/Makefile"
                                 (find-files "doc" "^Makefile"))
                (("/bin/cp") (which "cp")))))
          (replace 'bootstrap
             (lambda _
               ;; XXX: Regenerate "src/mkjs" to avoid a build error because
               ;; the default file is bogus in a Guix environment.
               (delete-file "src/mkjs")
               (invoke "autoreconf" "-vfi")))
          (add-after 'install 'fix-doc
            (lambda _
              ;; Most French documentation has a non-commercial license, so we
              ;; need to remove it.
              (with-directory-excursion
                  (string-append #$output "/share/giac/doc/fr")
                (for-each delete-file-recursively
                          '("cascas" "casexo" "casgeo" "casrouge" "cassim"
                            "castor")))
              ;; Remove duplicate documentation in "%out/share/doc/giac/",
              ;; where Xcas does not expect to find it.
              (delete-file-recursively
               (string-append #$output "/share/doc/giac"))))
          (add-after 'install 'remove-unnecessary-executable
            (lambda _
              (delete-file (string-append #$output "/bin/xcasnew")))))))
    (inputs
     ;; TODO: Unbundle "libmicropython.a".
     (list ao
           fltk
           glpk
           gmp
           gsl
           libjpeg-turbo
           libpng
           libsamplerate
           libx11
           libxft
           libxinerama
           libxt
           mesa
           mpfi
           mpfr
           (list nauty "lib")
           ntl
           openblas
           pari-gp
           perl
           tcsh))
    (native-inputs
     (list autoconf
           automake
           bison
           flex
           hevea
           libtool
           python-wrapper
           readline
           (texlive-local-tree)))
    (home-page "https://www-fourier.ujf-grenoble.fr/~parisse/giac.html")
    (synopsis "Computer algebra system")
    (description
     "Giac/Xcas is a computer algebra system.  It has a compatibility mode for
maple, mupad and the TI89.  It is available as a standalone program (graphic
or text interfaces) or as a C++ library.")
    (license license:gpl3+)))

(define-public flint
  (package
   (name "flint")
   (version "3.6.0")
   (source
    (origin
      (method url-fetch)
      (uri (string-append "https://flintlib.org/download/flint-"
                          version ".tar.gz"))
      (sha256
       (base32 "0sy3nk4zspgbjnr9982p5s1mcis3k102rm6jr2hs9vpmj9vjqpmr"))))
   (build-system gnu-build-system)
   (propagated-inputs
    (list gmp mpfr)) ; header files included by flint.h or mpfr_mat.h
   (arguments
      ;; Prevent build machine specifics from ending up in the binary.
    '(#:configure-flags '("--disable-assembly")))
   (synopsis "Fast library for number theory")
   (description
    "FLINT is a C library for number theory.  It supports arithmetic
with numbers, polynomials, power series and matrices over many base
rings, including multiprecision integers and rationals, integers
modulo n, p-adic numbers, finite fields (prime and non-prime order)
and real and complex numbers (via the Arb extension library).

Operations that can be performed include conversions, arithmetic,
GCDs, factoring, solving linear systems, and evaluating special
functions.  In addition, FLINT provides various low-level routines for
fast arithmetic.")
   (license license:lgpl3+)
   (home-page "https://flintlib.org/")
   (properties
    '((release-monitoring-url . "http://flintlib.org/downloads.html")))))

(define-public python-flint
  (package
    (name "python-flint")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fredrik-johansson/python-flint")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i1lp7ir8r0jykbakirfkz1za0285806lbc7r6rsygydv22021vs"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 905 passed
      #:test-flags #~(list "--pyargs" "flint")))
    (native-inputs
     (list pkg-config
           python-meson
           python-pytest))
    (inputs
     (list gmp
           flint))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://fredrikj.net/python-flint/")
    (synopsis "Python module wrapping ARB and FLINT")
    (description
     "Python-flint is a Python extension module wrapping FLINT
(Fast Library for Number Theory) and Arb (arbitrary-precision ball
arithmetic).  It supports integers, rationals, modular integers, real and
complex ball arithmetic, polynomials and matrices over all these types and
other mathematical functions.")
    (license license:expat)))

(define-public ntl
  (package
   (name "ntl")
   (version "11.5.1")
   (source (origin
            (method url-fetch)
            (uri (string-append "https://shoup.net/ntl/ntl-"
                                version ".tar.gz"))
            (sha256
             (base32
              "12ka3hym4skg63mp8vgkin79svbpdk2m6i41yvmcdjq62g1hc391"))
            (modules '((guix build utils)))
            (snippet
             '(begin
                (delete-file-recursively "src/libtool-origin")))))
   (build-system gnu-build-system)
   (native-inputs
    (list libtool perl)) ; for configuration
   (inputs
    (list gmp gf2x))
   (arguments
    `(#:phases
      (modify-phases %standard-phases
        (replace 'configure
         (lambda* (#:key inputs outputs #:allow-other-keys)
           (chdir "src")
           (invoke "./configure"
                    (string-append "PREFIX=" (assoc-ref outputs "out"))
                    (string-append "LIBTOOL=" (assoc-ref inputs "libtool") "/bin/libtool")
                    ;; set the library prefixes explicitly so that they get
                    ;; embedded in the .la file
                    (string-append "GMP_PREFIX=" (assoc-ref inputs "gmp"))
                    (string-append "GF2X_PREFIX=" (assoc-ref inputs "gf2x"))
                    ;; Do not build especially for the build machine.
                    "NATIVE=off"
                    "NTL_GF2X_LIB=on"
                    "SHARED=on"))))))
   (synopsis "C++ library for number theory")
   (description
    "NTL is a C++ library providing data structures and algorithms
for manipulating signed, arbitrary length integers, and for vectors,
matrices, and polynomials over the integers and over finite fields.")
   (license license:lgpl2.1+) ; Linking with gf2x makes the distributed
                              ; binary de facto gpl3+.
   (home-page "https://shoup.net/ntl/")))

(define-public python-pyfftw
  (package
    (name "python-pyfftw")
    (version "0.15.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pyFFTW/pyFFTW")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xlp9l1nmfrd1zkil7ddbm3arjbp1jdgbv22nkqhrisf11nxj7v8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 597 passed, 916 skipped, 2 deselected, 1 warning
      #:test-flags
      ;; Depends on SciPy.
      #~(list "--ignore=tests/test_pyfftw_scipy_interface.py"
              ;; Assertions are not equal.
              (string-append "--deselect=tests/test_pyfftw_partial.py"
                             "::FFTWPartialTest::test_conversion")
              "--deselect=tests/test_pyfftw_version.py::test_fftw_cc")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "pyfftw"))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (inputs (list fftwf))
    (propagated-inputs (list python-numpy))
    (home-page "http://pyfftw.readthedocs.io/en/latest/")
    (synopsis "Pythonic Python wrapper around FFTW")
    (description
     "This package provides a pythonic wrapper around FFTW, the FFT library,
presenting a unified interface for all the supported transforms.")
    (license (list
              ;; All the code in pyfftw (except for fftw3.h) is released under
              ;; the 3-clause BSD license.
              license:bsd-3
              ;; fftw3.h is released under the 2-clause BSD license.
              license:bsd-2
              ;; If you intend to use the GPLed FFTW3 library, your code must
              ;; also be GPL licensed. If you do not wish to comply with the
              ;; terms of the GPL, you have to buy a FFTW3 license from the
              ;; copyright holder MIT, see
              ;; http://www.fftw.org/doc/License-and-Copyright.html for more
              ;; information.
              license:gpl2+))))

(define-public singular
  (package
   (name "singular")
   (version "4.4.1p5")
   (source
    (origin
      (method url-fetch)
      (uri
       (string-append "https://www.singular.uni-kl.de/ftp/pub/Math/"
                      "Singular/SOURCES/"
                      (string-join
                       (string-split
                        (let ((index (string-index version #\p)))
                          (if index (string-take version index)
                                    version))
                        #\.) "-")
                      "/singular-" version ".tar.gz"))
            (sha256
              (base32
               "1pwygpmhf4sddf1v5x5fr1kbbkb29wlfd5yyj7lryvhbs45s9rdw"))))
   (build-system gnu-build-system)
   (arguments
    (list
     #:configure-flags #~(list (string-append "--with-ntl="
                                              #$(this-package-input "ntl")))))
   (native-inputs
    (list doxygen graphviz perl))
   (inputs
    (list cddlib
          gmp
          flint
          mpfr
          ntl
          readline))
   (synopsis "Computer algebra system for polynomial computations")
   (description
    "Singular is a computer algebra system for polynomial computations,
with special emphasis on commutative and non-commutative algebra, algebraic
geometry and singularity theory.")
   ;; Singular itself is dual licensed gpl2 or gpl3, but some of the
   ;; libraries with which it links are licensed under lgpl3+, so the
   ;; combined work becomes gpl3. See COPYING in the source code.
   (license license:gpl3)
   (home-page "https://www.singular.uni-kl.de/index.html")))

(define-public python-pysingular
  (package
    (name "python-pysingular")
    (version "0.9.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "PySingular" version))
       (sha256
        (base32 "037n3s1l08g75k22saki6813wi3ciiq45zxca11izilgagbx20ya"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; there are no tests
    (native-inputs (list python-setuptools))
    ;; XXX: GMP failed to be loaded from Singular.  Pass it here for now.
    (inputs (list gmp singular))
    (home-page "https://github.com/sebasguts/PySingular")
    (synopsis "Simple interface to Singular")
    (description "This package provides a simple Python interface to the
Singular computer algebra system.")
    (license license:gpl2+)))

(define-public gmp-ecm
  (package
    (name "gmp-ecm")
    (version "7.0.5")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.inria.fr/zimmerma/ecm")
                    (commit (string-append "git-" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "013sfsd5kyh7phhf4namcdndpcp2jnibzxf10f4g89qabr8av63m"))))
    (build-system gnu-build-system)
    (inputs
     (list gmp))
    (arguments
     (list
      #:configure-flags #~(list "--enable-shared"
                                ;; Disable specific assembly routines, which
                                ;; depend on the subarchitecture of the build
                                ;; machine, and use gmp instead.
                                "--disable-asm-redc")
      #:phases #~(modify-phases %standard-phases
                   (add-after 'unpack 'patch-paths
                     (lambda _
                       (substitute* "test.ecm"
                         (("/bin/rm") (which "rm"))))))))
    (native-inputs (list autoconf automake libtool))
    (synopsis "Integer factorization library using the elliptic curve method")
    (description
     "GMP-ECM factors integers using the elliptic curve method (ECM) as well
as the P-1 and P+1 algorithms.  It provides a library and a stand-alone
binary.")
    (home-page "https://gitlab.inria.fr/zimmerma/ecm")
    ;; Most files are under lgpl3+, but some are under gpl3+ or gpl2+, so the
    ;; combined work is under gpl3+.
    (license license:gpl3+)))

(define-public bc
  (package
    (name "bc")
    (version "1.08.2")
    (source (origin
             (method url-fetch)
             (uri (string-append "mirror://gnu/bc/bc-" version ".tar.gz"))
             (sha256
              (base32
               "11jzg23ks39k58bnb5y55wxqqz6h534ys5900hz6axcp8bn0yixf"))))
    (build-system gnu-build-system)
    (native-inputs
     (list automake autoconf ed flex readline texinfo))
    (inputs
     (list readline ncurses))
    (arguments
     '(#:configure-flags
       (list "--with-readline")
       #:phases
       (modify-phases %standard-phases
         (replace 'bootstrap
           (lambda _
             (invoke "autoreconf" "-vif"))))))
    (home-page "https://www.gnu.org/software/bc/")
    (synopsis "Arbitrary precision numeric processing language")
    (description
     "bc is an arbitrary precision numeric processing language.  It includes
an interactive environment for evaluating mathematical statements.  Its
syntax is similar to that of C, so basic usage is familiar.  It also includes
\"dc\", a reverse-polish calculator.")
    (license license:gpl3+)))

(define-public gavinhoward-bc
  (package
    (name "gavinhoward-bc")
    (version "7.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gavinhoward/bc")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1n2cz4jxy05n04a70szx50l8czyncf8hx8lgpd4vvk6lgk82913c"))
       (patches
        (search-patches "gavinhoward-bc-7.1.0-fix-memleak.patch"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:test-target "test"
      #:configure-flags
      #~(list
         ;; INFO: These tests require GNU bc.
         "--disable-generated-tests")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'configure 'set-environment-variables
            (lambda _
              (setenv "CC" #$(cc-for-target))))
          (replace 'configure
            ;; INFO: Most certainly the custom-made configure.sh script
            ;; silently breaks when called with unrecognized arguments.
            (lambda* (#:key configure-flags #:allow-other-keys)
              (apply invoke "./configure.sh"
                     (string-append "--prefix=" #$output)
                     configure-flags))))))
    (home-page "https://github.com/gavinhoward/bc")
    (synopsis "Alternative POSIX-compliant implementation of bc")
    (description
     "This package provides an alternative implementation of bc calculator.")
    (license
     (list license:bsd-2
           ;; src/rand.c, include/rand.h, scripts/safe-install.sh
           license:expat
           ;; scripts/ministat.c; Beer-ware
           (license:non-copyleft "file://LICENSE.md"
                                 "See LICENSE.md for details.")))))

;; The original kiss-fft does not have a complete build system and does not
;; build any shared libraries.  This is a fork used by Extempore.
(define-public kiss-fft-for-extempore
  (package
    (name "kiss-fft-for-extempore")
    (version "1.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/extemporelang/kiss_fft")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0jasbmqy4wkqrqx3w64s1dfmj34875xmsl72mb26aa4hpyn14bi2"))))
    (build-system cmake-build-system)
    (arguments `(#:tests? #f)) ; no tests included
    ;; Extempore refuses to build on architectures other than x86_64
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/extemporelang/kiss_fft")
    (synopsis "Mixed-radix Fast Fourier Transform")
    (description
     "Kiss FFT attempts to be a reasonably efficient, moderately useful FFT
that can use fixed or floating data types and can easily be incorporated into
a C program.")
    (license license:bsd-3)))

(define-public kissfft
  (package
    (name "kissfft")
    (version "131.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mborgerding/kissfft")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256 "1yfws5bn4kh62yk6hdyp9h9775l6iz7wsfisbn58jap6b56s8j5s")))
    (build-system cmake-build-system)
    (native-inputs
     (list googletest
           pkg-config
           python-numpy
           python-wrapper))
    (inputs
     (list fftw
           libpng))
    (home-page "https://github.com/mborgerding/kissfft")
    (synopsis "Simple @acronym{FFT, Fast Fourier Transform} library")
    (description
     "Kiss FFT is a mixed-radix Fast Fourier Transform based up on the
principle, 'Keep It Simple, Stupid.'")
    (license license:bsd-3)))

(define-public kissfft-for-tflite-micro
  (package
    (inherit kissfft)
    (name "kissfft-for-tflite-micro")
    (version "130")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mborgerding/kissfft")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        "137h3pkn6jmc3pcgnqsq481f6jjblx7ygw9gyipgcdysmnhrwiv2")
       (patches (search-patches "kissfft-tflite-micro.patch"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'build)
          (replace 'install
            (lambda _
              (for-each (lambda (f)
                          (install-file f
                                        (string-append #$output "/include")))
                        '("kiss_fft.h" "kissfft.hh"))
              (for-each (lambda (f)
                          (install-file f
                                        (string-append #$output
                                                       "/include/tools")))
                        (find-files "tools"))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "make" "CC=gcc" "testall")))))))
    (native-inputs (list procps))
    (inputs (list fftw))))

(define-public clac
  (package
    (name "clac")
    (version "0.3.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/soveran/clac")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        "0crpm5rxxipiz6kqs5ip900d77vvnslyjn5f6nj0lrc86bkbgi8d")))
    (build-system gnu-build-system)
    (arguments
     (list
      #:test-target "test"
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-before 'build 'set-env
            (lambda _
              (setenv "CC" "gcc")
              (setenv "PREFIX" #$output))))))
    (home-page "https://github.com/soveran/clac")
    (synopsis "Command-line, stack-based calculator with postfix notation")
    (description
     "Clac is a command line, stack-based calculator with postfix notation
that displays the stack contents at all times.  As you type, the stack
changes are reflected immediately.")
    ;; Bundles two dependencies, both also BSD-2. SDS is not yet packaged.
    ;; linenoise is packaged, but the package doesn't provide shared
    ;; object files so we have to build it anyway.
    (license license:bsd-2)))

(define-public fftw
  (package
    (name "fftw")
    (version "3.3.10")
    (source (origin
             (method url-fetch)
             (uri (string-append "ftp://ftp.fftw.org/pub/fftw/fftw-"
                                 version".tar.gz"))
             (sha256
              (base32
               "0rv4w90b65b2kvjpj8g9bdkl4xqc42q20f5bzpxdrkajk1a35jan"))))
    (build-system gnu-build-system)
    (arguments
     `(#:configure-flags
       '("--enable-shared" "--enable-openmp" "--enable-threads"
         ,@(let ((system (or (%current-target-system) (%current-system))))
             ;; Enable SIMD extensions for codelets.  See details at:
             ;; <http://fftw.org/fftw3_doc/Installation-on-Unix.html>.
             (cond
              ((string-prefix? "x86_64" system)
               '("--enable-sse2" "--enable-avx" "--enable-avx2"
                 "--enable-avx512" "--enable-avx-128-fma"))
              ((string-prefix? "i686" system)
               '("--enable-sse2"))
              ((string-prefix? "aarch64" system)
               ;; Note that fftw supports NEON on 32-bit ARM only when
               ;; compiled for single-precision.
               '("--enable-neon"))
              (else
               '())))
         ;; By default '-mtune=native' is used.  However, that may cause the
         ;; use of ISA extensions (e.g. AVX) that are not necessarily
         ;; available on the user's machine when that package is built on a
         ;; different machine.
         "ax_cv_c_flags__mtune_native=no")))
    (native-inputs (list perl))
    (home-page "https://fftw.org")
    (synopsis "Computing the discrete Fourier transform")
    (description
     "FFTW is a C subroutine library for computing the discrete Fourier
transform (DFT) in one or more dimensions, of arbitrary input size, and of
both real and complex data (as well as of even/odd data---i.e. the discrete
cosine/ sine transforms or DCT/DST).")
    (license license:gpl2+)))

(define-public fftw-cmake
  (package/inherit fftw
    ;; Cmake compiling is experimental since 2017, and it is not clear if this
    ;; build has the same target-specific optimizations as the fftw gnu build.
    ;; See: https://fftw.org/release-notes.html
    (name "fftw-cmake")
    (build-system cmake-build-system)
    (arguments '(#:tests? #f))
    (description (string-append (package-description fftw)
                  "  This CMake build offers the file
FFTW3LibraryDepends.cmake required by some dependent packages, absent in the
gnu build version."))))

(define-public fftwf
  (package/inherit fftw
    (name "fftwf")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:configure-flags fftw-configure-flags)
        `(cons* "--enable-single"
                ,@(if (string-prefix? "arm" (or (%current-target-system)
                                                (%current-system)))
                      ;; fftw supports NEON on 32-bit ARM only when compiled
                      ;; for single-precision, so add it here.
                      '("--enable-neon")
                      '())
                ,fftw-configure-flags))))
    (description
     (string-append (package-description fftw)
                    "  Single-precision version."))))

(define-public fftw-openmpi
  (package/inherit fftw
    (name "fftw-openmpi")
    (inputs
     `(("openmpi" ,openmpi)
       ,@(package-inputs fftw)))
    (arguments
     (substitute-keyword-arguments arguments
       ((#:configure-flags cf)
        `(cons "--enable-mpi" ,cf))
       ((#:phases phases '%standard-phases)
        `(modify-phases ,phases
           (add-before 'check 'mpi-setup
             ,%openmpi-setup)))))
    (description
     (string-append (package-description fftw)
                    "  With OpenMPI parallelism support."))))

(define-public python-pyflct
  (package
    (name "python-pyflct")
    (version "0.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyflct" version))
       (sha256
        (base32 "1xv4h1a4f8y3ww97g2vc7fg2scfi142vwjz556nx0r1nnpgggj41"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 6 passed
      #:test-flags
      #~(list "--pyargs" "pyflct")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "pyflct"))))))
    (native-inputs
     (list python-cython
           python-extension-helpers
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list fftw))
    (propagated-inputs
     (list python-numpy
           python-packaging))
    (home-page "https://docs.sunpy.org/projects/pyflct/")
    (synopsis "Python wrapper for Fourier Local Correlation Tracking")
    (description
     "This package provides a Python wrapper for Fourier Local Correlation Tracking.")
    (license license:lgpl2.1)))

(define-public java-la4j
  (package
    (name "java-la4j")
    (version "0.6.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/vkostyukov/la4j")
                    (commit version)))
              (file-name (string-append name "-" version "-checkout"))
              (sha256
               (base32
                "1qir8dr978cfvz9k12m2kbdwpyf6cqdf1d0ilb7lnkhbgq5i53w3"))))
    (build-system ant-build-system)
    (arguments
     `(#:jar-name "la4j.jar"
       #:jdk ,icedtea-8
       #:test-exclude (list "**/Abstract*.java"
                            "**/MatrixTest.java"
                            "**/DenseMatrixTest.java"
                            "**/SparseMatrixTest.java"
                            "**/VectorTest.java"
                            "**/SparseVectorTest.java"
                            "**/DenseVectorTest.java")))
    (native-inputs
     (list java-junit java-hamcrest-core))
    (home-page "http://la4j.org/")
    (synopsis "Java library that provides Linear Algebra primitives and algorithms")
    (description "The la4j library is a Java library that provides Linear
Algebra primitives (matrices and vectors) and algorithms.  The key features of
the la4j library are:

@itemize
@item No dependencies and tiny size
@item Fluent object-oriented/functional API
@item Sparse (CRS, CCS) and dense (1D/2D arrays) matrices
@item Linear systems solving (Gaussian, Jacobi, Zeidel, Square Root, Sweep and other)
@item Matrices decomposition (Eigenvalues/Eigenvectors, SVD, QR, LU, Cholesky and other)
@item MatrixMarket/CSV IO formats support for matrices and vectors
@end itemize\n")
    (license license:asl2.0)))

(define-public java-jlargearrays
  (package
    (name "java-jlargearrays")
    (version "1.6")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://repo1.maven.org/maven2/"
                                  "pl/edu/icm/JLargeArrays/"
                                  version "/JLargeArrays-" version
                                  "-sources.jar"))
              (file-name (string-append name "-" version ".jar"))
              (sha256
               (base32
                "0v05iphpxbjnd7f4jf1rlqq3m8hslhcm0imdbsgxr20pi3xkaf2a"))))
    (build-system ant-build-system)
    (arguments
     `(#:jar-name "jlargearrays.jar"
       #:tests? #f ; tests are not included in the release archive
       #:jdk ,icedtea-8))
    (propagated-inputs
     (list java-commons-math3))
    (home-page "https://gitlab.com/ICM-VisLab/JLargeArrays")
    (synopsis "Library of one-dimensional arrays that can store up to 263 elements")
    (description "JLargeArrays is a Java library of one-dimensional arrays
that can store up to 263 elements.")
    (license license:bsd-2)))

(define-public java-jtransforms
  (package
    (name "java-jtransforms")
    (version "3.1")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://repo1.maven.org/maven2/"
                                  "com/github/wendykierp/JTransforms/"
                                  version "/JTransforms-" version "-sources.jar"))
              (sha256
               (base32
                "1haw5m8shv5srgcpwkl853dz8bv6h90bzlhcps6mdpb4cixjirsg"))))
    (build-system ant-build-system)
    (arguments
     `(#:jar-name "jtransforms.jar"
       #:tests? #f ; tests are not included in the release archive
       #:jdk ,icedtea-8))
    (propagated-inputs
     (list java-commons-math3 java-jlargearrays))
    (home-page "https://github.com/wendykierp/JTransforms")
    (synopsis "Multithreaded FFT library written in pure Java")
    (description "JTransforms is a multithreaded FFT library written in pure
Java.  Currently, four types of transforms are available: @dfn{Discrete
Fourier Transform} (DFT), @dfn{Discrete Cosine Transform} (DCT), @dfn{Discrete
Sine Transform} (DST) and @dfn{Discrete Hartley Transform} (DHT).")
    (license license:bsd-2)))

(define-public lmfit
  (package
    (name "lmfit")
    (version "8.2.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://jugit.fz-juelich.de/mlz/lmfit.git")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "00bch77a6qgnw6vzsjn2a42n8n683ih3xm0wpr454jxa15hw78vf"))))
    (build-system cmake-build-system)
    (native-inputs
     (list perl))                   ; for pod2man
    (home-page "https://jugit.fz-juelich.de/mlz/lmfit")
    (synopsis "Levenberg-Marquardt minimization and least-squares fitting")
    (description "lmfit is a C library for Levenberg-Marquardt least-squares
minimization and curve fitting.  It is mature code, based on decades-old
algorithms from the FORTRAN library MINPACK.")
    (license license:bsd-2)))

(define-public symengine
  (package
    (name "symengine")
    (version "0.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/symengine/symengine")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0v3p2kzva05wgcpbx242djhfdj594i6zzq0dspj308ci7nlcw97q"))))
    (build-system cmake-build-system)
    (arguments
     '(#:configure-flags
       ;; These are the suggested build options in the README.
       '("-DCMAKE_BUILD_TYPE=Release"
         "-DWITH_GMP=on"
         "-DWITH_MPFR=on"
         "-DWITH_MPC=on"
         "-DINTEGER_CLASS=flint"
         "-DWITH_SYMENGINE_THREAD_SAFE=on"
         "-DBUILD_SHARED_LIBS=on")))    ;also build libsymengine
    (inputs
     (list flint gmp mpc mpfr))
    (home-page "https://github.com/symengine/symengine")
    (synopsis "Fast symbolic manipulation library")
    (description
     "SymEngine is a standalone fast C++ symbolic manipulation library.
Optional thin wrappers allow usage of the library from other languages.")
    (license (list license:expat        ;SymEngine
                   license:bsd-3))))    ;3rd party code

(define-public python-symengine
  (package
    (name "python-symengine")
    (version "0.14.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "symengine" version))
       (sha256
        (base32 "1w7hwavbxgikljy9m3p89k3x2zdhv81h9bh330aw4wb3qm74p7jf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--pyargs" "symengine")))
    (native-inputs
     (list cmake-minimal
           python-cython
           python-pytest
           python-setuptools))
    (inputs
     (list symengine))
    (home-page "https://github.com/symengine/symengine.py")
    (synopsis "Python library providing wrappers to SymEngine")
    (description
     "This library provides a Python wrapper to SymEngine, a fast C++ symbolic
manipulation library.")
    (license license:expat)))

(define-public ginac
  (package
    (name "ginac")
    (version "1.8.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://www.ginac.de/ginac-"
                           version ".tar.bz2"))
       (sha256
        (base32 "1az1ypfcny4jdz0mic1kywwa9nynr547cl5s7zpn2w0qdfymssgi"))))
    (build-system gnu-build-system)
    (arguments
     `(#:configure-flags (list "--disable-static")))
    (native-inputs
     `(("bison" ,bison)
       ("flex" ,flex)
       ("pkg-config" ,pkg-config)
       ("python" ,python-wrapper))) ; Python is required
    (inputs
     (list cln readline))
    (home-page "https://www.ginac.de/")
    (synopsis "Library for symbolic computation")
    (description "GiNaC is a C++ library for symbolic computation.  Contrary
to other CAS it does not try to provide extensive algebraic capabilities and a
simple programming language but instead accepts a given language (C++) and
extends it by a set of algebraic capabilities.")
    (license license:gpl2+)))

(define-public normaliz
  (package
    (name "normaliz")
    (version "3.11.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/normaliz/Normaliz")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1i4qkc9103m4v33jhaicz45wqvilvck4z6pymqyyx7zdca1am6zs"))))
    (build-system gnu-build-system)
    (native-inputs (list autoconf automake libtool pkg-config))
    ;; Flint is optional. TODO: Try to build with nauty and cocoalib support.
    ;; The configure script fails to find nauty.h.
    (inputs (list flint gmp))
    (home-page "https://www.normaliz.uni-osnabrueck.de/")
    (synopsis "Tool for discrete convex geometry")
    (description "Normaliz is a tool for computations in affine monoids,
vector configurations, rational polyhedra and rational cones.  Normaliz now
computes rational and algebraic polyhedra, i.e., polyhedra defined over real
algebraic extensions of QQ.")
    (license license:gpl3+)))

(define-public python-pynormaliz
  (package
    (name "python-pynormaliz")
    (version "2.24")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pynormaliz" version))
       (sha256
        (base32 "1749z0wn57qpnqac53jrgpy6d0qy0klhy5zhp0n4gi2p9krcv48y"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ; tests need normaliz to be built with nauty support
      #:phases #~(modify-phases %standard-phases
                   (replace 'check
                     (lambda* (#:key tests? #:allow-other-keys)
                       (if tests?
                           (invoke "python" "tests/runtests.py")))))))
    (native-inputs (list python-setuptools))
    (inputs (list flint gmp normaliz))
    (home-page "https://github.com/Normaliz/PyNormaliz")
    (synopsis "Python interface to Normaliz")
    (description
     "PyNormaliz provides an interface to Normaliz via libNormaliz.  It offers
the complete functionality of Normaliz, and can be used interactively from
Python.")
    (license license:gpl2+)))

(define-public eigen
  (package
    (name "eigen")
    (version "3.4.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.com/libeigen/eigen.git")
                    (commit version)))
              (sha256
               (base32
                "0k1c4qnymwwvm68rv6s0cyk08xbw65ixvwqccsh36c2axcqk3znp"))
              (file-name (git-file-name name version))
              (patches (search-patches "eigen-fix-strict-aliasing-bug.patch"))
              (modules '((guix build utils)))
              (snippet
               ;; There are 3 test failures in the "unsupported" directory,
               ;; but maintainers say it's a known issue and it's unsupported
               ;; anyway, so just skip them.
               '(begin
                  (substitute* "unsupported/CMakeLists.txt"
                    (("add_subdirectory\\(test.*")
                     "# Do not build the tests for unsupported features.\n"))
                  #t))))
    (build-system cmake-build-system)
    (arguments
     `(;; Turn off debugging symbols to save space.
       #:build-type "Release"

       #:modules ((ice-9 match)
                  (guix build utils)
                  (guix build cmake-build-system))

       #:phases
       (modify-phases %standard-phases
                  (add-after 'unpack 'disable-some-tests
                    ;; Not all platforms are well supported by the test suite.
                    (lambda _
                      ,@(match (%current-system)
                          ("i686-linux"
                           `((substitute* "test/CMakeLists.txt"
                               ((".*packetmath.*") ""))))
                          ("aarch64-linux"
                           `((substitute* "test/CMakeLists.txt"
                               ((".*array_cwise.*") "")
                               ((".*vectorization_logic.*") ""))))
                          ("armhf-linux"
                           `((substitute* "test/CMakeLists.txt"
                               ((".*geo_quaternion.*") "")
                               ((".*jacobisvd.*") "")
                               ((".*packetmath.*") "")
                               ((".*prec_inverse.*") "")
                               ((".*qr_colpivoting.*") "")
                               ((".*vectorization_logic.*") ""))))
                          ("riscv64-linux"
                           `((substitute* "test/CMakeLists.txt"
                               ((".*array_cwise.*") "")
                               ((".*geo_quaternion.*") ""))))
                          (_
                            '((display "No tests to disable on this architecture.\n"))))))
                  (replace 'check
                    (lambda* (#:key tests? #:allow-other-keys)
                      (let* ((cores  (parallel-job-count))
                             (dash-j (format #f "-j~a" cores)))
                        (when tests?
                          (setenv "EIGEN_SEED" "1") ;for reproducibility
                          ;; First build the tests, in parallel.  See
                          ;; <http://eigen.tuxfamily.org/index.php?title=Tests>.
                          (invoke "make" "buildtests" dash-j)

                          ;; Then run 'CTest' with -V so we get more
                          ;; details upon failure.
                          (invoke "ctest" "-V" dash-j))))))))
    (home-page "https://eigen.tuxfamily.org/index.php?title=Main_Page")
    (synopsis "C++ template library for linear algebra")
    (description
     "Eigen is a C++ template library for linear algebra: matrices, vectors,
numerical solvers, and related algorithms.  It provides an elegant API based
on \"expression templates\".  It is versatile: it supports all matrix sizes,
all standard numeric types, various matrix decompositions and geometry
features, and more.")

    ;; Most of the code is MPLv2, with a few files under LGPLv2.1+ or BSD-3.
    ;; See 'COPYING.README' for details.
    (license license:mpl2.0)))

(define-public eigen-benchmarks
  (package
    (inherit eigen)
    (name "eigen-benchmarks")
    (arguments
     '(#:tests? #f ; no tests
       #:phases (modify-phases %standard-phases
                  (delete 'configure)
                  (replace 'build
                    (lambda* (#:key outputs #:allow-other-keys)
                      (let* ((out (assoc-ref outputs "out"))
                             (bin (string-append out "/bin")))
                        (define (compile file)
                          (format #t "compiling '~a'...~%" file)
                          (let ((target
                                 (string-append bin "/"
                                                (basename file ".cpp"))))
                            (invoke "c++" "-o" target file
                                    "-I" ".." "-O2" "-g"
                                    "-lopenblas" "-Wl,--as-needed")))

                        (mkdir-p bin)
                        (with-directory-excursion "bench"
                          ;; There are more benchmarks, of varying quality.
                          ;; Here we pick some that appear to be useful.
                          (for-each compile
                                    '("benchBlasGemm.cpp"
                                      "benchCholesky.cpp"
                                      ;;"benchEigenSolver.cpp"
                                      "benchFFT.cpp"
                                      "benchmark-blocking-sizes.cpp"))))))
                  (delete 'install))))
    (inputs (list boost openblas))

    ;; Mark as tunable to take advantage of SIMD code in Eigen.
    (properties '((tunable? . #t)))

    (synopsis "Micro-benchmarks of the Eigen linear algebra library")))

(define-public eigen-for-onnxruntime
  (let ((commit "1d8b82b0740839c0de7f1242a3585e3390ff5f33")
        (revision "0"))
    (hidden-package
      (package
        (inherit eigen)
        (name "eigen-for-onnxruntime")
        (version (git-version "3.4.0" revision commit))
        (source
         (origin
           (method git-fetch)
           (uri (git-reference
                  (url "https://gitlab.com/libeigen/eigen")
                  (commit commit)))
           (file-name (git-file-name name version))
           (sha256
            (base32 "0pxh81jjnz97ndwaanla6zch1128bfdrf2kgqxgxyjvqbdg1vqwi"))))
        ;; XXX: Some tests fail, but onnxruntime will move on to the next
        ;; release soon enough.
        (arguments
         (substitute-keyword-arguments arguments
           ((#:tests? tests? #t)
            #f)))))))

;; XXX: python-ml-dtypes uses this commit specifically since at least version
;; 0.2.0.  It's not compiling with another eigen, so build this one for now.
(define-public eigen-for-python-ml-dtypes
  (let ((commit "7bf2968fed5f246c0589e1111004cb420fcd7c71")
        (revision "0"))
    (hidden-package
     (package
       (inherit eigen)
       (name "eigen-for-python-ml-dtypes")
       (version (git-version "3.4.0" revision commit))
       (source
        (origin
          (inherit (package-source eigen))
          (method git-fetch)
          (uri (git-reference
                 (url "https://gitlab.com/libeigen/eigen")
                 (commit commit)))
          (file-name (git-file-name name version))
          (sha256
           (base32 "0yq69h7pasbzq5r83d974xi031r0z2y2x0my1rz5crky54i1j0r7"))
          (patches '())))
       ;; XXX: Tests stable_norm_5 and stable_norm_6 are failing due to
       ;; EIGEN_STATIC_ASSERT_VECTOR_SPECIFIC_SIZE.
       (arguments
        (substitute-keyword-arguments arguments
          ((#:tests? flag #f) #false)))))))

(define-public xtensor
  (package
    (name "xtensor")
    (version "0.25.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/xtensor-stack/xtensor")
             (commit version)))
       (sha256
        (base32 "0ziqybfm0fh6kr8qwxqacr04m9gm0njbn520izm6rsh9hysxsmw5"))
       (file-name (git-file-name name version))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags #~(list "-DBUILD_TESTS=ON")))
    (native-inputs
     (list doctest
           googletest
           nlohmann-json
           xtl))
    (home-page "https://xtensor.readthedocs.io/en/latest/")
    (synopsis "C++ tensors with broadcasting and lazy computing")
    (description "xtensor is a C++ library meant for numerical analysis with
multi-dimensional array expressions.

xtensor provides:
@itemize
@item an extensible expression system enabling lazy broadcasting.
@item an API following the idioms of the C++ standard library.
@item tools to manipulate array expressions and build upon xtensor.
@end itemize")
    (license license:bsd-3)))

(define-public xtensor-benchmark
  (package
    (inherit xtensor)
    (name "xtensor-benchmark")
    (arguments
     `(#:configure-flags (list "-DBUILD_BENCHMARK=ON"
                               "-DDOWNLOAD_GBENCHMARK=OFF")
       #:tests? #f
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'remove-march=native
                    (lambda _
                      (substitute* "benchmark/CMakeLists.txt"
                        (("-march=native\"") "\""))))
                  (add-after 'unpack 'link-with-googlebenchmark
                    (lambda _
                      (substitute* "benchmark/CMakeLists.txt"
                        (("find_package\\(benchmark.*" all)
                         (string-append
                          all "\n"
                          "set(GBENCHMARK_LIBRARIES benchmark)\n")))))
                  (replace 'build
                    (lambda _
                      (invoke "make" "benchmark_xtensor" "-j"
                              (number->string (parallel-job-count)))))
                  (replace 'install
                    (lambda* (#:key outputs #:allow-other-keys)
                      ;; Install nothing but the executable.
                      (let ((out (assoc-ref outputs "out")))
                        (install-file "benchmark/benchmark_xtensor"
                                      (string-append out "/bin"))))))))
    (synopsis "Benchmarks of the xtensor library")
    (native-inputs '())
    (inputs
     (modify-inputs (package-native-inputs xtensor)
       (prepend googlebenchmark xsimd)))

    ;; Mark as tunable to take advantage of SIMD code in xsimd/xtensor.
    (properties '((tunable? . #t)))))

(define-public gap
  (package
    (name "gap")
    (version "4.16.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://files.gap-system.org/gap-"
                           (version-major+minor version)
                           "/tar.gz/gap-" version ".tar.gz"))
       (sha256
        (base32 "0sbzbwhyr00xh6bjzhga91d9rchn2jhnxizp9g1dl9n40dpi2zfz"))
       (modules '((guix build utils) (ice-9 ftw) (srfi srfi-1)))
       (snippet
        '(begin
           ;; Delete bundled external libraries.
           (for-each delete-file-recursively
                     '("extern" "hpcgap/extern"))))))
    (build-system gnu-build-system)
    (native-inputs (list (texlive-local-tree
                           (list texlive-enumitem
                                 texlive-etoolbox
                                 texlive-fancyvrb
                                 texlive-helvetic
                                 texlive-rsfs
                                 texlive-times))))
    (inputs
     (list gmp readline zlib
           cddlib ; for the cddinterface package
           curl   ; for the curlinterface package
	   libx11 libxaw libxt ; for the xgap package
           zeromq ; for the zeromqinterface package
     ))
    (arguments
     `(#:configure-flags
       (list (string-append "LDFLAGS=-Wl,-rpath=" %output "/lib"))
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'prepare-package-source
           (lambda _
             (with-directory-excursion "pkg"
               ;; Unpack package tarball, so that shebangs can be modified.
               (with-directory-excursion "caratinterface"
                 (invoke "tar" "xvf" "carat.tgz"))
               ;; Replace paths and adapt configuration.
               (with-directory-excursion "xgap"
                 (substitute* '("Makefile.in" "cnf/Makegap.in")
                   (("/bin/sh")
                    (string-append
                      (assoc-ref %build-inputs "bash") "/bin/bash")))
		 (substitute* "xgap.sh.in"
                   (("\"@gapdir@\"")
                    (string-append %output "/share/gap"))
                   (("^XGAP=.*$")
		    (string-append "XGAP=" %output
                                   "/share/gap/pkg/xgap/bin/$XGAP_PRG\n"))
                   (("^GAP=.*$")
                    (string-append "GAP=" %output "/bin/gap\n"))
                   (("VERBOSE=\"NO\"") "VERBOSE=\"YES\""))))))
         ;; The following phases are executed after 'build, apparently in
         ;; reverse order. So we carry out 'build, then 'build-doc, then
         ;; 'remove-packages, then 'build-packages.
         (add-after 'build 'build-packages
           (lambda _
             (setenv "CONFIG_SHELL" (which "bash"))
             (setenv "CC" "gcc")
             (with-directory-excursion "pkg"
               (invoke "../bin/BuildPackages.sh"))))
         (add-after 'build 'remove-packages
           ;; Delete packages that are known not to build.
           ;; TODO: Investigate.
           (lambda _
             (with-directory-excursion "pkg"
               (for-each delete-file-recursively
                         '("normalizinterface" ; tries to download normaliz even when it is available
                           "semigroups" ; bundled dependency libsemigroups
             )))))
         (add-after 'build 'build-doc
           ;; The documentation is bundled, but we create it from source.
           ;; This needs to be done before 'remove-packages, since
           ;; otherwise this phase fails due to missing cross references.
           ;; Otherwise said, the documentation will include that of
           ;; removed packages. It needs to be done after 'build since
           ;; it requires the gap binary.
           (lambda _
             (setenv "TEXMFVAR" "/tmp") ;required to generate fonts
             (with-directory-excursion "doc"
               (invoke "./make_doc"))))
         (add-after 'install 'install-packages
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (bin (string-append out "/bin"))
                    (share (string-append out "/share/gap"))
                    (xgap-sh (string-append share "/pkg/xgap/xgap.sh"))
                    (xgap (string-append bin "/xgap")))
               (copy-recursively "pkg" (string-append share "/pkg"))
               (chmod xgap-sh #o744)
               (symlink xgap-sh xgap)))))))
    (home-page "https://www.gap-system.org/")
    (synopsis
     "System for computational group theory")
    (description
     "GAP is a system for computational discrete algebra, with particular
emphasis on computational group theory.  It provides a programming language,
a library of thousands of functions implementing algebraic algorithms
written in the GAP language as well as large data libraries of algebraic
objects.")
    ;; gap itself is gpl2+, but some packages have different licenses,
    ;; effectively forcing the combined work to be licensed as gpl3+.
    (license license:gpl3+)))

(define-public spectra
  (package
    (name "spectra")
    (version "1.2.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/yixuan/spectra")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1npf7ki37g3lp0ip3as0ihf49fv62wivfzskzz6nmp6gfk1cxxlm"))))
    (build-system cmake-build-system)
    (arguments
     (list #:configure-flags #~(list "-DBUILD_TESTS=ON")))
    (inputs (list eigen))
    (home-page "https://spectralib.org/")
    (synopsis "C++ library for large scale eigenvalue problems")
    (description "Spectra stands for Sparse Eigenvalue Computation Toolkit as
a Redesigned ARPACK.  It is a C++ library for large scale eigenvalue problems,
built on top of Eigen.  It is implemented as a header-only C++ library and can
be easily embedded in C++ projects that require calculating eigenvalues of
large matrices.")
    (properties `((lint-hidden-cpe-vendors . ("brainstormforce" "wpspectra"))))
    (license license:mpl2.0)))

(define-public gappa
  (package
    (name "gappa")
    (version "1.4.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.inria.fr/gappa/gappa")
                    (commit (string-append name "-" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0vfggzilc0gicrhqypmlx30ccrdkmyg22zzn46988c28xi9rcicj"))))
    (build-system gnu-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'patch-remake-shell
                 (lambda _
                   (substitute* "remake.cpp"
                     (("/bin/sh") (which "sh")))))
               (replace 'build
                 (lambda _ (invoke "./remake" "-s" "-d")))
               (replace 'install
                 (lambda _ (invoke "./remake" "-s" "-d" "install")))
               (replace 'check
                 (lambda* (#:key tests? #:allow-other-keys)
                   (when tests?
                     (invoke "./remake" "check")))))))
    (native-inputs (list autoconf automake bison flex libtool))
    (inputs (list boost gmp mpfr))
    (home-page "https://gitlab.inria.fr/gappa/gappa")
    (synopsis "Proof generator for arithmetic properties")
    (description "Gappa is a tool intended to help verifying and formally
proving properties on numerical programs dealing with floating-point or
fixed-point arithmetic.  It has been used to write robust floating-point
filters for CGAL and it is used to certify elementary functions in CRlibm.
While Gappa is intended to be used directly, it can also act as a backend
prover for the Why3 software verification platform or as an automatic tactic
for the Coq proof assistant.")
    (license (list license:gpl3+ license:cecill)))) ; either/or

(define-public givaro
  (package
    (name "givaro")
    (version "4.2.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/linbox-team/givaro")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1nmfn9g859c9lwyifqbr0mi3xfhpx970janvm4smjvd9mac1cadx"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool))
    (propagated-inputs
     (list gmp)) ; gmp++.h includes gmpxx.h
    (synopsis "Algebraic computations with exact rings and fields")
    (description
     "Givaro is a C++ library implementing the basic arithmetic of various
algebraic objects: prime fields, extension fields, finite fields, finite
rings, polynomials, algebraic numbers, arbitrary precision integers and
rationals (C++ wrappers over gmp), fixed precision integers.  It also
provides data-structures and templated classes for the manipulation of
compound objects, such as vectors, matrices and univariate polynomials.")
    (license license:cecill-b)
    (home-page "https://github.com/linbox-team/givaro")))

(define-public fflas-ffpack
  (package
    (name "fflas-ffpack")
    (version "2.5.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/linbox-team/fflas-ffpack")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1iv8jpiv5k3gcmvnry1jyaw06y8li0gi464ri5a1aa9j6pd5qfqk"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (inputs
     (list openblas))
    (propagated-inputs
     (list givaro)) ; required according to the .pc file
    (arguments
     `(#:configure-flags
       (list (string-append "--with-blas-libs="
                            (assoc-ref %build-inputs "openblas")
                            "/lib/libopenblas.so"))))
    (synopsis "C++ library for linear algebra over finite fields")
    (description
     "FFLAS-FFPACK is a C++ template library for basic linear algebra
operations over a finite field.
FFLAS (Finite Field Linear Algebra Subprograms) provides the implementation
of a subset of routines of the numerical BLAS; it also supports sparse
matrix-vector products.
FFPACK (Finite Field Linear Algebra Package) is inspired by the LAPACK
library to provide functionalities of higher level, using the kernel
of a BLAS.  Additionally, it provides routines specific to exact linear
algebra, such as the row echelon form.")
    (license license:lgpl2.1+)
    (home-page "https://linbox-team.github.io/fflas-ffpack/")))

(define-public linbox
  (package
    (name "linbox")
    (version "1.7.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/linbox-team/linbox")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0la7qffj128rbiy1n2mhs8am3j2wfqhqr0fm9v1vmi9gvcir0i2r"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (propagated-inputs
     (list fflas-ffpack))
    (synopsis "C++ library for linear algebra over exact rings")
    (description
     "LinBox is a C++ template library for exact linear algebra computation
with dense, sparse, and structured matrices over the integers and over
finite fields.")
    (license license:lgpl2.1+)
    (home-page "https://linbox-team.github.io/linbox/")))

(define-public m4ri
  (package
    (name "m4ri")
    (version "20250128")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://bitbucket.org/malb/m4ri")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1nrxylpwjv0b8nqjb93x83il8v6c13l3cwhjp5qxxjsbhwir7032"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (propagated-inputs
     (list zlib))                       ;required by libm4ri.la
    (inputs
     (list libpng))
    (synopsis "Arithmetic of dense matrices over F_2")
    (description "M4RI is a library for fast arithmetic with dense matrices
over F2.  The name M4RI comes from the first implemented algorithm: The
Method of the Four Russians inversion algorithm published by Gregory Bard.
This algorithm in turn is named after the Method of the Four Russians
multiplication algorithm.")
    (license license:gpl2+)
    (home-page "https://bitbucket.org/malb/m4ri/")))

(define-public symmetrica
  (package
    (name "symmetrica")
    (version "3.1.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.com/sagemath/symmetrica/")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0yirh2rhvih515442pr7nfx1wdwjhjvnnr0a51a02wc3z50qsxms"))))
    (build-system gnu-build-system)
    (native-inputs (list autoconf automake libtool pkg-config))
    (home-page "https://gitlab.com/sagemath/symmetrica/")
    (synopsis "Combinatoric C Library")
    (description "Symmetrica is a library for combinatorics.  It has support
for the representation theory of the symmetric group and related groups,
combinatorics of tableaux, symmetric functions and polynomials, Schubert
polynomials, and the representation theory of Hecke algebras of type A_n.")
    (license license:isc)))

(define-public m4rie
  (package
    (name "m4rie")
    (version "20250128")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://bitbucket.org/malb/m4rie")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1la0x8r7ymn9b36rrsjphr6j8abmnpirwxmi81qbyzjar1grj3mp"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (inputs
     (list m4ri))
    (synopsis "Arithmetic of dense matrices over F_{2^e}")
    (description "M4RI is a library for fast arithmetic with dense matrices
over finite fields of characteristic 2.  So it extends the functionality
of M4RI from F_2 to F_{2^e}.")
    (license license:gpl2+)
    (home-page "https://bitbucket.org/malb/m4rie/")))

(define-public eclib
  (package
    (name "eclib")
    (version "20250627")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/JohnCremona/eclib/")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1nnvx2bxid7lbqpypjacci65zn4fzmlnp8anm6f21b6vy3l9mg82"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool))
    (inputs
     (list ntl pari-gp))
    (synopsis "Ranks of elliptic curves and modular symbols")
    (description "The eclib package includes mwrank (for 2-descent on
elliptic curves over Q) and modular symbol code; it has been written by
John Cremona to compute his elliptic curve database.")
    (license license:gpl2+)
    (home-page "https://johncremona.github.io/mwrank/index.html")))

(define-public lrcalc
  (package
    (name "lrcalc")
    (version "2.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://bitbucket.org/asbuch/lrcalc")
                    (commit (string-append "lrcalc-" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0s3amf3z75hnrjyszdndrvk4wp5p630dcgyj341i6l57h43d1p4k"))))
    (build-system gnu-build-system)
    (native-inputs
     (list autoconf automake libtool))
    (synopsis "Littlewood-Richardson calculator in algebraic combinatorics")
    (description "The Littlewood-Richardson Calculator (lrcalc) is a
program designed to compute Littlewood-Richardson coefficients.  It computes
single Littlewood-Richardson coefficients, products of Schur functions, or
skew Schur functions.  In addition it computes products in the small quantum
cohomology ring of a Grassmann variety.  The software package also includes
a program that performs fast computation of the more general multiplicative
structure constants of Schubert polynomials.")
    (license license:gpl2+)
    (home-page "https://sites.math.rutgers.edu/~asbuch/lrcalc/")))

(define-public python-lrcalc
  (package
    (name "python-lrcalc")
    (version "2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lrcalc" version))
       (sha256
        (base32 "1adassfjalsdsngy01c37835qsx3gj0jx9cinc9b91x4xnd51873"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; there are no tests
    (native-inputs (list python-cython python-setuptools))
    (inputs (list lrcalc))
    (home-page "https://math.rutgers.edu/~asbuch/lrcalc")
    (synopsis "Python bindings for the Littlewood-Richardson Calculator")
    (description
     "This package provides Python bindings for the Littlewood-Richardson
Calculator.")
    (license license:gpl3+)))

(define-public iml
  (package
    (name "iml")
    (version "1.0.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://www.cs.uwaterloo.ca/~astorjoh/iml-"
                           version ".tar.bz2"))
       (sha256
        (base32
         "0akwhhz9b40bz6lrfxpamp7r7wkk48p455qbn04mfnl9a1l6db8x"))))
    (build-system gnu-build-system)
    (inputs
     `(("gmp" ,gmp)
       ("cblas" ,openblas)))    ; or any other BLAS library; the documentation
                                        ; mentions ATLAS in particular
    (arguments
     `(#:configure-flags
       (list
        "--enable-shared"
        (string-append "--with-gmp-include="
                       (assoc-ref %build-inputs "gmp") "/include")
        (string-append "--with-gmp-lib="
                       (assoc-ref %build-inputs "gmp") "/lib")
        "--with-cblas=-lopenblas"
        (string-append "--with-cblas-include="
                       (assoc-ref %build-inputs "cblas") "/include")
        (string-append "--with-cblas-lib="
                       (assoc-ref %build-inputs "cblas") "/lib"))))
    (home-page "https://cs.uwaterloo.ca/~astorjoh/iml.html")
    (synopsis
     "Solver for systems of linear equations over the integers")
    (description
     "IML is a C library implementing algorithms for computing exact
solutions to dense systems of linear equations over the integers.
Currently, IML provides the following functionality:

@itemize
@item Nonsingular rational system solving:
compute the unique rational solution X to the system AX=B, where A and B
are integer matrices, A nonsingular.
@item Compute the right nullspace or kernel of an integer matrix.
@item Certified linear system solving:
compute a minimal denominator solution x to a system Ax=b, where b is an
integer vector and A is an integer matrix with arbitrary shape and
rank profile.
@end itemize

In addition, IML provides some low level routines for a variety of mod p
matrix operations: computing the row-echelon form, determinant, rank
profile, and inverse of a mod p matrix. These mod p routines are not
general purpose; they require that p satisfy some preconditions based on
the dimension of the input matrix (usually p should be prime and should be
no more than about 20 bits long).")
    (license license:bsd-3)))

(define-public r-dtt
  (package
    (name "r-dtt")
    (version "0.1-2.1")
    (source
      (origin
        (method url-fetch)
        (uri (cran-uri "dtt" version))
        (sha256
          (base32
            "113qb6fjp08gcmv4cgq3cm2fk6k3r3j1wfsrygq8889i2bq4a073"))))
    (properties `((upstream-name . "dtt")))
    (build-system r-build-system)
    (home-page "https://www.r-project.org")
    (synopsis "Discrete Trigonometric Transforms")
    (description
      "This package provides functions for 1D and 2D Discrete Cosine Transform
(@dfn{DCT}), Discrete Sine Transform (@dfn{DST}) and Discrete Hartley Transform
(@dfn{DHT}).")
    (license license:gpl2+)))

(define-public libsemigroups
  (package
    (name "libsemigroups")
    (version "2.7.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/libsemigroups/libsemigroups")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0pk7887g4in7fskl0da8l2xppv293jm31ykacsss3vs5fff2pw7a"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; FIXME: libsemigroup's build system doesn't have an option to use
      ;; external HPCombi.  Try to work it around in the future and skip
      ;; support for now.
      #:configure-flags #~(list "--enable-fmt=yes"
                                "--enable-hpcombi=no"
                                "--with-external-eigen=yes"
                                "--with-external-fmt=yes")
      #:phases #~(modify-phases %standard-phases
                   (add-after 'unpack 'fix-version
                     (lambda* (#:key inputs #:allow-other-keys)
                       (substitute* "etc/version-number.sh"
                         (("/bin/sh")
                          (search-input-file inputs "/bin/bash"))))))))
    (native-inputs
     (list autoconf automake libtool pkg-config))
    (inputs (list eigen fmt))
    (home-page "https://github.com/libsemigroups/libsemigroups")
    (synopsis "Library for semigroups and monoids")
    (description
     "@code{libsemigroups} is a C++14 library containing implementations of
several algorithms for computing finite, and finitely presented,
semigroups and monoids.")
    (license license:gpl3+)))

(define-public sollya
  (package
   (name "sollya")
   (version "8.0")
   (source (origin
            (method url-fetch)
            (uri (string-append "https://www.sollya.org/releases/"
                                "sollya-" version "/sollya-" version ".tar.bz2"))
            (sha256
             (base32
              "1sf1cjcr6x035n97l64ppzb9pzq5568h7waz0zfc3120894gcnjz"))))
   (build-system gnu-build-system)
   (inputs
    (list fplll
          gmp
          gnuplot
          libxml2
          mpfi
          mpfr))
   (arguments
    `(#:configure-flags
      (list (string-append "--docdir=${datadir}/doc/sollya-" ,version))
      #:phases
      (modify-phases %standard-phases
        (add-after 'unpack 'patch-test-shebang
          (lambda _
            (substitute* (list "tests-tool/Makefile.in"
                               "tests-lib/Makefile.in")
             (("#!/bin/sh") (string-append "#!" (which "sh"))))
            #t))
        (add-before 'build 'patch-gnuplot-reference
          (lambda _
            (substitute* "general.c"
             (("\"gnuplot\"") (string-append "\"" (which "gnuplot") "\"")))
            #t)))))
   (home-page "https://www.sollya.org")
   (synopsis "Development environment for safe floating-point code")
   (description "Sollya is a computer program whose purpose is to
provide an environment for safe floating-point code development.  It
is particularly targeted to the automated implementation of
mathematical floating-point libraries (libm).  Amongst other features,
it offers a certified infinity norm, an automatic polynomial
implementer, and a fast Remez algorithm.")
   (license license:cecill-c)))

(define-public form
  ;; using this commit as it removes some invalid/ambiguous license info
  (let ((commit "e7c52d3b07abe21f21718f5e70ee138e856f15ac")
        (revision "0"))
    (package
      (name "form")
      (version (git-version "4.3.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/vermaseren/form")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "15pjpn5s8d3sva18syhyymh5v1dijchk0xkf6d0m7cl2sj3qxxxq"))))
      (build-system gnu-build-system)
      (arguments
       (list #:configure-flags #~'("--enable-native=no")
             #:phases #~(modify-phases %standard-phases
                          (add-after 'unpack 'patch-src
                            (lambda _
                              (substitute* "check/examples.frm"
                                ;; skip test that causes memory leak and fails
                                (("#pend_if valgrind\\?")
                                 "#pend_if 0"))
                              (substitute* "sources/extcmd.c"
                                (("/bin/sh")
                                 (string-append
                                  #$(this-package-input "bash-minimal")
                                  "/bin/sh")))))
                          (add-after 'build 'build-doxygen
                            (lambda _
                              (with-directory-excursion "doc/doxygen"
                                (invoke "make" "html"))))
                          (add-after 'install 'install-docs
                            (lambda _
                              (let ((doc (string-append
                                          #$output "/share/doc/" #$name "-"
                                          #$version "/html")))
                                (mkdir-p doc)
                                (copy-recursively "doc/doxygen/html" doc)))))))
      (native-inputs (list autoconf automake doxygen ruby/pinned))
      (inputs (list bash-minimal))
      (home-page "https://www.nikhef.nl/~form/")
      (synopsis "Symbolic manipulation system for very big expressions")
      (description
       "FORM is a symbolic manipulation system.  It reads symbolic expressions
from files and executes symbolic/algebraic transformations upon them.  The
answers are returned in a textual mathematical representation.  The size of
the considered expressions in FORM is only limited by the available disk space
and not by the available RAM.")
      ;; XXX: Ignore this CVE to work around a name clash with the unrelated
      ;; "neos/forms" package.
      (properties '((lint-hidden-cve . ("CVE-2021-32697"))))
      ;; x86_64 only due to test failures on other platforms.
      ;; Developers say other platforms are not "tier 1" supported:
      ;; https://github.com/vermaseren/form/issues/426
      (supported-systems '("x86_64-linux"))
      (license license:gpl3+))))

(define-public parform
  (package
    (inherit form)
    (name "parform")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:configure-flags flags)
        #~(cons* "--enable-parform=yes" #$flags))
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-before 'check 'mpi-setup
              #$%openmpi-setup)))))
    (inputs (list bash-minimal openmpi))
    (description (string-append (package-description form)
                                "  This package also includes
@code{parform}, a version of FORM parallelized using OpenMPI."))))

(define-public reduce
  (let ((revision 7333))
    (package
      (name "reduce")
      (version "2026-03-11")
      (source (origin
                (method svn-fetch)
                (uri (svn-reference
                       (url "https://svn.code.sf.net/p/reduce-algebra/code/trunk")
                       (revision revision)))
                (file-name (string-append name "-" version "-checkout"))
                (sha256
                 (base32
                  "04n7z6abfpqxgmdc1vpv2yy4qccvyxdp6klld94wr740dv8r49l2"))
                (modules '((guix build utils)))
                (patches (search-patches "reduce-unbundle-libffi.patch"))
                (snippet '(map delete-file-recursively
                               (append (find-files "csl/generated-c" "\\.img$")
                                       '("common-lisp"
                                         "contrib"
                                         "csl/embedded"
                                         "csl/new-embedded"
                                         "csl/support-packages"
                                         "csl/winbuild"
                                         "generic/breduce"
                                         "generic/casefold"
                                         "generic/emacs"
                                         "generic/qreduce"
                                         "generic/rbench"
                                         "generic/rlsmt"
                                         "generic/texmacs"
                                         "jlisp"
                                         "jslisp"
                                         "libedit"
                                         "libraries/asmjit"
                                         "libraries/C-Quadratic-Sieve"
                                         "libraries/core-math"
                                         ;; "libraries/crlibm"
                                         ;; "libraries/libedit-20140620-3.1"
                                         "libraries/libedit-20210216-3.1"
                                         "libraries/libffi"
                                         "libraries/original"
                                         ;; "libraries/SoftFloat-3a"
                                         "libraries/SoftFloat-3e"
                                         "libraries/webview"
                                         "libraries/wineditline"
                                         "macbuild"
                                         "MacPorts"
                                         "mac-universal"
                                         "psl"
                                         "reduce2"
                                         "reduce2-2025"
                                         "vsl"
                                         "web"
                                         "winbuild64"
                                         "windows-config-cache"))))))
      (build-system gnu-build-system)
      (arguments
       (list #:parallel-build? #f
             #:configure-flags
             #~(list "--without-autogen"
                     ;; fix conflict with internal build name determination
                     "--build="
                     "--with-csl"
                     (string-append "CPPFLAGS=-I"
                                    #$freetype
                                    "/include/freetype2"))
             #:make-flags #~(list "csl")
             #:phases
             #~(modify-phases %standard-phases
                 (replace 'check
                   (lambda* (#:key tests? #:allow-other-keys)
                     (when tests?
                       (invoke "scripts/testall.sh" "--csl" "--noregressions"))))
                 (add-before 'patch-source-shebangs 'autogen
                   (lambda _
                     (invoke "sh" "autogen.sh")))
                 (add-after 'autogen 'fix-version
                   (lambda _
                     (substitute* "csl/cslbase/version.h"
                       (("(#define VERSION_ID )\"\\$Id\\$\"" all def)
                        (format #f
                                "~a \"$Id: version.h ~a ~a 00:00:00Z somebody $\""
                                def #$revision #$version)))))
                 (add-after 'install 'fix-install
                   (lambda _
                     (copy-file "bin/rfcsl"
                                (string-append #$output "/bin/rfcsl"))
                     (copy-file "generic/newfront/redfront.1"
                                (string-append #$output
                                               "/share/man/man1/rfcsl.1"))
                     (let ((.desktop-file
                            "debianbuild/reduce/debian/redcsl.desktop")
                           (icon "debianbuild/reduce/debian/reduce.png"))
                       (install-file .desktop-file
                                     (string-append #$output
                                                    "/share/applications"))
                       (install-file icon
                                     (string-append
                                      #$output
                                      "/share/icons/hicolor/32x32/apps")))
                     (with-directory-excursion #$output
                       (map (lambda (dir)
                              (map (lambda (file)
                                     (chmod file #o444))
                                   (find-files dir)))
                            '("share/man/man1" "share/reduce/fonts"))))))))
      (native-inputs (list autoconf automake libtool which))
      (inputs
       ;; bundled libraries: fox (adjusted) editline (adjusted)
       ;; crlibm softfloat
       (list freetype libffi libx11 libxext libxft ncurses))
      (synopsis "Portable general-purpose computer algebra system")
      (description
       "REDUCE is a portable general-purpose computer algebra system.  It is a
system for doing scalar, vector and matrix algebra by computer, which also
supports arbitrary precision numerical approximation and interfaces to
gnuplot to provide graphics.  It can be used interactively for simple
calculations but also provides a full programming language, with a syntax
similar to other modern programming languages.  REDUCE supports alternative
user interfaces including Run-REDUCE, TeXmacs and GNU Emacs.  This package
provides the Codemist Standard Lisp (CSL) version of REDUCE.  It uses the
gnuplot program, if installed, to draw figures.")
      (home-page "https://reduce-algebra.sourceforge.io/")
      (license (license:non-copyleft "file://README"
                                     "See README in the distribution.")))))

(define-public msolve
  (package
    (name "msolve")
    (version "0.10.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/algebraic-solving/msolve")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1adxnl4y1dh13avsz2r51d52g9njgfav8s231mmg6bh4p3xjwm7c"))))
    (build-system gnu-build-system)
    (native-inputs (list autoconf automake libtool))
    (inputs (list flint gmp mpfr))
    (home-page "https://msolve.lip6.fr/")
    (synopsis
     "Library for polynomial system solving through algebraic methods")
    (description "@code{msolve} is a C library implementing computer algebra
algorithms for solving polynomial systems (with rational coefficients or
coefficients in a prime field).

Currently, with msolve, you can basically solve multivariate polynomial
systems.  This encompasses:

@itemize
@item the computation of Groebner bases
@item real root isolation of the solutions to polynomial systems
@item the computation of the dimension and the degree of the solution set.
@end itemize")
    (license license:gpl2+)))
