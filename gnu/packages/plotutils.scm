;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2013-2021, 2025-2026 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2015 Eric Bavier <bavier@member.fsf.org>
;;; Copyright © 2016-2026 Nicolas Goaziou <mail@nicolasgoaziou.fr>
;;; Copyright © 2018 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2020 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2022 Antero Mejr <antero@mailbox.org>
;;; Copyright © 2023 gemmaro <gemmaro.dev@gmail.com>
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

(define-module (gnu packages plotutils)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((guix utils) #:select (target-x86-32?))
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system ruby)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (gnu packages)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bdw-gc)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages ghostscript)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages onc-rpc)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages ruby-check)
  #:use-module (gnu packages ruby-xyz)
  #:use-module (gnu packages statistics)
  #:use-module (gnu packages tex)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages web)
  #:use-module (gnu packages wxwidgets)
  #:use-module (gnu packages xorg))

(define-public asymptote
  (package
    (name "asymptote")
    (version "3.15")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://sourceforge/asymptote/"
                           version "/asymptote-" version ".src.tgz"))
       (sha256
        (base32 "13aypwd6sspwmcq117wjjnmzyab21qndza8sk2r4xsw3zky689x3"))
       (modules '((guix build utils)))))
    (build-system gnu-build-system)
    ;; Note: The 'asy' binary retains a reference to docdir for use with its
    ;; "help" command in interactive mode, so adding a "doc" output is not
    ;; currently useful.
    (native-inputs
     (list autoconf-2.71
           automake
           bison
           boost
           cmake-minimal
           emacs-minimal
           flex
           libtool
           perl
           pkg-config
           rapidjson
           texinfo                      ;for generating documentation
           (texlive-local-tree
            (list texlive-dvisvgm
                  texlive-epsf
                  texlive-etoolbox
                  texlive-hypdoc
                  texlive-infwarerr
                  texlive-kvdefinekeys
                  texlive-kvoptions
                  texlive-media9
                  texlive-ocgx2
                  texlive-parskip
                  texlive-pdftexcmds
                  texlive-texinfo
                  texlive-type1cm))
           vulkan-headers))
    (inputs
     (list bash-minimal
           eigen
           fftw
           freeglut
           ghostscript                  ;tests and default gs
           glew
           glfw
           glm
           glslang
           gsl
           libglvnd
           libtirpc
           ncurses
           python
           python-cson
           python-numpy
           python-pyside-6
           python-pyqt-6
           readline
           spirv-tools
           vulkan-loader
           zlib))
    (arguments
     (list
      #:modules '((guix build emacs-utils)
                  (guix build gnu-build-system)
                  (guix build utils)
                  (srfi srfi-26))
      #:imported-modules `(,@%default-gnu-imported-modules
                           (guix build emacs-utils))
      #:configure-flags
      #~(list (string-append "--with-latex=" #$output "/share/texmf-dist/tex/latex")
              (string-append "--with-context="
                             #$output
                             "/share/texmf-dist/tex/context/third"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'use-system-rapidjson
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* (list "Makefile.in")
                (("\\$\\(CMAKE\\)" all)
                 (string-append all " -DUSE_SYSTEM_RAPIDJSON=ON")))))
          (add-after 'unpack 'move-info-location
            ;; Build process installs info file in the unusual
            ;; "%out/share/info/asymptote/" location.  Move it to
            ;; "%out/share/info/" so it appears in the top-level directory.
            (lambda _
              (substitute* "doc/png/Makefile.in"
                (("(\\$\\(infodir\\))/asymptote" _ infodir) infodir))
              (substitute* "doc/asymptote.texi"
                (("asymptote/asymptote") "asymptote"))))
          (add-before 'bootstrap 'prepare-bootstrap
            ;; Bootstrap happens before /bin/sh is replaced with an
            ;; appropriate location, so set it.  Also clear
            ;; "-lMachineIndependent -lOSDependent -lGenericCodeGen" from
            ;; VULKAN_LIBS.
            (lambda _
              (setenv "CONFIG_SHELL" (which "bash"))
              (substitute* (list "autogen.sh" "gc/autogen.sh" "gc/configure")
                (("/bin/sh") (which "sh")))
              (substitute* "configure.ac"
                (("(^[ \t]*VULKAN_LIBS=\").*" _ pre)
                 (string-append pre "\"\n")))))
          (replace 'bootstrap
            (lambda _
              (invoke "./autogen.sh")))
          (add-before 'build 'change-default-settings
            (lambda* (#:key inputs #:allow-other-keys)
              ;; Default to a free pdf viewer.
              (substitute* "settings.cc"
                (("defaultPDFViewer=\"acroread\"")
                 "defaultPDFViewer=\"gv\"")
                (("defaultGhostscript=\"gs\"")
                 (format #f "defaultGhostscript=\"~a\""
                         (search-input-file inputs "/bin/gs"))))))
          (add-before 'build 'setenv
            (lambda _
              (setenv "TEXMFVAR" "/tmp"))) ;for font shapes generation
          (add-before 'check 'set-HOME
            ;; Some tests require write access to $HOME, otherwise leading to
            ;; "failed to create directory /homeless-shelter/.asy" error.
            (lambda _
              (setenv "HOME" "/tmp")))
          (add-after 'install 'install-Emacs-data
            (lambda _
              ;; Install related Emacs libraries into an appropriate location.
              (let ((lisp-dir
                     (string-append #$output "/share/emacs/site-lisp")))
                (for-each (cut install-file <> lisp-dir)
                          (find-files "." "\\.el$"))
                (emacs-generate-autoloads #$name lisp-dir))))
          (add-after 'install-Emacs-data 'wrap-python-script
            (lambda* (#:key inputs outputs #:allow-other-keys)
              ;; Make sure 'xasy' runs with the correct PYTHONPATH.
              (let ((path (getenv "GUIX_PYTHONPATH")))
                (wrap-program
                    (string-append #$output "/share/asymptote/GUI/xasy.py")
                  `("GUIX_PYTHONPATH" ":" prefix (,path)))))))))
    (home-page "https://asymptote.sourceforge.io")
    (synopsis "Script-based vector graphics language")
    (description
     "Asymptote is a powerful descriptive vector graphics language for
technical drawing, inspired by MetaPost but with an improved C++-like syntax.
Asymptote provides for figures the same high-quality level of typesetting that
LaTeX does for scientific text.")
    ;; Most source files do not contain license statements, but the README
    ;; contains: "All source files in the Asymptote project, unless explicitly
    ;; noted otherwise, are released under version 3 (or later) of the GNU
    ;; Lesser General Public License"
    (license license:lgpl3+)))

(define-public guile-charting
  ;; This commit fixes a few things, including Guile 3 support, not available
  ;; in the latest release.
  (let ((commit "72c148fe164da36cf3f0fb877d858d65f10ee785")
        (revision "2"))
    (package
      (name "guile-charting")
      (version (git-version "0.2.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://gitlab.com/wingo/guile-charting")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1fnilx9973b6958gnjrr8012mhi840cp66rj5iq6gkp02kx34i3r"))))
      (build-system gnu-build-system)
      (native-inputs
       (list autoconf automake texinfo pkg-config))
      (inputs (list guile-3.0))
      (propagated-inputs (list guile-cairo))
      (home-page "https://wingolog.org/projects/guile-charting/")
      (synopsis "Create charts and graphs in Guile")
      (description
       "Guile-Charting is a Guile Scheme library to create bar charts and graphs
using the Cairo drawing library.")
      (license license:lgpl2.1+))))

(define-public guile-plotutils
  (package
    (name "guile-plotutils")
    (version "1.0.2")
    (home-page "https://github.com/spk121/guile-plotutils")
    (source (origin
              (method git-fetch)
              (uri (git-reference (url home-page)
                                  (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1d0dq3is7j2grg806ql6y105zv3k0md5ndlpn1xgfshq6fi9yngr"))))
    (build-system gnu-build-system)
    (arguments
     (list #:imported-modules `((guix build guile-build-system)
                                ,@%default-gnu-imported-modules)
           #:modules `(((guix build guile-build-system)
                        #:select (target-guile-effective-version))
                       (guix build gnu-build-system)
                       (guix build utils))
           #:configure-flags #~(list "--with-gnu-filesystem-hierarchy")
           #:phases
           #~(modify-phases %standard-phases
               (add-before 'install 'set-library-file-name
                 (lambda* (#:key outputs #:allow-other-keys)
                   (let ((out (assoc-ref outputs "out"))
                         (version (target-guile-effective-version)))
                     ;; First install libguile-plotutils.so.
                     (invoke "make" "install-guileextensionLTLIBRARIES"
                             "-C" "src")

                     ;; Then change source files to refer to it.
                     (substitute* '("module/plotutils/graph.scm"
                                    "module/plotutils/plot.scm")
                       (("\"libguile-plotutils\"")
                        (string-append "\"" out "/lib/guile/" version
                                       "/extensions/libguile-plotutils\"")))))))))
    (native-inputs (list autoconf-2.71 automake libtool pkg-config texinfo))
    (inputs (list plotutils guile-3.0 zlib))
    (synopsis "Guile bindings to the GNU Plotutils plotting libraries")
    (description
     "Guile-Plotutils is a Guile binding to the venerable GNU Plotutils
plotting and graphing library.  If you want to make graphs that look like you
went to university in the 1990s, this is the library for you.")
    (license license:gpl3+)))

(define-public guile2.2-charting
  (package
    (inherit guile-charting)
    (name "guile2.2-charting")
    (inputs (list guile-2.2))
    (propagated-inputs (list guile2.2-cairo))))

(define-public matplotplusplus
  (package
    (name "matplotplusplus")
    (version "1.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alandefreitas/matplotplusplus")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (snippet
        #~(begin
            (use-modules (guix build utils))
            (for-each delete-file-recursively
                      '("source/3rd_party/cimg"
                        "source/3rd_party/nodesoup"))))
       (sha256
        (base32 "0cvz8h8hsj6gavcx1wgda39yi2m3csz4bvpn82rbqzc9ilf8z0dy"))))
    (build-system cmake-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'patch-sh-path
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute* "source/matplot/util/popen.cpp"
                     (("/bin/sh")
                      (search-input-file inputs "bin/sh"))))))
           #:configure-flags
           #~(list "-DMATPLOTPP_WITH_SYSTEM_NODESOUP=ON"
                   "-DMATPLOTPP_WITH_SYSTEM_CIMG=ON"
                   "-DMATPLOTPP_BUILD_EXAMPLES=ON"
                   "-DMATPLOTPP_BUILD_EXAMPLES_WITH_ADD_TEST=ON"
                   "-DMATPLOTPP_BUILD_TESTS=ON"
                   "-DMATPLOT_BUILD_FOR_DOCUMENTATION_IMAGES=ON"
                   ;;TODO: build with experimental opengl backend.
                   "-DMATPLOTPP_BUILD_EXPERIMENTAL_OPENGL_BACKEND=OFF"
                   (string-append "-DNODESOUP_INCLUDE_DIR="
                                  #$(this-package-input "nodesoup")
                                  "/include/nodesoup"))))
    (native-inputs (list cimg
                         gnuplot))
    (inputs (list bash-minimal
                  fftw
                  gnuplot
                  ijg-libjpeg
                  lapack
                  libpng
                  libtiff
                  nodesoup
                  openblas
                  opencv
                  zlib))
    (home-page "https://alandefreitas.github.io/matplotplusplus")
    (synopsis "C++ graphics library for data visualization")
    (description "Matplot++ is a graphics library for data visualization that provides
interactive plotting, means for exporting plots in high-quality formats for scientific
publications, a compact syntax consistent with similar libraries, dozens of plot
categories with specialized algorithms, multiple coding styles, and supports generic
backends.")
    (license license:expat)))

(define-public ploticus
  (package
    (name "ploticus")
    (version "2.42")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://sourceforge/ploticus/ploticus/"
                                  version "/ploticus242_src.tar.gz"))
              (sha256
               (base32
                "1c70cvfvgjh83hj1x21130wb9qfr2rc0x47cxy9kl805yjwy8a9z"))
              (modules '((guix build utils)))
              (patches (search-patches "ploticus-pointer-types.patch"))
              (snippet
               ;; Install binaries in the right place.
               #~(begin
                   (substitute* "src/Makefile"
                     (("INSTALLBIN =.*$")
                      (string-append "INSTALLBIN = $(out)/bin")))))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f ; no tests
      #:phases
      #~(modify-phases %standard-phases
          (replace 'configure (lambda _ (chdir "src")))
          (add-before 'install 'make-target-directories
            (lambda _
              (mkdir-p (string-append #$output "/bin"))))
          (add-after 'install 'install-prefabs
            (lambda _
              (let* ((out #$output)
                     (dir (string-append out "/share/ploticus/prefabs"))
                     (bin (string-append out "/bin")))
                (mkdir-p dir)
                ;; Install "prefabs".
                (for-each
                 (lambda (file)
                   (let ((target (string-append dir "/" (basename file))))
                     (copy-file file target)))
                 (find-files "../prefabs" "."))
                ;; Allow them to be found.
                (wrap-program (string-append bin "/pl")
                  `("PLOTICUS_PREFABS" ":" = (,dir)))))))))
    (inputs (list bash-minimal libpng libx11 zlib))
    (home-page "https://ploticus.sourceforge.net/")
    (synopsis "Command-line tool for producing plots and charts")
    (description
     "Ploticus is a non-interactive software package for producing plots,
charts, and graphics from data.  Ploticus is good for automated or
just-in-time graph generation, handles date and time data nicely, and has
basic statistical capabilities.  It allows significant user control over
colors, styles, options and details.")
    (license license:gpl2+)))

(define-public plotutils
  (package
    (name "plotutils")
    (version "2.6")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://gnu/plotutils/plotutils-"
                                  version ".tar.gz"))
              (sha256
               (base32
                "1arkyizn5wbgvbh53aziv3s6lmd3wm9lqzkhxb3hijlp1y124hjg"))
              (modules '((guix build utils)))
              (snippet
               ;; Force the use of libXaw7 instead of libXaw.  When not doing
               ;; that, libplot.la ends up containing just "-lXaw" (without
               ;; "-L/path/to/Xaw"), due to the fact that there is no
               ;; libXaw.la, which forces us to propagate libXaw.
               '(begin
                  (substitute* "configure"
                    (("-lXaw")
                     "-lXaw7"))
                  ;; Use the `png_jmpbuf' accessor, as recommended since libpng
                  ;; 1.4.0 (see:
                  ;; http://www.libpng.org/pub/png/src/libpng-1.2.x-to-1.4.x-summary.txt).
                  (substitute* "libplot/z_write.c"
                    (("png_ptr->jmpbuf")
                     "png_jmpbuf (png_ptr)"))
                  #t))
              (patches
               ;; The test suite fails on some architectures such as i686 (see:
               ;; https://lists.gnu.org/archive/html/bug-plotutils/2016-04/msg00002.html).
               ;; The following Debian patch works around it.
               (search-patches "plotutils-spline-test.patch"))))
    (build-system gnu-build-system)
    (arguments
     (list #:configure-flags
           #~(list "--enable-libplotter"

                   ;; On i686 some tests fail due to excess floating point
                   ;; precision; work around it.  However, libplotter is C++
                   ;; and thus unaffected by CFLAGS, but '-fexcess-precision'
                   ;; is not implemented for C++ as of GCC 10.
                   #$@(if (target-x86-32?)
                          #~("CFLAGS=-g -O2 -fexcess-precision=standard")
                          #~()))

           #:phases
           (if (target-x86-32?)
               #~(modify-phases %standard-phases
                   (add-before 'check 'skip-sloppy-test
                     (lambda _
                       ;; This test reveals a slight difference in the SVG
                       ;; output due to floating point inequalities.  Skip it.
                       (substitute* "test/plot2svg.test"
                         (("^exit .*") "exit 77")))))
               #~%standard-phases)))
    (inputs (list libpng libx11 libxt libxaw))
    (home-page "https://www.gnu.org/software/plotutils/")
    (synopsis "Plotting utilities and library")
    (description
     "GNU Plotutils is a package for plotting and working with 2D graphics.
It includes the C library @code{libplot} and the C++ @code{libplotter} library
for exporting 2D vector graphics in many file formats.  It also has support
for 2D vector graphics animations.  The package also contains command-line
programs for plotting scientific data.")
    (license license:gpl2+)))

(define-public plplot
  (package
    (name "plplot")
    (version "5.15.0")
    (source (origin
              (method url-fetch)
              (uri (string-append "mirror://sourceforge/plplot/plplot/"
                                  version "%20Source/plplot-" version
                                  ".tar.gz"))
              (sha256
               (base32
                "0ywccb6bs1389zjfmc9zwdvdsvlpm7vg957whh6b5a96yvcf8bdr"))
              (modules '((guix build utils)))
              (snippet #~(begin (delete-file-recursively "www")
                                (substitute* "CMakeLists.txt"
                                  (("add_subdirectory\\(www\\)") ""))))))
    (build-system cmake-build-system)
    ;; TODO: Review all available options and bindings to enable them or split
    ;; in dedicated packages, see Debian's package for inspirations:
    ;; <https://salsa.debian.org/science-team/plplot>.
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "-DLIB_DIR=" #$output "/lib")
              "-DBUILD_TEST=TRUE"
              "-DENABLE_wxwidgets=TRUE")))
    (native-inputs (list pkg-config))
    (inputs (list wxwidgets))
    (home-page "http://plplot.org/") ;no HTTPS
    (synopsis "Scientific plotting library with Unicode support")
    (description
     "PLplot is a software package for creating scientific plots which core
library can be used to create standard x-y plots, semi-log plots, log-log
plots, contour plots, 3D surface plots, mesh plots, bar charts and pie charts.
Multiple graphs (of the same or different sizes) may be placed on a single
page, and multiple pages are allowed for those device formats that support
them.

PLplot has support for plot symbols and text specified by the user in the
UTF-8 encoding of Unicode.  This means for our many Unicode-aware devices that
plot symbols and text are only limited by the collection of glyphs normally
available via installed system fonts.  Furthermore, a large subset of our
Unicode-aware devices also support complex text layout (CTL) languages such as
Arabic, Hebrew, and Indic and Indic-derived CTL scripts such as Devanagari,
Thai, Lao, and Tibetan.  Thus, for these PLplot devices essentially any
language that is supported by Unicode and installed system fonts can be used
to label plots.")
    (license (list license:lgpl2.0
                   license:gpl2+ ;octave bindings
                   license:bsd-2 ;docbook docs
                   license:ogl-psi1.0 ;files in data/ss
                   license:cc-by-sa3.0 ;examples/Chloe.pgm
                   license:expat)))) ;Cmake files

(define-public ruby-unicode-plot
  (package
    (name "ruby-unicode-plot")
    (version "0.0.5")
    ;; Source at RubyGems.org doesn't have test fixtures.
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url
                     "https://github.com/red-data-tools/unicode_plot.rb")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0g67brnb7zp1xx9cp1x7bmyxwnvi2i8gplw7p1j7cppzin4kr1vj"))))
    (build-system ruby-build-system)
    (native-inputs (list bundler ruby-rake ruby-test-unit ruby-yard))
    (propagated-inputs (list ruby-enumerable-statistics))
    (synopsis "Library to plot your data by Unicode characters")
    (description "UnicodePlot provides the feature to make charts with Unicode
characters.  Supported charts are: barplot, boxplot, densityplot,
histogram, lineplot, and scatterplot.")
    (home-page "https://github.com/red-data-tools/unicode_plot.rb")
    (license license:expat)))

(define-public xan
  (package
    (name "xan")
    (version "0.61.0")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "xan" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "1v0dwgprc4xss9yfcl4b1r3p3cwj6rchp9mh39d1rp6jn5sbww8z"))))
    (build-system cargo-build-system)
    (arguments
     (list #:install-source? #f
           #:phases
           #~(modify-phases %standard-phases
               (add-before 'check 'set-timezone-directory
                 (lambda* (#:key inputs #:allow-other-keys)
                   (setenv "TZDIR"
                           (search-input-directory
                            inputs "share/zoneinfo")))))

           #:cargo-test-flags
           ''("--"
              ;; These tests require file 'tests/resources/series.csv', which
              ;; is missing from the source tarball.
              "--skip=test_parallel::parallel_count_single_file"
              "--skip=test_parallel::parallel_count_single_file_preprocess"
              "--skip=test_parallel::parallel_freq_single_file"
              "--skip=test_parallel::parallel_top_single_file")))
    (native-inputs (list pkg-config tzdata-for-tests))
    (inputs
     (append (list `(,zstd "lib"))
             (cargo-inputs 'xan)))
    (home-page "https://github.com/medialab/xan")
    (synopsis "Process and visualize @acronym{CSV, comma-separated values}
files")
    (description "@code{xan} is a command-line tool that can be used to
process files formatted as @acronym{CSV, comma-separated values} directly from
the shell.  It can display CSV files as tables in the terminal, and even draw
basic data visualizations.

It can easily preview, filter, slice, aggregate, sort, join CSV files, and
exposes a large collection of composable commands that can be chained together
to perform a wide variety of typical tasks.

@code{xan} also offers its own expression language so you can perform complex
tasks that cannot be done by relying on the simplest commands.  This
minimalistic language has been tailored for CSV data and is faster than
evaluating typical dynamically-typed languages such as Python, Lua, JavaScript
etc.")
    (license (list license:unlicense license:expat))))

(define-public youplot
  (package
    (name "youplot")
    (version "0.4.6")
    ;; Source at RubyGems.org doesn't have tests.
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/red-data-tools/YouPlot")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1r9s8ls4f8w36fmja9vcl9wqdl9ikf8w7565srcn7i2wyza9bf7j"))))
    (build-system ruby-build-system)
    (native-inputs (list ruby-rake ruby-simplecov ruby-test-unit))
    (propagated-inputs (list ruby-unicode-plot))
    (synopsis "Command line tool that draw plots on the terminal")
    (description
     "YouPlot is a command line tool that draws plots on the terminal,
powered by UnicodePlot gem.  It provides commands @command{youplot}
and @command{uplot} (shorthand) are provided, and supports chart types
of barplot, histogram, lineplot, scatter, density, boxplot, and count.")
    (home-page "https://github.com/red-data-tools/YouPlot")
    (license license:expat)))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above in alphabetic order.
;;;
