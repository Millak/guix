;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2025, 2026 Nigko Yerden <nigko.yerden@gmail.com>
;;; Copyright © 2025 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2025, 2026 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2026 Danny Milosavljevic <dannym@friendly-machines.com>
;;; Copyright © 2026 Orahcio Felício de Sousa <orahcio@gmail.com>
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

(define-module (gnu packages physics)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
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
  #:use-module (gnu packages boost)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages documentation)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages haskell-xyz)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages jemalloc)
  #:use-module (gnu packages jupyter)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages machine-learning)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages noweb)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-graphics)
  #:use-module (gnu packages python-science)
  #:use-module (gnu packages sphinx)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages tbb)
  #:use-module (gnu packages time)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg))

(define-public alps
  (package
    (name "alps")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ALPSim/ALPS")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jqj77q1pwjvn9k2v1m81vfk235alll1hcsygrshvyba51fmrp7p"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:parallel-tests? #f
      #:configure-flags
      #~(list "-DALPS_ENABLE_OPENMP=ON"
              "-DALPS_BUILD_FORTRAN=ON"
              "-DALPS_USE_SYSTEM_BOOST=ON")
      #:phases
      #~(modify-phases %standard-phases
          ;; Below is a workaround borrowed from the hdf5 package
          ;; for the problem with including <fenv.h> gfortran header
          (add-after 'set-paths 'hide-gfortran
            (lambda _
              (let ((gfortran #$(this-package-input "gfortran")))
                (setenv "CPLUS_INCLUDE_PATH"
                        (string-join
                         (delete (string-append gfortran "/include/c++")
                                 (string-split (getenv "CPLUS_INCLUDE_PATH") #\:))
                         ":")))))
          (add-after 'unpack 'reconcile-with-boost-1.89
            (lambda _
              (substitute*
                  '("src/alps/numeric/matrix/matrix_element_iterator.hpp"
                    "src/alps/numeric/matrix/strided_iterator.hpp")
                (("^#include <boost/iterator/iterator_facade.hpp>" include)
                 (string-append "#include <boost/type_traits/is_same.hpp>\n"
                                "#include <boost/type_traits/add_const.hpp>\n"
                                include))))))))
    (native-inputs
     (list python-scipy   ; only used in tests
           python-numpy))
    (inputs
     (list expat
           gfortran
           hdf5
           python
           openblas))
    (propagated-inputs
     ;; User defined applications should use the boost and openmpi libs the
     ;; alps package compiled with.
     (list boost-mpi-numpy
           openmpi))
    (home-page "https://alps.comp-phys.org/")
    (synopsis "Algorithms and Libraries for Physics Simulations")
    (description
     "The ALPS (Algorithms and Libraries for Physics Simulations) package
provides a set of components for numerical simulations of condensed matter
systems, including bosonic, fermionic, and spin systems with exact
diagonalization, classical and quantum Monte Carlo, dynamical mean field
theory, and density matrix renormalization group methods.  It contains both
ready to use applications and C++ library for simplifying the development of
such components.")
    (license license:expat)))

(define-public alpscore
  (package
    (name "alpscore")
    (version "2.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ALPSCore/ALPSCore")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1h8mgq55cv07hizfys6iq4iq6ing84dicrzpfnz71hrrlpvh888d"))
       (modules '((guix build utils)))
       (snippet #~(delete-file-recursively "common/deps/gtest-1.16.0"))
       (patches
        (search-patches "alpscore-unbundle-googletest.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases #~(modify-phases %standard-phases
                   (add-after 'patch-source-shebangs 'sh-in-tests
                     (lambda* (#:key inputs #:allow-other-keys)
                       (substitute* "common/cmake/ALPSEnableTests.cmake"
                         (("/bin/sh")
                          (search-input-file inputs "/bin/sh"))))))))
    (native-inputs (list googletest))
    (inputs (list boost eigen hdf5 openmpi))
    (home-page "https://alpscore.org/")
    (synopsis "Applications and Libraries for Physics Simulations Core
libraries")
    (description
     "The ALPSCore project, based on the ALPS (Algorithms and
Libraries for Physics Simulations) provides a set of C++ libraries
facilitating developing condensed matter physics simulation applications
using Monte Carlo and Green's functions methods.")
    (license license:expat)))

(define-public cif-core
  (package
    (name "cif-core")
    (version "3.0.13")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/COMCIFS/cif_core")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xkb3kdsqq8lsn6601m1ymqa42vr742ly2cb4izv44awfamqkzhz"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("." "share/cif-core" #:include-regexp ("\\.dic$" "\\.cif$")))))
    (home-page "https://github.com/COMCIFS/cif_core")
    (synopsis "IUCr CIF core files")
    (description
     "This package provides the
@url{http://www.iucr.org/resources/cif/comcifs, IUCr} (International Union of
Crystallography) core CIF dictionary and supplementary dictionaries which
COMCIFS manages.  Dictionary definitions are described using DDLm attributes,
which are themselves described in 'ddl.dic'.")
    (license license:cc-by4.0)))

(define-public cytnx
  (package
    (name "cytnx")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Cytnx-dev/Cytnx")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vhlnq5kq4nj8prkrkb7x5xsz1dllpjf1v0lxr682ppisx4isk1j"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DRUN_TESTS=ON"
              "-DBUILD_PYTHON=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'cmake-modules-dir
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "CMakeLists.txt"
                (("(set\\(_morse_modules_dir \")\\$.*modules\"\\)" all first)
                 (string-append first
                                (search-input-directory
                                 inputs
                                 "share/morse-cmake/modules") "\")")))))
          ;; TODO: Enable Python tests.
          (add-after 'install 'install-python-module
            (lambda _
              (let* ((py-version #$(version-major+minor
                                    (package-version python)))
                     (src (string-append #$output "/cytnx"))
                     (dst (string-append #$output "/lib/python" py-version
                                         "/site-packages/cytnx")))
                (copy-recursively src dst)
                (delete-file-recursively src)))))))
    (native-inputs
     (list googletest
           morse-cmake
           pybind11))
    (inputs
     (list arpack-ng
           boost
           openblas
           python
           libomp-13))
    (propagated-inputs
     (list python-beartype
           python-graphviz
           python-numpy))
    (home-page "https://github.com/cytnx-dev/cytnx")
    (synopsis "Quantum physics simulations using tensor network algorithms")
    (description
     "Cytnx is a tensor network library designed for quantum physics
simulations using tensor network algorithms, offering the following features:

@itemize
@item Most of the APIs are identical in C++ and Python, enabling seamless
transitions between the two for prototyping and production.

@item Cytnx APIs share very similar interfaces with popular libraries such as
NumPy, SciPy, and PyTorch, minimizing the learning curve for new users.

@item Cytnx supports multi-device operations (CPUs/GPUs) directly at the base
container level.  Both the containers and linear algebra functions share
consistent APIs regardless of the devices on which the input tensors are
stored, similar to PyTorch.

@item For algorithms in physics, Cytnx provides powerful tools such as
UniTensor, Network, Symmetry etc.  These objects are built on top of Tensor
objects, specifically aiming to reduce the developing work of Tensor network
algorithms by simplifying the user interfaces.
@end itemize

This library is based on papaer - The Cytnx library for tensor networks;
Kai-Hsin Wu, Chang-Teng Lin, Ke Hsu, Hao-Ti Hung, Manuel Schneider, Chia-Min
Chung, Ying-Jer Kao, Pochung Chen;
@url{https://doi.org/10.21468/SciPostPhysCodeb.53-r1.0}.")
    (license license:lgpl3+)))

(define-public python-brille
  (package
    (name "python-brille")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/brille/brille")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d54z21z23scjjy16z0s07ph2xwp09prfjz80pzp7dd4jlkl9j7v"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list
         ;; Boost.System is header-only since 1.69, but FindBoost looks for
         ;; libboost_system.so which doesn't exist.
         "-DHIGHFIVE_USE_BOOST=OFF"
         ;; Pretend we're doing a scikit-build build to skip Conan.
         "-DSKBUILD=ON"
         (string-append "-DSKBUILD_PROJECT_NAME=brille")
         (string-append "-DSKBUILD_PROJECT_VERSION=" #$version))
      #:imported-modules (append %cmake-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '((guix build cmake-build-system)
                  ((guix build pyproject-build-system) #:select (site-packages))
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'create-pkg-info
            (lambda _
              ;; Create PKG-INFO so DynamicVersion.cmake finds version without git.
              (call-with-output-file "PKG-INFO"
                (lambda (port)
                  (format port "Metadata-Version: 2.1
Name: brille
Version: ~a
" #$version)))))
          (add-after 'install 'install-python
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let ((site-packages (site-packages inputs outputs)))
                (mkdir-p (string-append site-packages "/brille"))
                ;; Install Python source files and compiled extension module.
                (for-each (lambda (file)
                            (install-file file
                                          (string-append site-packages "/brille")))
                          (append
                           (find-files "../source/brille" "\\.py$")
                           (find-files "." "^_brille\\..*\\.so$")))))))))
    (native-inputs
     (list catch2
           cmake-minimal
           highfive
           pybind11
           python-wrapper
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list hdf5-parallel-openmpi))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/brille/brille")
    (synopsis "Symmetry operations and interpolation in Brillouin zones")
    (description
     "Brille is a C++ library for symmetry operations and linear interpolation
within an irreducible part of the first Brillouin zone.  It provides Python
bindings via pybind11 for use in phonon calculations and inelastic neutron
scattering simulations.")
    (license license:agpl3+)))

(define-public python-cyten
  ;; No PyPI release or git tag.
  (let ((commit "20393da41dba0fd524f4132fb56ce14cb2cdbe00")
        (revision "0"))
    (package
      (name "python-cyten")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/tenpy/cyten")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "161dpz15nc719mvcndmyhgkzb91facnxy3rs1c6gvsfksx37wx1m"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        ;; tests: 6043 passed, 369 skipped, 252 deselected, 636 xfailed
        #:phases
        #~(modify-phases %standard-phases
            (add-before 'check 'remove-local-source
              (lambda _
                (delete-file-recursively "cyten"))))))
      (native-inputs
       (list pybind11   ;remove when python-team is merged
             python-h5py
             python-pytest
             python-scikit-build-core
             python-sympy))
      (propagated-inputs
       (list python-numpy
             python-scipy
             python-pyyaml))
      (home-page "https://github.com/tenpy/cyten")
      (synopsis "Combination of Cytnx and TeNPy for quantum physics")
      (description
       "The name Cyten is pronounced like sci-ten, and refers to scientific
tensor networks implmented in C++ with a focus on the provided Python
bindings, and the python-style library in modern C++.")
      (license license:asl2.0))))

(define-public python-gofit
  (package
    (name "python-gofit")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ralna/gofit")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x999y0336wjiybibqf3spb72rv4v9d2n0w1ycrh89v87g08baas"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-requirements
            (lambda _
              ;; pybind11[global] is a build-time dependency, not runtime.
              ;; <https://github.com/pybind/python_example/issues/45>
              (substitute* "setup.py"
                (("install_requires=")
                 "setup_requires="))))
          (replace 'check
            ;; Taken from project's CI.
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-directory-excursion "tests"
                  (for-each (lambda (test)
                              (invoke "python" test))
                            (find-files "tests" "^test_.*\\.py$")))))))))
    (native-inputs
     (list pybind11
           python-setuptools
           cmake-minimal
           python-numpy))
    (inputs (list eigen))
    (home-page "https://ralna.github.io/GOFit/")
    (synopsis "GOFit: Global Optimization for Fitting problems")
    (description
     "GOFit is a package of C++ algorithms with Python interfaces designed for
the global optimization of parameters in curve fitting, i.e. for nonlinear
least-squares problems arising from curve fitting.")
    (license license:bsd-3)))

(define-public python-mslice
  (package
    (name "python-mslice")
    (version "2.14")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mantidproject/mslice.git")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bbg9hyl6jxyk79hshvqvcbwbx48x6va5nyhavj5kjg6ybd0n8fd"))
       (patches
        (search-patches "python-mslice-matplotlib-3.6-compatibility.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f                    ;require mantid
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'fix-compatibility
                 (lambda _
                   ;; dedent_interpd was an alias for interpd; the alias was
                   ;; removed in
                   ;; <https://github.com/matplotlib/matplotlib/pull/28826>.
                   (substitute* "src/mslice/plotting/pyplot.py"
                     (("@_docstring\\.dedent_interpd")
                      "@_docstring.interpd"))
                   ;; self.execute("cls") fails; use widget's clear() method.
                   ;; <https://github.com/mantidproject/mslice/issues/1152>
                   (substitute* "src/mslice/widgets/ipythonconsole/ipython_widget.py"
                     (("self\\.execute\\(\"cls\"\\)")
                      "self.clear()"))))
               (delete 'sanity-check))))  ;would require mantid
    (propagated-inputs (list python-matplotlib python-pyqt python-qtpy
                             python-qtawesome))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/mantidproject/mslice")
    (synopsis "Performs slices and cuts of multi-dimensional data produced by Mantid")
    (description "This package provides a tool for performing slices and cuts
of multi-dimensional data produced by Mantid.")
    (license license:gpl3+)))

(define-public python-mvesuvio
  (package
    (name "python-mvesuvio")
    (version "0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mantidproject/vesuvio")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1drpz41dfqlfbx9jpsgig6hv52ylxs79ghzk2a7m6109vbawksvw"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f  ; tests require mantid
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-version
            (lambda _
              ;; versioningit needs git tags; set version via environment
              ;; variable and create _version.py directly.
              (mkdir-p "src/mvesuvio")
              (call-with-output-file "src/mvesuvio/_version.py"
                (lambda (port)
                  (format port "__version__ = \"~a\"~%" #$version))))))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-dill
           python-iminuit
           python-jacobi))
    (home-page "https://github.com/mantidproject/vesuvio")
    (synopsis "Analysis library for VESUVIO neutron spectrometer data")
    (description
     "MVesuvio provides optimized analysis procedures for neutron scattering
data from the VESUVIO spectrometer.  It is a script library meant to be
imported in Mantid Workbench's script editor (@code{import mvesuvio as mv}),
not a GUI application.")
    (license license:gpl3)))

(define-public python-physics-tenpy
  (package
    (name "python-physics-tenpy")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tenpy/tenpy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ycjxgvhqrn6qsjamxsyi8madinc49x2y5725k1k51qv24icbhr6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'build 'build-docs
            (lambda _
              (invoke "make" "-C" "doc" "html")))
          (add-after 'install 'install-docs
            (lambda _
              (copy-recursively
               "doc/sphinx_build/html"
               (string-append #$output:doc "/share/doc/"
                              #$name "-" #$version)))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools
           ;; [docbuild]
           pandoc
           python-pybtex
           python-sphinx
           python-sphinx-rtd-theme
           python-sphinxcontrib-bibtex
           python-matplotlib
           python-ipykernel
           python-nbsphinx
           python-sphinx-copybutton))
    (propagated-inputs
     (list python-numpy
           python-scipy
           ;; [optional]
           python-matplotlib
           python-h5py
           python-pyyaml
           python-psutil
           python-bottleneck))
    (outputs '("out" "doc"))
    (home-page "https://github.com/xtenpy/tenpy")
    (synopsis "Simulation of quantum many-body systems with tensor networks")
    (description
     "@acronym{TeNPy, Tensor Network Python} is a Python library for the
simulation of strongly correlated quantum systems with tensor networks.

The philosophy of this library is to get a new balance of a good readability
and usability for new-comers, and at the same time powerful algorithms and
fast development of new algorithms for experts.  For good readability, we
include an extensive documentation next to the code, both in Python doc
strings and separately as \"user guides\", as well as simple example codes and
even toy codes, which just demonstrate various algorithms (like TEBD and DMRG)
in ~100 lines per file.")
    (license license:asl2.0)))

(define-public python-pycifrw
  (package
    (name "python-pycifrw")
    (version "5.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jamesrhester/pycifrw")
              (commit (string-append "v" version))))
       (sha256
        (base32 "14qm472gzfblwph00vhv1fpyx0azfk4fba6fwzjh1z47pmapx7kg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 220 passed, 1 skipped, 5 deselected, 3 xfailed, 13752 warnings
      #:test-flags
      #~(list
         ;;  AssertionError: False is not true
         "--deselect=TestPyCIFRW.py::DDLmDicTestCase::testMandatory"
         "--deselect=TestPyCIFRW.py::DDLmDicTestCase::testProhibited"
         ;; AssertionError: assert '_atom_site.adp_type' ==
         ;; '_atom_site.ADP_type'
         "--deselect=TestPyCIFRW.py::DicStructureTestCase::testCatObj2"
         ;; KeyError: 'No such category,object in the dictionary: atom_site
         ;; matrix_beta'
         "--deselect=TestDrel.py::TestWithDict::test_fancy_packets"
         "--deselect=TestDrel.py::TestWithDict::testCaptures"
         "TestPyCIFRW.py"
         "TestDrel.py")
      #:phases
      #~(modify-phases %standard-phases
          ;; Steps are taken from project's .github/workflows/CI.yml file.
          (add-after 'unpack 'copy-dictionaries
            (lambda _
              (copy-recursively
               (string-append #$(this-package-native-input "cif-core")
                              "/share/cif-core")
               "tests/dictionaries")))
          (add-before 'build 'generate-sources
            (lambda _
              (invoke "make" "-C" "src" "package"))))))
    (native-inputs
     (list cif-core
           latex2html
           noweb
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-numpy
           python-prettytable
           python-ply))
    (home-page "https://github.com/jamesrhester/pycifrw")
    (synopsis "CIF file reader and writer")
    (description
     "PyCifRW provides support for reading and writing CIF (Crystallographic
Information File) format files.  CIF is the standard format for
crystallographic data exchange endorsed by the International Union of
Crystallography.")
    (license license:psfl)))

(define-public python-pyoncat
  (package
    (name "python-pyoncat")
    (version "2.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyoncat" version))
       (sha256
        (base32 "16lkpbkn7wyx8ag42sjmqm0c5acfs5dbglf3ahnfwpvcgcxj6jql"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f  ; no tests in sdist
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'fix-build-system
                 (lambda _
                   ;; Upstream uses the deprecated poetry.masonry.api build
                   ;; backend which requires the full poetry package.  Guix
                   ;; only has poetry-core, so switch to poetry.core.masonry.api.
                   (substitute* "pyproject.toml"
                     (("requires = \\[\"poetry\"\\]")
                      "requires = [\"poetry-core\"]")
                     (("build-backend = \"poetry\\.masonry\\.api\"")
                      "build-backend = \"poetry.core.masonry.api\"")))))))
    (native-inputs
     (list python-poetry-core))
    (propagated-inputs
     (list python-oauthlib
           python-requests
           python-requests-oauthlib))
    (home-page "https://oncat.ornl.gov")
    (synopsis "Python client for ONCat (ORNL Neutron Catalog)")
    (description
     "This package provides a Python client for ONCat, the Oak Ridge National
Laboratory Neutron Catalog.  ONCat is a data catalog service for neutron
scattering facilities.")
    (license license:expat)))

(define-public python-pyoncatqt
  (package
    (name "python-pyoncatqt")
    (version "1.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/neutrons/pyoncatqt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wdzff1jn2jv742qm7g728yzp7axgf7nrizm5hms2w796a1zdqwv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f  ; tests require mantid
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-version
            (lambda _
              ;; versioningit needs git tags; patch pyproject.toml to use
              ;; static version and create _version.py directly.
              (substitute* "pyproject.toml"
                (("dynamic = \\[\"version\"\\]")
                 (string-append "version = \"" #$version "\""))
                (("source = \"versioningit\"") "")
                (("\\[tool\\.hatch\\.build\\.hooks\\.versioningit-onbuild\\]")
                 "[tool.hatch.build.hooks.versioningit-onbuild]
enable-by-default = false"))
              (mkdir-p "src/pyoncatqt")
              (call-with-output-file "src/pyoncatqt/_version.py"
                (lambda (port)
                  (format port "__version__ = \"~a\"~%" #$version))))))))
    (native-inputs
     (list python-hatchling))
    (propagated-inputs
     (list python-oauthlib
           python-pyoncat
           python-qtpy))
    (home-page "https://github.com/neutrons/pyoncatqt")
    (synopsis "Qt GUI elements for ONCat authentication")
    (description
     "This package provides common Qt GUI elements for authenticating with
ONCat (ORNL Neutron Catalog), including login dialogs and session management
widgets.")
    (license license:gpl3)))

(define-public python-pystog
  (package
    (name "python-pystog")
    (version "0.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/neutrons/pystog")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dwljmyp083v5a189xzdxxsdkazh5bmbm2f2k79jp7lds0y8h9lg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-version
            (lambda _
              ;; versioningit needs git tags; patch pyproject.toml to use
              ;; static version and create _version.py directly.
              (substitute* "pyproject.toml"
                (("dynamic = \\[\"version\"\\]")
                 (string-append "version = \"" #$version "\""))
                (("source = \"versioningit\"") "")
                (("\\[tool\\.hatch\\.build\\.hooks\\.versioningit-onbuild\\]")
                 "[tool.hatch.build.hooks.versioningit-onbuild]
enable-by-default = false"))
              (mkdir-p "src/pystog")
              (call-with-output-file "src/pystog/_version.py"
                (lambda (port)
                  (format port "__version__ = \"~a\"~%" #$version))))))))
    (propagated-inputs
     (list python-h5py
           python-numpy))
    (native-inputs
     (list python-hatchling
           python-pytest))
    (home-page "https://github.com/neutrons/pystog")
    (synopsis "Total scattering function manipulator")
    (description
     "PyStoG is a Python package for converting between different total
scattering functions used in crystalline and amorphous materials research.
It handles reciprocal-space structure factors and real-space pair distribution
functions, performing Fourier transforms between them and applying filters to
remove spurious artifacts in the data.")
    (license license:gpl3+)))

(define-public python-quasielasticbayes
  (package
    (name "python-quasielasticbayes")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mantidproject/quasielasticbayes")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05va9qygw4a9app61spw6hqmbn9cq09w0dik9g6xvzpwcmfb7yx4"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:imported-modules (append %pyproject-build-system-modules
                                 %meson-build-system-modules)
      #:modules '((guix build meson-build-system)
                  ((guix build pyproject-build-system) #:prefix py:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'add-install-to-pythonpath
            (assoc-ref py:%standard-phases 'add-install-to-pythonpath))
          (add-after 'add-install-to-pythonpath 'check
            (lambda* (#:key tests? #:allow-other-keys)
              ((assoc-ref py:%standard-phases 'check)
               #:tests? tests?
               #:test-flags `("../source/src/quasielasticbayes/test")))))))
    (native-inputs
     (list gfortran
           python
           python-numpy
           python-pytest))
    (propagated-inputs
     (list python-numpy))
    (home-page "https://github.com/mantidproject/quasielasticbayes")
    (synopsis "Bayesian analysis for quasi-elastic neutron scattering")
    (description
     "This package provides Python wrappers for Fortran routines used to
perform Bayesian analysis on quasi-elastic neutron-scattering data.  The
original Fortran code was written by Dr. Devinder Sivia in the 1980s.")
    (license license:bsd-3)))

(define-public python-quickbayes
  (package
    (name "python-quickbayes")
    (version "1.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "quickbayes" version))
       (sha256
        (base32 "1w3w612cz92bkxjk2wyfcjf502vgp45ajpz92llk1d0z8q1pdn49"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Upstream runs two test configurations (see .github/workflows/run_tests.yml):
      ;; - without gofit: test/default and test/shared
      ;; - with gofit: test/gofit and test/shared
      ;; Since we have gofit, run the gofit configuration.
      #~(list "test/gofit" "test/shared")))
    (propagated-inputs
     (list python-joblib python-numpy python-scipy))
    (native-inputs
     (list python-hatchling python-pytest python-gofit))
    (home-page "https://quickbayes.readthedocs.io/")
    (synopsis "Bayesian analysis tools for neutron scattering")
    (description
     "QuickBayes provides Bayesian analysis tools for analyzing neutron
scattering data.  It is designed for use with the Mantid framework for
neutron and muon data analysis.")
    (license license:bsd-3)))

(define-public python-qutip
  (package
    (name "python-qutip")
    (version "5.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/qutip/qutip")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0srlw6f8bg6ynps8r827y75drygbx489lcj3ay8y2yim09w0is1i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Tests: 26944 passed, 205 skipped, 135 deselected,
      ;; 7 xfailed, 472 warnings.
      #:test-flags
      #~(list "-m" "not (flaky or slow)"
              ;; Ignoring very slow tests.
              "--ignore" "tests/solver/test_parallel.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-local-source
            (lambda _
              (copy-recursively "qutip/tests" "tests")
              (delete-file-recursively "qutip"))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-pytest-rerunfailures
           python-setuptools))
    (propagated-inputs
     (list python-numpy
           python-packaging
           python-scipy
           ;; [optional]
           python-cvxopt
           python-cvxpy
           python-loky
           python-mpi4py
           python-mpmath
           python-tqdm))
    (home-page "https://qutip.org")
    (synopsis "Quantum Toolbox in Python")
    (description
     "QuTiP is a library for simulating the dynamics of closed and open quantum
systems.  It aims to provide numerical simulations of a wide variety of quantum
mechanical problems, including those with Hamiltonians and/or collapse operators
with arbitrary time-dependence, commonly found in a wide range of physics
applications.")
    (license license:bsd-3)))

(define-public python-qutip-qip
  (package
    (name "python-qutip-qip")
    (version "0.4.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/qutip/qutip-qip")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12j97ap3k5xzg2j5g1slrka6qg00cxylbcamyzd1m7a4i10xilng"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-numpy
           python-packaging
           python-qutip
           python-scipy))
    (native-inputs
     (list python-matplotlib            ;For tests.
           python-packaging
           python-pytest
           python-setuptools))
    (home-page "https://github.com/qutip/qutip-qip")
    (synopsis "Quantum Information Processing package for QuTiP")
    (description
     "This is the QuTiP package for Quantum Information Processing.  Compared
to other libraries, QuTiP-QIP places stronger emphasis on the underlying physics
and seamless integration with QuTiP.

The package offers two approaches for simulating quantum circuits:

@itemize
@item A standard matrix-based approach for unitary evolution under quantum
gates.
@item A Pulse level approach to simulate Quantum Circuits on noisy Quantum
devices (e.g. Superconducting Qubits, Spin Chains) using QuTiP's open system
solvers.
@end itemize")
    (license license:bsd-3)))

(define-public python-qutip-qoc
  (package
    (name "python-qutip-qoc")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/qutip/qutip-qoc")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yqf9xm1x9fhxvy1iqgz02d6ycixxln2znbgl5r8sysrz9x422gs"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Skip tests for optional jax feature.
      #~(list "--ignore" "tests/test_jopt_open_system_bug.py")
      #:phases
      #~(modify-phases %standard-phases
          ;; Upstream forgot to update metadata
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "setup.cfg"
                (("numpy>=1.16.6,<2.0")
                 "numpy>=2.0.0")))))))
    (propagated-inputs
     (list python-numpy python-qutip-qtrl))
    (native-inputs
     (list python-cython
           python-jupytext
           python-nbconvert
           python-ipykernel
           python-nbclient
           python-pytest
           python-setuptools))
    (home-page "https://github.com/qutip/qutip-qoc")
    (synopsis "Quantum Optimal Control package for QuTiP")
    (description
     "@acronym{QOC, Quantum Optimal Control} enhances @code{qutip} by providing two
additional algorithms to optimize analytically defined control functions.  The first
one is an extension of @acronym{GOAT, Gradient Optimization of Analytic conTrols}.
The second one @acronym{JOPT, JAX Optimization Thechnique} leverages QuTiPs version 5
new diffrax abilities to directly calculate gradients of JAX defined control functions
using automatic differentiation.")
    (license license:bsd-3)))

(define-public python-qutip-qtrl
  (package
    (name "python-qutip-qtrl")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/qutip/qutip-qtrl")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0k2b6ai8zwp6y4i3004kz57b2rqjyq53cqy8jxpf382kzj9jgvf7"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-numpy python-qutip))
    (native-inputs (list python-cython python-pytest python-setuptools))
    (home-page "https://github.com/qutip/qutip-qtrl")
    (synopsis "Quantum optimal control basis package for QuTiP")
    (description
     "The @code{qutip-qtrl} package, QuTiP quantum optimal control, aims at providing
advanced tools for the optimal control of quantum devices.  Compared to other libraries
for quantum optimal control, @code{qutip-qtrl} puts additional emphasis on the physics
layer and the interaction with the QuTiP package.  The package offers support for both
the CRAB and GRAPE methods.")
    (license license:bsd-3)))

(define-public python-shiver
  (package
    (name "python-shiver")
    (version "1.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/neutrons/Shiver")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0imhv34vnqix1bqsvxb0d6xlfq2nrfy2374zb3974y1rz2d835p4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f  ; tests require mantid
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-version
            (lambda _
              ;; versioningit needs git tags; patch pyproject.toml to use
              ;; static version and create _version.py directly.
              (substitute* "pyproject.toml"
                (("dynamic = \\[\"version\"\\]")
                 (string-append "version = \"" #$version "\""))
                (("source = \"versioningit\"") "")
                (("\\[tool\\.hatch\\.build\\.hooks\\.versioningit-onbuild\\]")
                 "[tool.hatch.build.hooks.versioningit-onbuild]
enable-by-default = false"))
              (mkdir-p "src/shiver")
              (call-with-output-file "src/shiver/_version.py"
                (lambda (port)
                  (format port "__version__ = \"~a\"~%" #$version))))))))
    (native-inputs
     (list python-hatchling))
    (propagated-inputs
     (list python-configupdater
           python-pyoncatqt
           python-qtpy))
    (home-page "https://neutrons.github.io/Shiver/")
    (synopsis "Spectroscopy histogram visualizer for neutron event reduction")
    (description
     "Shiver (Spectroscopy Histogram Visualizer for Event Reduction) is a
desktop application for examining Time of Flight inelastic neutron data from
single crystal, direct geometry experiments.  It integrates with Mantid
Workbench and appears in the Interfaces menu when both packages are
installed.")
    (license license:gpl3)))

(define-public python-spglib
  (package
    (name "python-spglib")
    (version "2.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "spglib" version))
       (sha256
        (base32 "13wywaqig0bsk9rcl61cjp40075rgvyjaxlkacrpjnan9d1j98hj"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-numpy
           python-typing-extensions))   ;Python version <3.13
    (native-inputs
     (list python-pytest
           python-pyyaml
           python-scikit-build-core
           python-setuptools-scm))
    (home-page "https://spglib.readthedocs.io/en/latest/")
    (synopsis "Python bindings for spglib crystal symmetry library")
    (description
     "Spglib is a library for finding and handling crystal symmetries written
in C.  This package provides Python bindings for spglib, allowing Python
programs to find symmetry operations, identify space groups, and perform
other symmetry-related operations on crystal structures.")
    (license license:bsd-3)))

(define-public python-seekpath
  (package
    (name "python-seekpath")
    (version "2.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/giovannipizzi/seekpath")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1sn797h0gf6jzjhzq4mm8wyx0bp35m61c5pn7qipkgwz3lifz3fi"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-numpy
           python-scipy
           python-spglib))
    (native-inputs
     (list python-flit-core
           python-pytest))
    (home-page "https://github.com/giovannipizzi/seekpath")
    (synopsis "K-path finder for band structure calculations")
    (description
     "SeeK-path is a Python module to obtain band paths in the Brillouin zone
of crystal structures.  It automatically detects Bravais lattice types and
generates k-point labels and band paths following crystallographic
conventions.")
    (license license:expat)))

(define-public python-euphonic
  (package
    (name "python-euphonic")
    (version "2.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pace-neutrons/Euphonic")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g7w04bw3sj829k069mznfzj922dywgc2f5b2hahqlc3746x727x"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 7 failed, 1170 passed, 6 skipped, 837
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              ;; Failed: DID NOT WARN. No warnings of type (<class
              ;; 'UserWarning'>,) were emitted. Emitted warnings: [].
              #$@(map (lambda (test) (string-append "--deselect="
                                                    "tests_and_analysis/"
                                                    "test/euphonic_test/"
                                                    test))
                      (list
                       (string-append "test_qpoint_frequencies.py"
                                      "::TestQpointFrequenciesCalculateDosMap"
                                      "::test_calculate_dos_map")
                       (string-append "test_qpoint_frequencies.py"
                                      "::TestQpointFrequenciesGetDispersion"
                                      "::test_get_dispersion")
                       (string-append "test_structure_factor.py"
                                      "::TestStructureFactorCalculateSqwMap"
                                      "::test_calculate_sqw_map_with_0_"
                                      "inv_cm_bin_doesnt_emit_runtime_warn")
                       (string-append "test_util.py::TestGetQptLabels"
                                      "::test_get_qpt_labels")
                       (string-append "test_brille_interpolator.py"
                                      "::TestBrilleInterpolator"
                                      "CalculateQpointPhononModes"
                                      "::test_calculate_qpoint_phonon_modes")
                       (string-append "test_brille_interpolator.py"
                                      "::TestBrilleInterpolatorCreation"
                                      "::test_create_from_force_constants"))))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'fix-numpy-include
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((numpy (assoc-ref inputs "python-numpy"))
                     (site (site-packages inputs `(("out" . ,numpy)))))
                (substitute* "meson.build"
                  (("np_inc = include_directories\\(py\\.get_path\\('platlib'\\) / 'numpy/core/include'\\)")
                   (string-append "np_inc = include_directories('"
                                  numpy site "/numpy/core/include')"))))))
          (add-before 'check 'delete-source
            (lambda _
              (delete-file-recursively "euphonic"))))))
    (propagated-inputs
     (list python-numpy
           python-packaging
           python-pint
           python-scipy
           python-seekpath
           python-spglib
           python-threadpoolctl
           python-toolz
           python-typing-extensions
           ;; [optional]
           python-brille
           python-h5py
           python-matplotlib
           python-pyyaml))
    (native-inputs
     (list python-meson
           python-pytest
           python-pytest-lazy-fixtures
           python-pytest-mock
           python-pytest-xdist))
    (home-page "https://github.com/pace-neutrons/Euphonic")
    (synopsis "Phonon calculations for inelastic neutron scattering")
    (description
     "Euphonic is a Python package for calculating phonon bandstructures and
simulating inelastic neutron scattering (INS) from force constants.  It can
read output from CASTEP and Phonopy and calculate phonon frequencies,
eigenvectors, and structure factors.")
    (license license:gpl3+)))
