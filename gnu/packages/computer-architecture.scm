;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2026 Cayetano Santos <csantosb@disroot.org>
;;; Copyright © 2022-2023 Efraim Flashner <efraim@flashner.co.il>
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

(define-module (gnu packages computer-architecture)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system qt)
  #:use-module (guix build-system scons)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (gnu packages)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cpp)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages electronics)
  #:use-module (gnu packages engineering)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages image)
  #:use-module (gnu packages m4)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages protobuf)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages shells))

;;; Strongly based on package gem5 in channel
;; https://git.genenetwork.org/guix-bioinformatics
(define-public gem5
  (package
    (name "gem5")
    (version "26.0.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gem5/gem5")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pifdcnj5x6sbipsimim6fb79r4qr1bgrzxji605n9zb4spaqdip"))
       (snippet
        #~(begin
            (use-modules (guix build utils))
            ;; For reproducibility.
            (substitute* "src/base/date.cc"
              (("__DATE__") "\"1970-01-01\"")
              (("__TIME__") "\"00:00:00\""))
            ;; TODO: Unbundle systemc, libelf and googletest
            (delete-file-recursively "ext/ply") ;unbundling of python-ply
            ;; Unbundling of pybind11
            (delete-file-recursively "ext/pybind11")
            (substitute* "ext/sst/Makefile.linux"
              (("-I../../ext/pybind11/include/")
               "${shell pybind11-config --includes}"))
            (substitute* "SConstruct"
              ((".*pybind11.*") ""))))))
    (build-system scons-build-system)
    (arguments
     (list
      #:scons-flags #~(list "--verbose")
      #:build-targets #~(list "build/ALL/gem5.opt")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-source
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "SConstruct"
                ;; Force adding missing includes into the environment.
                (("main\\.Append\\(CPPPATH=\\[Dir\\('" all)
                 (string-append
                  all (assoc-ref inputs "capstone") "/include')])\n"
                  all (assoc-ref inputs "hdf5") "/include')])\n"
                  all (assoc-ref inputs "kernel-headers") "/include')])\n"
                  all (assoc-ref inputs "libpng") "/include')])\n"
                  all (assoc-ref inputs "protobuf") "/include')])\n"
                  all (assoc-ref inputs "pybind11") "/include')])\n"
                  all (assoc-ref inputs "zlib") "/include')])\n"
                  all)))
              (substitute* "ext/libelf/SConscript"
                (("m4env\\.Tool" all)
                 (string-append
                  "m4env.Append(CPPPATH=[Dir('"
                  (assoc-ref inputs "kernel-headers")
                  "/include')])\n"
                  all)))
              (substitute* "ext/libelf/native-elf-format"
                (("cc") #$(cc-for-target)))))
          ;; This uses the cached results from the previous 'build phase.
          ;; Move to after 'install and delete build dir first?
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys #:rest args)
              (when tests?
                (apply (assoc-ref %standard-phases 'build)
                       #:build-targets '("build/ALL/unittests.opt")
                       args))))
          (replace 'install
            (lambda _
              (let* ((bin (string-append #$output "/bin/")))
                (mkdir-p bin)
                (install-file "build/ALL/gem5.opt" bin)
                (install-file "build/ALL/gem5py" bin)
                (install-file "build/ALL/gem5py_m5" bin)
                (copy-recursively
                 "configs"
                 (string-append #$output"/share/gem5/configs")))))
          (add-after 'install 'wrap-binaries
            (lambda _
              (for-each
               (lambda (file)
                 (wrap-program file
                   `("GUIX_PYTHONPATH" ":" prefix
                     (,(getenv "GUIX_PYTHONPATH")))))
               (find-files (string-append #$output "/bin"))))))))
    (inputs
     (list capstone
           gperftools
           hdf5
           libpng
           protobuf-6
           pybind11
           python
           python-ply
           python-pydot
           zlib))
    (native-inputs
     (list boost
           m4
           tcsh
           perl
           python-minimal-wrapper
           pkg-config))
    (home-page "http://gem5.org/")
    (synopsis "Modular platform for computer-system architecture research")
    (description "The gem5 simulator is a modular platform for computer-system
architecture research, encompassing system-level architecture as well as
processor microarchitecture.")
    (license license:bsd-3)))

(define-public ripes
  (package
    (name "ripes")
    (version "2.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mortbopet/Ripes")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mfcbjd59mdp5rlhvi98il7q2d64hj697gv3zikpk7ggzk1g1ma6"))))
    (build-system qt-build-system)
    (arguments
     (list
      #:qtbase qtbase                   ;for Qt6
      #:configure-flags
      #~(list (string-append "-DCMAKE_CXX_FLAGS=-I"
                             #$(this-package-input "libelfin")
                             "/include/libelfin/"
                             " -I"
                             #$(this-package-native-input "cereal")
                             "/include/cereal/"
                             " -I"
                             #$(this-package-native-input "signals")
                             " -I"
                             #$(this-package-native-input "magic-enum")
                             "/include/")
              (string-append "-DCMAKE_LIBRARY_PATH="
                             #$(this-package-input "libelfin")
                             "/lib/")
              "-DRIPES_BUILD_VERILATOR_PROCESSORS=ON"
              "-DRIPES_BUILD_TESTS=ON")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-tests
            (lambda _
              (substitute* "test/CMakeLists.txt"
                ;; Fails with "Compared values are not the same"
                (("create_qtest\\(tst_riscv\\)") "")
                ;; Fails with "Internal test error"
                (("create_qtest\\(tst_reverse\\)") ""))))
          (add-after 'unpack 'patch-sources
            (lambda _
              (substitute* (list "src/isa/rvisainfo_common.h"
                                 "src/isa/rv32isainfo.h"
                                 "src/isa/mipsisainfo_common.h"
                                 "src/loaddialog.cpp"
                                 "src/elfinfostrings.h")
                (("#include \"elfio/elf_types.hpp\"")
                 ;; ELFIO types are now placed in "ELFIO" namespace.
                 (string-append "#include \"elfio/elf_types.hpp\"\n"
                                "using namespace ELFIO;\n")))
              (substitute* "src/cli/programutilities.cpp"
                ;; ELFIO reader sections are now wrapped in "std::unique_ptr"
                ;; so we need to un-wrap it and pass a regular pointer to
                ;; "symbol_section_accessor symbols".
                (("symbol_section_accessor symbols\\(reader, elfSection\\)")
                 (string-append
                  "symbol_section_accessor symbols"
                  "(reader, elfSection.get())")))))
          (add-after 'unpack 'unbundle-external-dependencies
            (lambda _
              (substitute* "external/CMakeLists.txt"
                (("FetchContent_MakeAvailable\\(libelfin\\)") "")
                (("FetchContent_MakeAvailable\\(ELFIO\\)") ""))
              (substitute* "CMakeLists.txt"
                ;; Honor the Guix-provided flags.
                (("set\\(CMAKE_CXX_FLAGS \"")
                 "set(CMAKE_CXX_FLAGS \"${CMAKE_CXX_FLAGS} "))
              (substitute* (list "src/CMakeLists.txt"
                                 "src/cli/CMakeLists.txt"
                                 "src/isa/CMakeLists.txt")
                (("elfio::elfio") ""))
              (substitute* "src/processors/RISC-V/rv5mc/rv5mc_control.h"
                (("magic_enum/magic_enum\\.hpp") "magic_enum.hpp"))
              (copy-recursively #$(package-source vsrtl)
                                "external/VSRTL/")
              ;; Unbundle dependencies of VSRTL.
              (substitute*
                  "external/VSRTL/include/VSRTL/interface/vsrtl_binutils.h"
                (("magic_enum/magic_enum\\.hpp") "magic_enum.hpp"))
              (substitute* "external/VSRTL/src/graphics/CMakeLists.txt"
                (("cereal") ""))
              (substitute* "external/VSRTL/CMakeLists.txt"
                ;; Honor the Guix-provided flags.
                (("set\\(CMAKE_CXX_FLAGS \"")
                 "set(CMAKE_CXX_FLAGS \"${CMAKE_CXX_FLAGS} ")
                (("FetchContent_MakeAvailable\\(cereal\\)")
                 "")
                (("FetchContent_MakeAvailable\\(magic-enum\\)")
                 "find_package(magic_enum REQUIRED)")
                (("FetchContent_Populate\\(signals\\)")
                 ""))))
          (add-before 'configure 'set-envs
            (lambda* (#:key inputs #:allow-other-keys)
              (setenv "VERILATOR_ROOT" #$(this-package-input "verilator"))))
          (replace 'check             ;as for .github/workflows/test.yml
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (for-each
                 (lambda (f) (invoke f))
                 (filter executable-file? (find-files "test" "tst_")))))))))
    (native-inputs
     (list cereal
           elfio
           magic-enum
           perl
           pkg-config
           python-minimal-wrapper
           signals
           vsrtl))
    (inputs
     (list libelfin qtsvg qtcharts verilator))
    (home-page "https://github.com/mortbopet/Ripes/")
    (synopsis "Visual computer architecture editor for RISC-V")
    (description
     "Ripes is a visual computer architecture simulator and assembly code
editor built for the RISC-V instruction set architecture.")
    (license license:expat)))
