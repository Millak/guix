;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2017, 2019 Leo Famulari <leo@famulari.name>
;;; Copyright © 2018 Christopher Baines <mail@cbaines.net>
;;; Copyright © 2018 Pierre Neidhardt <mail@ambrevar.xyz>
;;; Copyright © 2018 Pierre-Antoine Rouby <pierre-antoine.rouby@inria.fr>
;;; Copyright © 2019 Brian Leung <bkleung89@gmail.com>
;;; Copyright © 2019 Vagrant Cascadian <vagrant@debian.org>
;;; Copyright © 2020 Jakub Kądziołka <kuba@kadziolka.net>
;;; Copyright © 2020 Joseph LaFreniere <joseph@lafreniere.xyz>
;;; Copyright © 2020 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2020 Ryan Prior <rprior@protonmail.com>
;;; Copyright © 2020, 2022 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2021 Guillaume Le Vaillant <glv@posteo.net>
;;; Copyright © 2021 Sarah Morgensen <iskarian@mgsn.dev>
;;; Copyright © 2021 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2022 ( <paren@disroot.org>
;;; Copyright © 2023 Benjamin <benjamin@uvy.fr>
;;; Copyright © 2023 Felix Lechner <felix.lechner@lease-up.com>
;;; Copyright © 2023 Fries <fries1234@protonmail.com>
;;; Copyright © 2023 Hilton Chain <hako@ultrarare.space>
;;; Copyright © 2023 Katherine Cox-Buday <cox.katherine.e@gmail.com>
;;; Copyright © 2024 Artyom V. Poptsov <poptsov.artyom@gmail.com>
;;; Copyright © 2024 Greg Hogan <code@greghogan.com>
;;; Copyright © 2024 Herman Rimm <herman@rimm.ee>
;;; Copyright © 2024 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2024 Troy Figiel <troy@troyfigiel.com>
;;; Copyright © 2024 Roman Scherer <roman@burningswell.com>
;;; Copyright © 2025 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2025 Patrick Norton <patrick.147.norton@gmail.com>
;;; Copyright © 2026 Carlos Durán Domínguez <wurt@wurt.eu>
;;; Copyright © 2026 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2026 Nikita Alkhovik <forgoty13@gmail.com>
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

;;; Commentary:
;;;
;;; Golang packages providing tools to unit-test, mock, assert, and lint
;;; processes for the Golang itself. They may provide executables and
;;; libraries, for which there are marked sections.
;;;
;;; Please: Try to add new module packages in alphabetic order.
;;;
;;; Code:

(define-module (gnu packages golang-check)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix build-system go)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix utils)
  #:use-module (gnu packages)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages golang-build)
  #:use-module (gnu packages golang-xyz)
  #:use-module (gnu packages version-control))


;;;
;;; Libraries:
;;;

(define-public go-4d63-com-gocheckcompilerdirectives
  (package
    (name "go-4d63-com-gocheckcompilerdirectives")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url
               "https://github.com/leighmcculloch/gocheckcompilerdirectives")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d6l2240nj88gxnf3vyf489347zbyj261ngnp5446nw2jy1gb52j"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "4d63.com/gocheckcompilerdirectives"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://4d63.com/gocheckcompilerdirectives")
    (synopsis "Check if Golang compiler directives are valid")
    (description
     "This package provides a linter that checks that Golang compiler
directives (@code{//go:} comments) are valid and catches easy mistakes.")
    (license license:expat)))

(define-public go-4d63-com-gochecknoglobals
  (package
    (name "go-4d63-com-gochecknoglobals")
    (version "0.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/leighmcculloch/gochecknoglobals")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1w1wjcs95rylrx3wrza3fgnbbfil7fiw5z2r62zd7k6hg3rk6c8s"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "4d63.com/gochecknoglobals"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://4d63.com/gochecknoglobals")
    (synopsis "Check that no global variables are present in Golang code")
    (description
     "This package provides a linter that checks that no globals are present
in Golang code.")
    (license license:expat)))

(define-public go-atomicgo-dev-assert
  (package
    (name "go-atomicgo-dev-assert")
    (version "0.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/atomicgo/assert")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ra5bx3w6vynwbxgsz5knibk2xwmfi6654fsi29zsmk77f39g8vv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "atomicgo.dev/assert"))
    (home-page "https://atomicgo.dev/assert")
    (synopsis "Go package with tons of assertions")
    (description
     "Package assert provides obj set of assertion functions.  Every assertion
function returns obj boolean.  This package does not integrate into the
testing package automatically and requires to check the returning boolean
value and call @code{t.Fatal()} if the assertion fails.")
    (license license:expat)))

(define-public go-code-pfad-fr-check
  (package
    (name "go-code-pfad-fr-check")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://codeberg.org/pfad.fr/check.git")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "025hhqb1z6ry8j4jgj4clab34nryyn1k89343bxz33pfy30gwhp6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "code.pfad.fr/check"))
    (home-page "https://code.pfad.fr/check")
    (synopsis "Minimal Go assertion package")
    (description "Package check is a minimalist Go assertion package.")
    (license license:cc0)))

(define-public go-git-sr-ht-nelsam-correct
  (package
    (name "go-git-sr-ht-nelsam-correct")
    (version "0.1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.sr.ht/~nelsam/correct")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05vbvqplniz7jqigh24z4j3ph51iy7zsqs90acah17a4n453s22y"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      ;; Cycles with github.com/poy/onpar, and git.sr.ht/~nelsam/hel
      #:tests? #f
      #:import-path "git.sr.ht/~nelsam/correct"))
    (propagated-inputs
     (list go-github-com-fatih-color
           go-golang-org-x-exp))
    (home-page "https://git.sr.ht/~nelsam/correct")
    (synopsis "Assertions for Golang")
    (description
     "Correct is a collection of assertion libraries for Golang, intended to be
used together.  It tries not to strictly enforce that, though - most of
correct should be customizable either by changing some options or by using
only some sub-packages of correct.")
    (license license:mpl2.0)))

(define-public go-git-sr-ht-nelsam-hel
  (package
    (name "go-git-sr-ht-nelsam-hel")
    (version "0.10.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.sr.ht/~nelsam/hel")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "090rb4vrm4zyq3zs5qgrzz1xd5vnp0cbxrih2bw353b5l74fcvfr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "git.sr.ht/~nelsam/hel"))
    (native-inputs
     (list go-github-com-spf13-cobra ;for CLI
           go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-git-sr-ht-nelsam-correct
           go-github-com-fatih-color
           go-github-com-google-uuid
           go-github-com-poy-onpar
           go-golang-org-x-tools))
    (home-page "https://git.sr.ht/~nelsam/hel")
    (synopsis "Mock generator for Golang")
    (description
     "In Norse mythology, Hel cares for the souls of people who didn't die in
battle.  This little tool cares for mock implementations of interface types.")
    (license license:mpl2.0)))

(define-public go-github-com-4meepo-tagalign
  (package
    (name "go-github-com-4meepo-tagalign")
    (version "1.4.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/4meepo/tagalign")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kp2b2cbkydvripdd58vz6mrvgvkwx1m0rmmhvxjg6qlzr373dbd"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/4meepo/tagalign"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-alfatraining-structtag go-golang-org-x-tools))
    (home-page "https://github.com/4meepo/tagalign")
    (synopsis "Tag aligner and sorter for Go")
    (description
     "This package is used to align and sort tags in Go structs.")
    (license license:expat)))

(define-public go-github-com-abirdcfly-dupword
  (package
    (name "go-github-com-abirdcfly-dupword")
    (version "0.1.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Abirdcfly/dupword")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "040n1qlzjqnmkdh8h0mqp8h7svlvrrhqxbk3piw3dj4dsbpwrsm0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/Abirdcfly/dupword"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/Abirdcfly/dupword")
    (synopsis "Analyzer for duplicate words in Golang source code")
    (description
     "This package defines an analyzer that checks for duplicate words in the
source code.")
    (license license:expat)))

(define-public go-github-com-adalogics-go-fuzz-headers
  (package
    (name "go-github-com-adalogics-go-fuzz-headers")
    (version "0.0.0-20240806141605-e8a1dd7889d6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/AdaLogics/go-fuzz-headers")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "161wky8n1zszn34zgh837lpk6q3cabfhzavv1qyzd0qybmq1n7g2"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/AdaLogics/go-fuzz-headers"))
    (home-page "https://github.com/AdaLogics/go-fuzz-headers")
    (synopsis "Helper functions for Go fuzzing")
    (description
     "This project provides various helper functions for @url{Go fuzzing,
https://go.dev/doc/security/fuzz/}.  It is mostly used in combination with
@url{https://github.com/dvyukov/go-fuzz, go-fuzz}, but compatibility with
fuzzing in the standard library will also be supported.  Any coverage guided
fuzzing engine that provides an array or slice of bytes can be used with
go-fuzz-headers.")
    (license license:asl2.0)))

(define-public go-github-com-adamkorcz-go-118-fuzz-build
  (package
    (name "go-github-com-adamkorcz-go-118-fuzz-build")
    (version "0.0.0-20250520111509-a70c2aa677fa")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/AdamKorcz/go-118-fuzz-build")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1523sncv9q82abhhmixj27l1frxw1srkkzv7nfsfmkhp9wgdn9b3"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/AdamKorcz/go-118-fuzz-build"))
    (propagated-inputs
     (list go-github-com-adalogics-go-fuzz-headers
           go-golang-org-x-tools))
    (home-page "https://github.com/AdamKorcz/go-118-fuzz-build")
    (synopsis "Fuzzy testing for Golang")
    (description
     "This package implements a tool to compile native Golang fuzzers to
@code{libFuzzer} fuzzers.")
    (license license:asl2.0)))

(define-public go-github-com-alecthomas-assert-v2
  (package
    (name "go-github-com-alecthomas-assert-v2")
    (version "2.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/alecthomas/assert")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05jak1v9s2wrwrn6ar0s4388f7qg15q0qfmhfcswgl88720196z3"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/alecthomas/assert/v2"))
    (propagated-inputs
     (list go-github-com-alecthomas-repr
           go-github-com-hexops-gotextdiff))
    (home-page "https://github.com/alecthomas/assert/")
    (synopsis "Go assertion library")
    (description "Assertion library that:
@itemize
@item makes spotting differences in equality much easier
@item uses repr and diffmatchpatch to display structural differences in colour
@item aborts tests on first assertion failure
@end itemize")
    (license license:expat)))

(define-public go-github-com-alecthomas-go-check-sumtype
  (package
    (name "go-github-com-alecthomas-go-check-sumtype")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alecthomas/go-check-sumtype")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p9ym0mm0ii1b4kmm8fd5dxwmvlhqfwggg9bxa2x1d3z8rcijdyl"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-skip" "TestExpectFindings/with_alias")
      #:import-path "github.com/alecthomas/go-check-sumtype"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/alecthomas/go-check-sumtype")
    (synopsis "Utility for exhaustiveness checks on Go sum types")
    (description
     "This package provides a simple utility for running exhaustiveness checks
on type switch statements.  Exhaustiveness checks are only run on interfaces
that are declared to be sum types.")
    (license (list license:unlicense license:expat))))

(define-public go-github-com-alexkohler-nakedret-v2
  (package
    (name "go-github-com-alexkohler-nakedret-v2")
    (version "2.0.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alexkohler/nakedret")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "133is8lffzldmxlybnp7xcnixl6k9lps6r4dp4qwrlvhnmsd2cca"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/alexkohler/nakedret/v2"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/alexkohler/nakedret")
    (synopsis "Go static analysis tool for naked returns")
    (description
     "This package is a Go static analysis tool to find naked returns in
functions greater than a specified function length.")
    (license license:expat)))

(define-public go-github-com-alexkohler-prealloc
  (package
    (name "go-github-com-alexkohler-prealloc")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alexkohler/prealloc")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "011i8yqzyjgwj17k44xvvg4bxfv8z20s0416r2d3yf4s3wqqygpq"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/alexkohler/prealloc"))
    (home-page "https://github.com/alexkohler/prealloc")
    (synopsis "Find slice declarations that could be preallocated")
    (description
     "This package is a Go static analysis tool to find slice declarations
that could potentially be preallocated.")
    (license license:expat)))

(define-public go-github-com-alingse-asasalint
  (package
    (name "go-github-com-alingse-asasalint")
    (version "0.0.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alingse/asasalint")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1avz33cx3gcpps26rxijv7ic0njfmsdkbcp2mqg5yxhdcpq57s0q"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/alingse/asasalint"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/alingse/asasalint")
    (synopsis "Lint pass any slice as any in variadic function")
    (description
     "Golang linter, lint that pass any slice as any in variadic function.")
    (license license:expat)))

(define-public go-github-com-alfatraining-structtag
  (package
    (name "go-github-com-alfatraining-structtag")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alfatraining/structtag")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fihck1bz7nr9dh7vb0b7n53cp9zcl62f8rlazsbpbgzhwa0cnwn"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/alfatraining/structtag"))
    (home-page "https://github.com/alfatraining/structtag")
    (synopsis "Library for parsing struct tags in Go")
    (description
     "This package is a library for parsing struct tags in Go during static
analysis.  It is designed to provide a simple API for parsing struct field
tags in Go code.  This fork focuses exclusively on @strong{reading struct
tags} and is not intended for modifying or rewriting them.  It also drops
support for accessing the options of a struct tag individually.")
    (license license:bsd-3)))

(define-public go-github-com-andreyvit-diff
  (package
    (name "go-github-com-andreyvit-diff")
    (version "0.0.0-20170406064948-c7f18ee00883")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/andreyvit/diff")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s4qjkxig5yqahpzfl4xqh4kzi9mymdpkzq6kj3f4dr5dl3hlynr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/andreyvit/diff"))
    (propagated-inputs
     (list go-github-com-sergi-go-diff))
    (home-page "https://github.com/andreyvit/diff")
    (synopsis "Diffing strings in tests")
    (description
     "This package provides a quick and easy string diffing functions based on
github.com/sergi/go-diff, mainly for diffing strings in tests.")
    (license license:expat)))

(define-public go-github-com-antonboom-errname
  (package
    (name "go-github-com-antonboom-errname")
    (version "1.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Antonboom/errname")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0y52kvm8clfa2adlhxy9sn5gwvj7m1m2q7zqa7wn6k4yi6w7x804"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/Antonboom/errname"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/Antonboom/errname")
    (synopsis "Go linter for sentinel errors")
    (description
     "This package provides a linter that checks that sentinel errors are
prefixed with the @code{Err} and error types are suffixed with the
@code{Error} or @code{Errors}.")
    (license license:expat)))

(define-public go-github-com-antonboom-nilnil
  (package
    (name "go-github-com-antonboom-nilnil")
    (version "1.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Antonboom/nilnil")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07afwnsihaixckhyc02zwwrd66f6fwb19dhskziniwfa0mamm1ny"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/Antonboom/nilnil"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/Antonboom/nilnil")
    (synopsis "Go linter for return values")
    (description
     "This package provides a linter that checks that there is no simultaneous
return of @code{nil} error and an invalid value.")
    (license license:expat)))

(define-public go-github-com-antonboom-testifylint
  (package
    (name "go-github-com-antonboom-testifylint")
    (version "1.6.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Antonboom/testifylint")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0329i4h4kk3802p7a8mr7cgi84ndr6wbk5q2af2ld8gck5jwh9mc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-skip" "TestTestifyLint_NotDefaultCases")
      #:import-path "github.com/Antonboom/testifylint"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/Antonboom/testifylint")
    (synopsis "Go linter for stretchr/testify")
    (description
     "This package provides a linter that checks usage of
@url{https://github.com/stretchr/testify}.")
    (license license:expat)))

(define-public go-github-com-ashanbrown-forbidigo
  (package
    (name "go-github-com-ashanbrown-forbidigo")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ashanbrown/forbidigo")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wkyxs5v4xwvm2163isz8rrgdj0l18rrx1sj9ai5kx50fvslq299"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ashanbrown/forbidigo"))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-github-com-stretchr-testify
           go-golang-org-x-tools
           go-gopkg-in-yaml-v2))
    (home-page "https://github.com/ashanbrown/forbidigo")
    (synopsis "Go static analysis tool for identifiers")
    (description
     "This package is a Go static analysis tool to forbid use of particular
identifiers.")
    (license license:asl2.0)))

(define-public go-github-com-ashanbrown-makezero
  (package
    (name "go-github-com-ashanbrown-makezero")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ashanbrown/makezero")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "050l5jdv9z6xjy6ycqnn8qsabqs9s4v1p35ii2gilfbam8vvczh5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ashanbrown/makezero"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/ashanbrown/makezero")
    (synopsis "Go static analysis tool for slices")
    (description
     "This package is a Go static analysis tool to find slice declarations
that are not initialized with zero length and are later used with append.")
    (license license:asl2.0)))

;; XXX: Not maintained project: This repository has been archived by the owner
;; on May 18, 2023. It is now read-only.  Consider to remove when nothing
;; depends on it.
(define-public go-github-com-benbjohnson-clock
  (package
    (name "go-github-com-benbjohnson-clock")
    (version "1.3.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/benbjohnson/clock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p7n09pywqra21l981fbkma9vzsyf31pbvw6xg5r4hp8h8scf955"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/benbjohnson/clock"))
    (home-page "https://github.com/benbjohnson/clock")
    (synopsis "Small library for mocking time in Go")
    (description
     "@code{clock} is a small library for mocking time in Go.  It provides an
interface around the standard library's @code{time} package so that the
application can use the realtime clock while tests can use the mock clock.")
    (license license:expat)))

(define-public go-github-com-bitfield-gotestdox
  (package
    (name "go-github-com-bitfield-gotestdox")
    (version "0.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bitfield/gotestdox")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1n9y3l4jga1wfha82pklh2llggf2z2r2v64vaq3xz1vj35mq4cgk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bitfield/gotestdox"))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-github-com-rogpeppe-go-internal))
    (propagated-inputs
     (list go-github-com-fatih-color
           go-github-com-mattn-go-isatty
           go-golang-org-x-text))
    (home-page "https://github.com/bitfield/gotestdox")
    (synopsis "Format Go test results as readable documentation")
    (description
     "This package implements a functionality to run tests and report the
results, converting test names WrittenInCamelCase into ordinary sentences.")
    (license license:expat)))

(define-public go-github-com-bkielbasa-cyclop
  (package
    (name "go-github-com-bkielbasa-cyclop")
    (version "1.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bkielbasa/cyclop")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "003zndl40qcl58lcjdippbvc3sx9v6dr3qzp9g1503zm4zqyhj12"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Function main is undeclared in the main package
      #:skip-build? #t
      #:import-path "github.com/bkielbasa/cyclop"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/bkielbasa/cyclop")
    (synopsis "Cyclomatic complexity calculator for Go")
    (description
     "Cyclop calculates cyclomatic complexities of functions in Go source
code.")
    (license license:expat)))

(define-public go-github-com-blizzy78-varnamelen
  (package
    (name "go-github-com-blizzy78-varnamelen")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/blizzy78/varnamelen")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06nbhc7dywax5fgky3jbb3yn51vifpinz9prl15h88nkny7w1q6k"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/blizzy78/varnamelen"))
    (propagated-inputs (list go-github-com-matryer-is go-golang-org-x-tools))
    (home-page "https://github.com/blizzy78/varnamelen")
    (synopsis "Go analyzer checking variable name scoping")
    (description
     "Package varnamelen implements an analyzer checking that the length of a
variable's name matches its usage scope.")
    (license license:expat)))

(define-public go-github-com-bombsimon-wsl-v4
  (package
    (name "go-github-com-bombsimon-wsl-v4")
    (version "4.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bombsimon/wsl")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1c2m4y03p7zqdzspzs855aybmqb922lqlk81n93qzwncpwvfd9aa"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bombsimon/wsl/v4"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/bombsimon/wsl")
    (synopsis "Whitespace linter for Go")
    (description
     "This package provides a linter that enforces a very @strong{non
scientific} vision of how to make code more readable by enforcing empty lines
at the right places.")
    (license license:expat)))

(define-public go-github-com-bool64-dev
  (package
    (name "go-github-com-bool64-dev")
    (version "0.2.37")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bool64/dev")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "041ng9z0qbmbj0l7lpj55d681b7p35lrr8vcyv3iqc1m6jzqqg5q"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bool64/dev"))
    (home-page "https://github.com/bool64/dev")
    (synopsis "Go development helpers")
    (description
     "This package provides scripts and workflows to automate common routines
for Golang projects via modular Makefiles and GitHub Actions.")
    (license license:expat)))

(define-public go-github-com-bool64-shared
  (package
    (name "go-github-com-bool64-shared")
    (version "0.1.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bool64/shared")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01d6wpf06bwpb228ndgd02m7rn4ngprczvbq2c0wyajr9rhqxswx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bool64/shared"))
    (native-inputs
     (list go-github-com-bool64-dev
           go-github-com-stretchr-testify))
    (home-page "https://github.com/bool64/shared")
    (synopsis "Share variables between test helpers in Golang")
    (description
     "This package provides a contract to share variables between test helpers
in Golang.")
    (license license:expat)))

(define-public go-github-com-breml-bidichk
  (package
    (name "go-github-com-breml-bidichk")
    (version "0.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/breml/bidichk")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0nh1x1xg63d4ipcr0yh8nxjncj596pgzh08sb9dw1k0q6fjars2k"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/breml/bidichk"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/breml/bidichk")
    (synopsis "Go linter for dangerous unicode character sequences")
    (description
     "This package finds dangerous unicode character sequences in Go source
files.")
    (license license:expat)))

(define-public go-github-com-breml-errchkjson
  (package
    (name "go-github-com-breml-errchkjson")
    (version "0.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/breml/errchkjson")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pmg2j2zsd4ayylph2gnrpc6251jvnydpavxwplj4k2mlwf73xf3"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/breml/errchkjson"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/breml/errchkjson")
    (synopsis "Go linter to find places to omit error-checking")
    (description
     "This package defines an analyzer that finds places where it is safe to
omit checking the error returned from json.Marshal.")
    (license license:expat)))

(define-public go-github-com-bsm-ginkgo-v2
  (package
    (name "go-github-com-bsm-ginkgo-v2")
    (version "2.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bsm/ginkgo")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01k1j1bwdq23hs9zzbz9kdljvr6hzym53mqxh2gy0bz4lggcd6qs"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bsm/ginkgo/v2"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/bsm/ginkgo")
    (synopsis "Straight copy of Ginkgo library")
    (description
     "This package is a straight copy of the excellent
@url{http://onsi.github.io/ginkgo/, Ginkgo} library, stripped to the bare core
to be free of third-party dependencies.")
    (license license:expat)))

(define-public go-github-com-bsm-gomega
  (package
    (name "go-github-com-bsm-gomega")
    (version "1.27.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bsm/gomega")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0i7p85wsqv1j9aq052vdw006xq42n1rdgnk1lr6f5wnapwab2shz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bsm/gomega"))
    (home-page "https://github.com/bsm/gomega")
    (synopsis "Straight copy of Gomega library")
    (description
     "This is a straight copy of the excellent
@url{http://onsi.github.io/gomega/, Gomega} library, stripped to the bare core
to be free of third-party dependencies.")
    (license license:expat)))

(define-public go-github-com-caarlos0-testfs
  (package
    (name "go-github-com-caarlos0-testfs")
    (version "0.4.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/caarlos0/testfs")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0g7acw554f2d4y35qipdz5c627w83jxmq1z32d7nkpchzj0y7rf1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/caarlos0/testfs"))
    (home-page "https://github.com/caarlos0/testfs")
    (synopsis "Golang @code{fs.FS} implementation to be used inside tests")
    (description
     "Package testfs provides a simple @code{fs.FS} which is contained in a
test (using testing.TB's @code{TempDir}) and with a few helper methods.")
    (license license:expat)))

(define-public go-github-com-cheekybits-is
  (let ((commit "68e9c0620927fb5427fda3708222d0edee89eae9")
        (revision "0"))
    (package
      (name "go-github-com-cheekybits-is")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/cheekybits/is")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32
           "1mkbyzhwq3rby832ikq00nxv3jnckxsm3949wkxd8ya9js2jmg4d"))))
      (build-system go-build-system)
      (arguments
       (list
        #:import-path "github.com/cheekybits/is"
        #:test-flags #~(list "-vet=off")))
      (home-page "https://github.com/cheekybits/is")
      (synopsis "Mini testing helper for Go")
      (description "A mini testing helper for Go.

@itemize
@item It has a simple interface (@command{is.OK} and @command{is.Equal}).
@item It plugs into existing Go toolchain (uses @command{testing.T}).
@item It's obvious for newcomers.
@item It also gives you @command{is.Panic} and @command{is.PanicWith} helpers
- because testing panics is ugly.
@end itemize\n")
      (license license:expat))))

(define-public go-github-com-chzyer-test
  (package
    (name "go-github-com-chzyer-test")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/chzyer/test")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1axdlcnx2qjsn5wsr2pr1m0w0a8k4nk5kkrngh742fgh81vzzy8s"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Tests relating to a in-memory disk fail due to a Segfault see
      ;; <https://github.com/chzyer/test/issues/4>.
      #:tests? #f
      #:import-path "github.com/chzyer/test"))
    (propagated-inputs
     (list go-github-com-chzyer-logex))
    (home-page "https://github.com/chzyer/test")
    (synopsis "Testing library for Go")
    ;; Description is not provided, see
    ;; <https://github.com/chzyer/test/issues/3>.
    (description
     "A testing library for Go programs.")
    (license license:expat)))

(define-public go-github-com-cockroachdb-datadriven
  (package
    (name "go-github-com-cockroachdb-datadriven")
    (version "1.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cockroachdb/datadriven")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1h2dhm4g1n8ny71lm495l5l842lwq320la0q8b8zmr4w3s5nyk09"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/cockroachdb/datadriven"))
    (propagated-inputs
     (list go-github-com-pmezard-go-difflib))
    (home-page "https://github.com/cockroachdb/datadriven")
    (synopsis "Data-Driven Tests for Golang")
    (description
     "This package implements an extension of
@url{https://github.com/golang/go/wiki/TableDrivenTests, Table-Driven
Testing}.  Instead of building and iterating over a table in the test code,
the input is further separated into files (or inline strings).  For certain
classes of tests, this can significantly reduce the friction involved in
writing and reading these tests.")
    (license license:asl2.0)))

(define-public go-github-com-coder-quartz
  (package
    (name "go-github-com-coder-quartz")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/coder/quartz")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0k9l146rcz1bjg3jrbz8hy1xjrns8gl4diqzd2nsha1d56yysz6g"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/coder/quartz"))
    (home-page "https://github.com/coder/quartz")
    (synopsis "Golang time testing library for writing deterministic unit tests")
    (description
     "Package quartz is a library for testing time related code.  It exports
an interface Clock that mimics the standard library time package functions.
In production, an implementation that calls thru to the standard library is
used.  In testing, a Mock clock is used to precisely control and intercept
time functions.")
    (license license:cc0)))

(define-public go-github-com-corpix-uarand
  (package
    (name "go-github-com-corpix-uarand")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/corpix/uarand")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ad5k1h2qpam2cfalwkjigrwg1yc45dny10n08qmqix1gxyjillc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/corpix/uarand"))
    (native-inputs (list go-github-com-stretchr-testify))
    (home-page "https://github.com/corpix/uarand")
    (synopsis "Random user-agent generator for Golang")
    (description
     "This package implements a functionality to generate random user-agent
strings which may be used in mock tests.")
    (license license:unlicense)))

(define-public go-github-com-crossdock-crossdock-go
  (package
    (name "go-github-com-crossdock-crossdock-go")
    (version "0.0.0-20160816171116-049aabb0122b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/crossdock/crossdock-go")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kcz657q697dv5gw249j3v0d1n1c9kbkmc1aqylj9dg69z5850f2"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/crossdock/crossdock-go"
      #:test-flags #~(list "-vet=off")))
    (propagated-inputs
     (list go-github-com-davecgh-go-spew
           go-github-com-pmezard-go-difflib
           go-golang-org-x-net))
    (home-page "https://github.com/crossdock/crossdock-go")
    (synopsis "Go client for Crossdock")
    (description
     "Package crossdock implements the machinery for writing behaviors in a
way similar to unit tests.")
    (license license:expat)))

(define-public go-github-com-daixiang0-gci
  (package
    (name "go-github-com-daixiang0-gci")
    (version "0.13.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/daixiang0/gci")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vhnqisf6d706qvswccb0d7bkbl53lyi84f5sl3zyaf6yk8ml9dx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/daixiang0/gci"))
    (native-inputs
     (list go-github-com-stretchr-testify
           go-github-com-spf13-cobra))
    (propagated-inputs
     (list go-gopkg-in-yaml-v3
           go-golang-org-x-tools
           go-golang-org-x-sync
           go-golang-org-x-mod
           go-go-uber-org-zap
           go-github-com-pmezard-go-difflib
           go-github-com-hexops-gotextdiff))
    (home-page "https://github.com/daixiang0/gci")
    (synopsis "Tool to make Go import order deterministic")
    (description
     "This package provides a tool that controls Go package import order and
makes it always deterministic.")
    (license license:bsd-3)))

(define-public go-github-com-data-dog-go-sqlmock
  (package
    (name "go-github-com-data-dog-go-sqlmock")
    (version "1.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/DATA-DOG/go-sqlmock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vpvdx9hwmx9gm27aq5r5219xpaxz0gy4q1iqskk4saz05bspn0f"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/DATA-DOG/go-sqlmock"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (delete-file-recursively "examples")))))
      #:test-flags #~(list "-vet=off")))
    (propagated-inputs
     (list go-github-com-kisielk-sqlstruct))
    (home-page "https://github.com/DATA-DOG/go-sqlmock")
    (synopsis "SQL driver mock for Golang")
    (description
     "Package sqlmock is a mock library implementing sql driver.  Which has
one and only purpose - to simulate any sql driver behavior in tests, without
needing a real database connection.  It helps to maintain correct
@acronym{TDD, Test Driven Development} workflow.")
    (license license:bsd-3)))

(define-public go-github-com-davecgh-go-spew
  (package
    (name "go-github-com-davecgh-go-spew")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/davecgh/go-spew")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hka6hmyvp701adzag2g26cxdj47g21x6jz4sc6jjz1mn59d474y"))))
    (build-system go-build-system)
    (arguments
     '(#:unpack-path "github.com/davecgh/go-spew"
       #:import-path "github.com/davecgh/go-spew/spew"))
    (home-page "https://github.com/davecgh/go-spew")
    (synopsis "Deep pretty printer for Go data structures to aid in debugging")
    (description "Package @command{spew} implements a deep pretty printer
for Go data structures to aid in debugging.

A quick overview of the additional features spew provides over the built-in
printing facilities for Go data types are as follows:

@itemize
@item Pointers are dereferenced and followed.
@item Circular data structures are detected and handled properly.
@item Custom Stringer/error interfaces are optionally invoked, including on
unexported types.
@item Custom types which only implement the Stringer/error interfaces via a
pointer receiver are optionally invoked when passing non-pointer variables.
@item Byte arrays and slices are dumped like the hexdump -C command which
includes offsets, byte values in hex, and ASCII output (only when using Dump
style).
@end itemize")
    (license license:isc)))

(define-public go-github-com-denis-tingaikin-go-header
  (package
    (name "go-github-com-denis-tingaikin-go-header")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/denis-tingaikin/go-header")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qzy2ps59dzsdn4ny8x48k9d1kscpddjilkxra1w16npsvix6mcm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/denis-tingaikin/go-header"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-gopkg-in-yaml-v3))
    (home-page "https://github.com/denis-tingaikin/go-header")
    (synopsis "Go linter for copyright headers")
    (description
     "Simple Go source code linter providing checks for copyright headers.")
    (license license:gpl3)))

(define-public go-github-com-dgryski-go-ddmin
  (package
    (name "go-github-com-dgryski-go-ddmin")
    (version "0.0.0-20210904190556-96a6d69f1034")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dgryski/go-ddmin")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rgv4km7nffsjlyc4jkzy68mzhy38l7fdv7h5szv36wri7cx7n77"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dgryski/go-ddmin"))
    (home-page "https://github.com/dgryski/go-ddmin")
    (synopsis "Delta-minimization algorithm in Golang")
    (description
     "Package ddmin implements the
@url{https://users.cs.utah.edu/~regehr/papers/mintest.pdf, delta-minimization}
test minimization algorithm.")
    (license license:bsd-2)))

(define-public go-github-com-dnaeon-go-vcr
  (package
    (name "go-github-com-dnaeon-go-vcr")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dnaeon/go-vcr")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1aw8s3aljhw9vpzcf8m64r5yv5g0j09dky30shzxvpjwpl5yxhir"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "vendor")))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/dnaeon/go-vcr"))
    (propagated-inputs
     (list go-gopkg-in-yaml-v2))
    (home-page "https://github.com/dnaeon/go-vcr")
    (synopsis "Record and replay your HTTP interactions")
    (description
     "@@code{go-vcr} simplifies testing by recording your HTTP interactions
and replaying them in future runs in order to provide fast, deterministic and
accurate testing of your code.")
    (license license:bsd-2)))

(define-public go-github-com-dvyukov-go-fuzz
  (package
    (name "go-github-com-dvyukov-go-fuzz")
    (version "0.0.0-20240924070022-e577bee5275c")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dvyukov/go-fuzz")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07ckgxxphv0157g6gyganrinynvw43c3mvizagjbjm3q2blymfh3"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (for-each delete-file-recursively
                           (list "go-fuzz/vendor" "test/vendor"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:tests? #f
      #:import-path "github.com/dvyukov/go-fuzz"))
    (home-page "https://github.com/dvyukov/go-fuzz")
    (synopsis "Randomized testing for Golang")
    (description
     "Go-fuzz is a coverage-guided
@url{http://en.wikipedia.org/wiki/Fuzz_testing, fuzzing solution} for testing
of Go packages.  Fuzzing is mainly applicable to packages that parse complex
inputs (both text and binary), and is especially useful for hardening of
systems that parse inputs from potentially malicious users (e.g. anything
accepted over a network).")
    (license license:asl2.0)))

(define-public go-github-com-elgris-jsondiff
  (package
    (name "go-github-com-elgris-jsondiff")
    (version "0.0.0-20160530203242-765b5c24c302")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/elgris/jsondiff")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jm1q0s531hmkqdx8jqphfpmzysn44aphkpwlzqwp3hkz89g4d4q"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/elgris/jsondiff"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-mgutz-ansi))
    (home-page "https://github.com/elgris/jsondiff")
    (synopsis "JSON diff diagnostics for Golang")
    (description
     "This package provides a simple little tool that produces readable diff
of 2 JSON-able and convertible to @code{map[string]interface{}} objects.
Useful for diagnostics or debugging")
    (license license:expat)))

(define-public go-github-com-erikstmartin-go-testdb
  (package
    (name "go-github-com-erikstmartin-go-testdb")
    (version "0.0.0-20160219214506-8d10e4a1bae5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/erikstmartin/go-testdb")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fhrqcpv8x74qwxx9gpnhgqbz5wkp2bnsq92w418l1fnrgh4ppmq"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/erikstmartin/go-testdb"))
    (home-page "https://github.com/erikstmartin/go-testdb")
    (synopsis "Go framework for stubbing responses")
    (description
     "This package implements a framework for stubbing responses from Go's
@code{driver.Driver} interface.

This can be used to sit in place of your sql.Db so that you can stub responses
for sql calls, and remove database dependencies for your test suite.")
    (license license:bsd-2)))

(define-public go-github-com-felixge-fgprof
  (package
    (name "go-github-com-felixge-fgprof")
    (version "0.9.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/felixge/fgprof")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00h4kphvmbcdgad0wmqbaclc4a1pipdb55ay41mwh6cnkdjjvhp0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/felixge/fgprof"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-google-pprof))
    (home-page "https://github.com/felixge/fgprof")
    (synopsis "Sampling profiler for Golang")
    (description
     "@code{fgprof} is a sampling Go profiler providing analyze On-CPU as well
as @url{http://www.brendangregg.com/offcpuanalysis.html, Off-CPU} (e.g. I/O)
time together.

Go's builtin sampling CPU profiler can only show On-CPU time, but it's better
than fgprof at that.  Go also includes tracing profilers that can analyze I/O,
but they can't be combined with the CPU profiler.

fgprof is designed for analyzing applications with mixed I/O and CPU
workloads.  This kind of profiling is also known as wall-clock profiling.")
    (license license:expat)))

(define-public go-github-com-filecoin-project-go-clock
  (package
    (name "go-github-com-filecoin-project-go-clock")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/filecoin-project/go-clock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rk2m07z42g9dxxda9a14caskc01pqfhpkcy5lf161lh8d8wf8g6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/filecoin-project/go-clock"))
    (home-page "https://github.com/filecoin-project/go-clock")
    (synopsis "Mocking time in Go")
    (description
     "Clock is a small library for mocking time in Go.  It provides an
interface around the standard library's @url{https://pkg.go.dev/time, @code{
time}} package so that the application can use the realtime clock while tests
can use the mock clock.  This is a maintained fork of benbjohnson's
@url{https://github.com/benbjohnson/clock, clock} package.")
    (license license:expat)))

(define-public go-github-com-firefart-nonamedreturns
  (package
    (name "go-github-com-firefart-nonamedreturns")
    (version "1.0.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/firefart/nonamedreturns")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1y9dz8rkd55p1rkib4y3b0czs44c2bb1pmlr4k53ms1k8d9bjgwk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/firefart/nonamedreturns"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/firefart/nonamedreturns")
    (synopsis "Go linter to catch named returns")
    (description
     "This package provides a linter to find named returns in Go code.")
    (license license:gpl3)))

(define-public go-github-com-fortytw2-leaktest
  (package
    (name "go-github-com-fortytw2-leaktest")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fortytw2/leaktest")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0487zghyxqzk6zdbhd2j074pcc2l15l4sfg5clrjqwfbql7519wx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/fortytw2/leaktest"))
    (home-page "https://github.com/fortytw2/leaktest")
    (synopsis "Goroutine leak detector")
    (description
     "Refactored, tested variant of the goroutine leak detector found in both
@code{net/http} and the @code{cockroachdb} source tree.")
    (license license:bsd-3)))

;; XXX: The project looks like abandoned, see
;; <https://github.com/frankban/quicktest/issues/172>, remove when nothing
;; depends on it.
(define-public go-github-com-frankban-quicktest
  (package
    (name "go-github-com-frankban-quicktest")
    (version "1.14.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/frankban/quicktest")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gnh9v4cg39pw8y356299zhh5jmq2p4cf9945lfiqsjsk7h6ld70"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-skip" (string-join
                       (list "TestReportOutput"
                             "TestIndirectReportOutput"
                             "TestMultilineReportOutput"
                             "TestCmpReportOutput"
                             "TestTopLevelAssertReportOutput")
                       "|"))
      #:import-path "github.com/frankban/quicktest"))
    (propagated-inputs
     (list go-github-com-google-go-cmp
           go-github-com-kr-pretty))
    (home-page "https://github.com/frankban/quicktest")
    (synopsis "Quick helpers for testing Go applications")
    (description
     "Package quicktest provides a collection of Go helpers for writing
tests.")
    (license license:expat)))

(define-public go-github-com-fzipp-gocyclo
  (package
    (name "go-github-com-fzipp-gocyclo")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fzipp/gocyclo")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1w2h8qlifrskn8g8zcwb6banr9si0vck9y8irg1r51mc98cjv36l"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/fzipp/gocyclo"))
    (home-page "https://github.com/fzipp/gocyclo")
    (synopsis "Calculate cyclomatic complexity in Go")
    (description
     "This package calculates the cyclomatic complexities of functions and
methods in Go source code.")
    (license license:bsd-3)))

(define-public go-github-com-gdey-tbltest
  (package
    (name "go-github-com-gdey-tbltest")
    (version "0.0.0-20180914212833-1865222d591f")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gdey/tbltest")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14mfhhqd0qm0m9nhk02vrj31bjnspa7b0ijbmy0j3bhbkh66xbcs"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gdey/tbltest"))
    (home-page "https://github.com/gdey/tbltest")
    (synopsis "Table driven tests for Golang")
    (description
     "Package tbltest implements helper functions to help write table driven
tests.")
    (license license:expat)))

(define-public go-github-com-ghostiam-protogetter
  (package
    (name "go-github-com-ghostiam-protogetter")
    (version "0.3.20")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ghostiam/protogetter")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hap2ykmlnan5vz8sczdpiv93iidbgl13mlcdx468nhfprg2hbbm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ;"module lookup disabled by GOPROXY=off"
      #:import-path "github.com/ghostiam/protogetter"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-github-com-gobwas-glob))
    (home-page "https://github.com/ghostiam/protogetter")
    (synopsis "Protobuf Golang linter")
    (description
     "This package is a linter developed specifically for Go programmers
working with nested @code{protobuf} types.  It's designed to aid developers in
preventing invalid memory address or nil pointer dereference errors arising
from direct access of nested protobuf fields.

When working with protobuf, it's quite common to have complex structures where
a message field is contained within another message, which itself can be part
of another message, and so on. If these fields are accessed directly and some
field in the call chain will not be initialized, it can result in application
panic.

Protogetter addresses this issue by suggesting use of getter methods for field
access.")
    (license license:expat)))

(define-public go-github-com-gitleaks-go-gitdiff
  (package
    (name "go-github-com-gitleaks-go-gitdiff")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gitleaks/go-gitdiff")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fi4swcs2cis0rfdhlgzqcgx2l7xm9m1ablk28c0ziva8n2v9p7v"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/gitleaks/go-gitdiff"))
    (home-page "https://github.com/gitleaks/go-gitdiff")
    (synopsis "Diff parser and printer for Go")
    (description
     "This package provides a unified diff parser and printer for Go.  It's an
alternative fork of @url{https://github.com/bluekeyes/go-gitdiff}.")
    (license license:expat)))

(define-public go-github-com-gkampitakis-ciinfo
  (package
    (name "go-github-com-gkampitakis-ciinfo")
    (version "0.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gkampitakis/ciinfo")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14pkbqirxsp14lb7yazpqrvlhm26kc7pwn3ldi8wxnfzscqvhba9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gkampitakis/ciinfo"
      #:unpack-path "github.com/gkampitakis/ciinfo"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'generate-vendors-constants
            (lambda* (#:key unpack-path #:allow-other-keys)
              ;; Matches the "make compile-constants" body
              (with-directory-excursion (string-append "src/" unpack-path)
                (install-file "vendors.go" "compile-constants/")
                (substitute* "compile-constants/vendors.go"
                  (("ciinfo") "main"))))))))
    (home-page "https://github.com/gkampitakis/ciinfo")
    (synopsis "Get details about the current Continuous Integration environment")
    (description
     "This package provides @code{ciinfo}, a tool to get details about the
current Continuous Integration environment, including checking if running in a
CI system, which CI system, build id, and more.

This is a reimplementation of @uref{https://github.com/watson/ci-info,
ci-info} in Go.")
    (license license:expat)))

(define-public go-github-com-gkampitakis-go-snaps
  (package
    (name "go-github-com-gkampitakis-go-snaps")
    (version "0.5.23")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gkampitakis/go-snaps")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qa1vx4129bdlzwlk3lwy69cim0rmicqxfpbyk0payyin9flm1bs"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/gkampitakis/go-snaps"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; XXX: Diffs are not equal.
                       (list "TestDiff"
                             "TestMatchInlineSnapshot"
                             "TestMatchJSON"
                             "TestMatchSnapshot"
                             "TestMatchStandaloneJSON"
                             "TestMatchStandaloneSnapshot"
                             "TestMatchStandaloneYAML"
                             "TestMatchYAML"
                             "TestSummary")
                       "|"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (delete-file-recursively "examples")))))))
    (propagated-inputs
     (list go-github-com-gkampitakis-ciinfo
           go-github-com-goccy-go-yaml
           go-github-com-kr-pretty
           go-github-com-maruel-natural
           go-github-com-sergi-go-diff
           go-github-com-tidwall-gjson
           go-github-com-tidwall-pretty
           go-github-com-tidwall-sjson))
    (home-page "https://github.com/gkampitakis/go-snaps")
    (synopsis "Jest-like snapshot testing in Go")
    (description "go-snaps is a Go implementation of Jest snapshot testing.")
    (license license:expat)))

(define-public go-github-com-go-openapi-swag-jsonutils-fixtures-test
  (package
    (name "go-github-com-go-openapi-swag-jsonutils-fixtures-test")
    (version "0.27.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-openapi/swag")
              (commit (go-version->git-ref version
                                           #:subdir "jsonutils/fixtures_test"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rg5q7xif4gmhc99kkgvnz03d0d0z2vanyv8xa4myn6ykvacw458"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "jsonutils" "fixtures_test")
            (delete-all-but "." "jsonutils")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-openapi/swag/jsonutils/fixtures_test"
      #:unpack-path "github.com/go-openapi/swag"))
    (native-inputs
     (list go-github-com-go-openapi-testify-v2))
    (propagated-inputs
     (list go-github-com-go-openapi-testify-enable-yaml-v2
           go-go-yaml-in-yaml-v3))
    (home-page "https://github.com/go-openapi/swag")
    (synopsis "Test [Harness] utility for Go")
    (description
     "Package fixtures exposes a test @code{[Harness]} utility to test JSON
and YAML transformations.")
    (license license:asl2.0)))

(define-public go-github-com-go-openapi-testify-enable-yaml-v2
  (package
    (name "go-github-com-go-openapi-testify-enable-yaml-v2")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-openapi/testify")
              (commit (go-version->git-ref version #:subdir "enable/yaml"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1702hvh77sxzzdq1syyr4b0w3n5zfl87fz8krl2yrlb7d7zximgf"))
       (modules '((guix build utils)))
       (snippet
        ;; It's a helper for go-build-system to compile import-path and
        ;; unpack-path when it struggles to find module.
        #~(begin
            (mkdir "enable/yaml/v2")
            (for-each (lambda (f)
                        (rename-file f (string-append "enable/yaml/v2/" (basename f))))
                      (find-files  "./enable/yaml"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-openapi/testify/enable/yaml/v2"
      #:unpack-path "github.com/go-openapi/testify"))
    (propagated-inputs
     (list go-go-yaml-in-yaml-v3))
    (home-page "https://github.com/go-openapi/testify")
    (synopsis "[YAMLEq] capability in Go testify module")
    (description
     "Package yaml enables the
@url{https://pkg.go.dev/github.com/go-openapi/testify/v2/assert#YAMLEq,
YAMLEq} capability in testify.")
    (license license:asl2.0)))

(define-public go-github-com-go-openapi-testify-v2
  (package
    (name "go-github-com-go-openapi-testify-v2")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-openapi/testify")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1702hvh77sxzzdq1syyr4b0w3n5zfl87fz8krl2yrlb7d7zximgf"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            (for-each delete-file-recursively
                      (list "codegen"
                            "enable/colors"
                            "enable/yaml"
                            "hack/migrate-testify"
                            "internal/testintegration"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-openapi/testify/v2"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "GODEBUG" "asynctimerchan=0"))))))
    (home-page "https://github.com/go-openapi/testify")
    (synopsis "Zero-dependency assertions library for Go")
    (description
     "This is alternative implementation of @code{stretchr/testify} Go test
library with zero dependencies which is 95% compatible with it.")
    (license license:asl2.0)))

(define-public go-github-com-go-playground-assert-v2
  (package
    (name "go-github-com-go-playground-assert-v2")
    (version "2.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-playground/assert")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13mb07dxhcy9ydqbracnrpfj682g6sazjpm56yrlbn2jc1yfy44c"))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/go-playground/assert/v2"))
    (home-page "https://github.com/go-playground/assert")
    (synopsis "Basic assertion library used alongside native Go testing")
    (description
     "This package provides basic assertions along with building blocks for
custom assertions to be used alongside native Go testing.")
    (license license:expat)))

(define-public go-github-com-go-playground-validator-v10
  (package
    (name "go-github-com-go-playground-validator-v10")
    (version "10.23.0")
    (home-page "https://github.com/go-playground/validator")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/go-playground/validator")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1frr06zq7fimmfjv9nac2cx9gclydbay0smn2h78znsbrylfhcmz"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Tests on non-x86_64 architectures are not well supported upstream.
      ;;
      ;; Most of them fail with error like: Error:Field validation for
      ;; 'IsColor' failed on the 'iscolor' tag.
      #:tests? (target-x86-64?)
      #:import-path "github.com/go-playground/validator/v10"))
    (native-inputs
     (list go-github-com-go-playground-assert-v2))
    (propagated-inputs
     (list go-github-com-gabriel-vasile-mimetype
           go-github-com-go-playground-locales
           go-github-com-go-playground-universal-translator
           go-github-com-leodido-go-urn
           go-golang-org-x-crypto
           go-golang-org-x-text))
    (synopsis "Validator for structs and individual fields based on tags")
    (description
     "This package implements value validations for structs and individual
fields based on tags.  It has the following unique features:

@itemize
@item Cross Field and Cross Struct validations by using validation tags or
custom validators
@item Slice, Array and Map diving, which allows any or all levels of a
multidimensional field to be validated
@item Ability to dive into both map keys and values for validation
@item Handles type interface by determining it's underlying type prior to
validation
@item Handles custom field types such as sql driver
@uref{https://golang.org/src/database/sql/driver/types.go?s=1210:1293#L29,
Valuer}
@item Alias validation tags, which allows for mapping of several validations
to a single tag for easier defining of validations on structs
@item Extraction of custom defined Field Name e.g. can specify to extract the
JSON name while validating and have it available in the resulting FieldError
@item Customizable i18n aware error messages.
@item Default validator for the @uref{https://github.com/gin-gonic/gin, gin}
web framework
@end itemize")
    (license license:expat)))

(define-public go-github-com-go-quicktest-qt
  (package
    (name "go-github-com-go-quicktest-qt")
    (version "1.101.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/go-quicktest/qt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mc10cszgm760aw82jyrgvld5dqcfnrsjy9zx1dzf9px34d8vlgx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-quicktest/qt"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; Tests failing with assertion error or could not find
                       ;; test files.
                       (list "TestReportOutput"
                             "TestIndirectReportOutput"
                             "TestMultilineReportOutput"
                             "TestCmpReportOutput"
                             "TestTopLevelAssertReportOutput")
                       "|"))))
    (propagated-inputs
     (list go-github-com-google-go-cmp
           go-github-com-kr-pretty))
    (home-page "https://github.com/go-quicktest/qt")
    (synopsis "Qt: quicker Go tests")
    (description
     "Package qt implements assertions and other helpers wrapped around the
standard library's testing types.")
    (license license:expat)))

(define-public go-github-com-go-test-deep
  (package
    (name "go-github-com-go-test-deep")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/go-test/deep")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vjzmd4gc3zr9hlpzhhq4g1d0k6rbhply10vdl49gvir4dzmzzrl"))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/go-test/deep"))
    (home-page "https://github.com/go-test/deep")
    (synopsis "Human-friendly deep variable equality in Go")
    (description
     "The deep package provides the deep.Equal function which is like
reflect.DeepEqual but returns a list of differences.  This is helpful
when comparing complex types like structures and maps.")
    (license license:expat)))

(define-public go-github-com-go-testfixtures-testfixtures-v3
  (package
    (name "go-github-com-go-testfixtures-testfixtures-v3")
    (version "3.19.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-testfixtures/testfixtures")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "104nfwnv61cvidnvbddvaanwc9pd5a1iybdras4rrrpsdvnksrzs"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - github.com/go-testfixtures/testfixtures/cmd/testfixtures/v3
            ;; - github.com/go-testfixtures/testfixtures/dbtests/v3
            (delete-file-recursively "cmd")
            (delete-file-recursively "dbtests")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-testfixtures/testfixtures/v3"))
    (propagated-inputs
     (list go-github-com-goccy-go-yaml
           go-golang-org-x-sync))
    (home-page "https://github.com/go-testfixtures/testfixtures")
    (synopsis "Ruby on Rails like test fixtures for Go")
    (description
     "This package mimics the
@url{http://guides.rubyonrails.org/testing.html#the-test-database, Ruby on
Rails' way} of writing tests for database applications, where sample data is
kept in fixtures files.  Before the execution of every test, the test database
is cleaned and the fixture data is loaded into the database.")
    (license license:expat)))

(define-public go-github-com-go-xmlfmt-xmlfmt
  (package
    (name "go-github-com-go-xmlfmt-xmlfmt")
    (version "1.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-xmlfmt/xmlfmt")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1cglrwmpg0lb7cnyvdz8js52h07rcvka7y9abksk9p5ajxj5rp1s"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-xmlfmt/xmlfmt"))
    (home-page "https://github.com/go-xmlfmt/xmlfmt")
    (synopsis "Go XML Formatter")
    (description
     "The Go XML Formatter, xmlfmt, will format the XML string in a readable way.")
    (license license:expat)))

;; XXX: This repository has been archived by the owner
;; on May 9, 2021. It is now read-only. It's only used
;; by go-github-com-golang-gddo. Consider to remove when nothing
;; depends on it.
(define-public go-github-com-golang-lint
  (package
    (name "go-github-com-golang-lint")
    (version "0.0.0-20210508222113-6edffad5e616")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golang/lint")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1n7lrr3282q3li4f06afms444qy13rfd316za0drqihakwyki2jk"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (substitute* (find-files "." "\\.go$")
              ;; Module name has not been changed after been mirrored upstream.
              (("golang.org/x/lint") "github.com/golang/lint"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/golang/lint"))
    (propagated-inputs (list go-golang-org-x-tools))
    (home-page "https://github.com/golang/lint")
    (synopsis "Source code of a linter for Golang")
    (description "This package provides the source code of a linter for Golang.")
    (license license:bsd-3)))

(define-public go-github-com-golang-mock
  (package
    (name "go-github-com-golang-mock")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golang/mock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hara8j0x431njjhqxfrg1png7xa1gbrpwza6ya4mwlx76hppap4"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/golang/mock"
      #:phases
      #~(modify-phases %standard-phases
          ;; XXX: Workaround for go-build-system's lack of Go modules
          ;; support.
          (delete 'build)
          (replace 'check
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (when tests?
                (with-directory-excursion (string-append "src/" import-path)
                  (invoke "go" "test" "-v"
                          ;; Network access required
                          "-skip" "TestFileParser|TestImportsOfFile"
                          "./..."))))))))
    (propagated-inputs
     (list go-golang-org-x-tools go-golang-org-x-mod))
    (home-page "https://github.com/golang/mock")
    (synopsis "Mocking framework for Golang")
    (description
     "gomock is a mocking framework for the @url{http://golang.org/,Go
programming language}.  It integrates well with Go's built-in @code{testing}
package, but can be used in other contexts too.")
    (license license:asl2.0)))

(define-public go-github-com-golangci-dupl
  (package
    (name "go-github-com-golangci-dupl")
    (version "0.0.0-20250308024227-f665c8d69b32")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/golangci/dupl")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "015b6848qrkfm6wblysrqslw0hmyn4hnssm8la6h4fyl5ay4c60f"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/golangci/dupl"))
    (home-page "https://github.com/golangci/dupl")
    (synopsis "Go tool for finding code clones")
    (description
     "@strong{dupl} is a tool written in Go for finding code clones.  So far
it can find clones only in the Go source files.  The method uses suffix tree
for serialized ASTs.  It ignores values of AST nodes.  It just operates with
their types (e.g. @code{if a == 13 {}} and @code{if x == 100 {}} are
considered the same provided it exceeds the minimal token sequence size).")
    (license license:expat)))

(define-public go-github-com-golangci-gofmt
  (package
    (name "go-github-com-golangci-gofmt")
    (properties '((commit . "e84e05053792206a61ddc23292559a6b1c4bfe40")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260820135601-e84e05053792")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/golangci/gofmt")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1241nvw7kmxsfghvgq4lygy2ndygjcpb1b0wwq0shi06yjdqnghl"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/golangci/gofmt"
      #:test-flags #~(list "-skip" "TestGenerated")))
    (propagated-inputs
     (list go-golang-org-x-sync
           go-github-com-rogpeppe-go-internal))
    (home-page "https://github.com/golangci/gofmt")
    (synopsis "Hard fork of default Go linter")
    (description
     "This package is a hard fork of @code{gofmt}, the default Go linter.")
    (license license:bsd-3)))

(define-public go-github-com-golangci-misspell
  (package
    (name "go-github-com-golangci-misspell")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/golangci/misspell")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10xafzq5pi3w5vxsg4x3nc57nm93ax3c73md5vc34jwl23zs5klp"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/golangci/misspell"))
    (propagated-inputs (list go-github-com-gobwas-glob))
    (home-page "https://github.com/golangci/misspell")
    (synopsis "Correct commonly-misspelled words in Go")
    (description
     "Package misspell corrects commonly misspelled English words in source
files.")
    (license license:expat)))

(define-public go-github-com-golangci-revgrep
  (package
    (name "go-github-com-golangci-revgrep")
    (version "0.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/golangci/revgrep")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gfz8rl17nxvlawx50xq3kys2wmy5m7hginniakir7frrwfjy8xa"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ;no version control repository found
      #:import-path "github.com/golangci/revgrep"))
    (home-page "https://github.com/golangci/revgrep")
    (synopsis "Filter static analysis tools to lines changed")
    (description
     "This package filters static analysis tools to only lines changed based
on a commit reference.")
    (license license:asl2.0)))

(define-public go-github-com-golangci-unconvert
  (package
    (name "go-github-com-golangci-unconvert")
    (version "0.0.0-20250410112200-a129a6e6413e")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/golangci/unconvert")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yzr2mdlbs8r8d31k3rj5f65igz37d71s9bdcjsl60zxrgy5wchb"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ;unnecessary conversion
      #:import-path "github.com/golangci/unconvert"))
    (propagated-inputs (list go-golang-org-x-tools go-golang-org-x-text))
    (home-page "https://github.com/golangci/unconvert")
    (synopsis "Remove redundant type conversions")
    (description
     "This package removes redundant type conversions from Go packages. This
is an alternaitve fork of @url{https://github.com/mdempsky/unconvert}.")
    (license license:bsd-3)))

(define-public go-github-com-golangplus-fmt
  (package
    (name "go-github-com-golangplus-fmt")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golangplus/fmt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07d5kxz0f8ss3v46y0c8jg02sagi0wlaaijhjzzp0r462jyzqii7"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ; failing with new Golang compiler.
      #:import-path "github.com/golangplus/fmt"))
    (home-page "https://github.com/golangplus/fmt")
    (synopsis "Additions to Go's standard @code{fmt} package")
    (description
     "This package provides additions to Go's stdlib @code{fmt}.")
    (license license:bsd-3)))

(define-public go-github-com-golangplus-testing
  (package
    (name "go-github-com-golangplus-testing")
    (version "1.0.0")
    (home-page "https://github.com/golangplus/testing")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a29m4zplf9m14k74lrb55dids2l17vx28sv0g3y3qcv1xygksiv"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/golangplus/testing"))
    (native-inputs
     (list go-github-com-golangplus-bytes-bootstrap))
    (propagated-inputs
     (list go-github-com-golangplus-fmt))
    (synopsis "Additions to Go's standard testing package")
    (description "This package provides additions to Go's stdlib testing.")
    (license license:bsd-3)))

(define-public go-github-com-golangplus-testing-bootstrap
  (hidden-package
   (package
     (inherit go-github-com-golangplus-testing)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "github.com/golangplus/testing"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-github-com-google-gofuzz
  (package
    (name "go-github-com-google-gofuzz")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/gofuzz")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19bykk6y9d1ivylxchkx1r1d02xrh3wfvvd02zvr5qv5ippv78ag"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/google/gofuzz"
      ;; Tests fail on 32bit
      #:tests? (target-64bit?)
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/google/gofuzz")
    (synopsis "Fuzz testing library for Go")
    (description
     "Gofuzz is a library for populationg Go objects with random values for
the purpose of fuzz testing.")
    (license license:asl2.0)))

;; XXX: Placing to (gnu package profiling) creates some failing cycles.
(define-public go-github-com-google-pprof
  (package
    (name "go-github-com-google-pprof")
    (version "0.0.0-20250317173921-a4b03ec1a45e")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/pprof")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a9kp4clk1ar6nqi5bj6ix7ip99y97x6ls60xs1hbq89aaj811j3"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ; source only package
      #:import-path "github.com/google/pprof"
      #:phases
      #~(modify-phases %standard-phases
          ;; To make this package smaller to use as a library where just
          ;; source is required.
          (delete 'build))))
    (propagated-inputs
     (list go-github-com-chzyer-readline
           go-github-com-ianlancetaylor-demangle
           go-golang-org-x-sys))
    (home-page "https://github.com/google/pprof")
    (synopsis "Visualization and analysis of profiling data")
    (description
     "@code{pprof} is a tool for visualization and analysis of profiling data.

It reads a collection of profiling samples in profile.proto format and
generates reports to visualize and help analyze the data.  It can generate
both text and graphical reports (through the use of the dot visualization
package).")
    (license (list
              ;; For go code: LICENSE
              license:asl2.0
              ;; For svgpan: third_party/svgpan/LICENSE
              ;; original source <https://code.google.com/archive/p/svgpan/>.
              license:bsd-3
              ;; For d3flamegraph: third_party/d3flamegraph/D3_LICENSE
              ;;
              ;; Bundle of d3-flame-graph and d3-selection JavaScript library
              ;; (NPM) <https://www.npmjs.com/package/d3-flame-graph> and
              ;; <https://www.npmjs.com/package/d3-selection>.
              license:asl2.0 ; for bundle and d3-flame-graph
              license:isc    ; for d3-selection
              ))))

(define-public go-github-com-gostaticanalysis-analysisutil
  (package
    (name "go-github-com-gostaticanalysis-analysisutil")
    (version "0.7.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gostaticanalysis/analysisutil")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1sysaa03zh6glmy1rkym3n3zg78i9s39jgw0mgla30mzc05x8fj8"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;fail with "analyzer <> is undocumented"
      #:import-path "github.com/gostaticanalysis/analysisutil"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-golang-org-x-tools-go-packages-packagestest
           go-github-com-gostaticanalysis-comment))
    (home-page "https://github.com/gostaticanalysis/analysisutil")
    (synopsis "Utilities for x/tools/go/analysis package")
    (description
     "This package provides utilities for the @code{x/tools/go/analysis}
package.")
    (license license:expat)))

(define-public go-github-com-gostaticanalysis-comment
  (package
    (name "go-github-com-gostaticanalysis-comment")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gostaticanalysis/comment")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01ffgmqkya8hkgjvj2isyd6i9gbvhihfdn87hkxd4g866x8q9al5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-vet=off"
              "-skip" (string-join
                       ;; Analyze: invalid analyzer name ""
                       (list "Test_Maps_Ignore/notignore"
                             "Test_Maps_Ignore/ignore"
                             "Test_Maps_Ignore/havecomment")
                       "|"))
      #:import-path "github.com/gostaticanalysis/comment"))
    (native-inputs
     (list go-github-com-gostaticanalysis-testutil
           go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/gostaticanalysis/comment")
    (synopsis "Go static analysis utilities for CommentMap")
    (description
     "This package provides utilities for
@url{https://golang.org/pkg/go/ast/CommentMap, @code{ast.CommentMap}}.")
    (license license:expat)))

(define-public go-github-com-gostaticanalysis-forcetypeassert
  (package
    (name "go-github-com-gostaticanalysis-forcetypeassert")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gostaticanalysis/forcetypeassert")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jk82yxfmv3mjqhdkml1qrhjh8c59k42azpsi5s61v9ivbqgrhyc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gostaticanalysis/forcetypeassert"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/gostaticanalysis/forcetypeassert")
    (synopsis "Linter for forcing type assertions")
    (description
     "This package finds type assertions which are forced with no check for if
the assertion failed.")
    (license license:expat)))

(define-public go-github-com-gostaticanalysis-nilerr
  (package
    (name "go-github-com-gostaticanalysis-nilerr")
    (version "0.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gostaticanalysis/nilerr")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pqxh7zq0vy8g2i1ascalsswmlacsc5ilyg44r9l18h64lvbmyi1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gostaticanalysis/nilerr"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-github-com-gostaticanalysis-comment))
    (home-page "https://github.com/gostaticanalysis/nilerr")
    (synopsis "Linter for bad err-nil checks")
    (description
     "This package finds code that returns nil in an @code{if err != nil}
check.")
    (license license:expat)))

(define-public go-github-com-gostaticanalysis-testutil
  (package
    (name "go-github-com-gostaticanalysis-testutil")
    (version "0.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gostaticanalysis/testutil")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d11p832jc252c92s5k9jrmmhlbsynrmn6nk1f4g1i2vdmwakgff"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      ;; modules disabled by GO111MODULE=off
      #~(list "-skip" "TestWithModules_LineComment|TestIssue00023")
      #:import-path "github.com/gostaticanalysis/testutil"))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-github-com-newmo-oss-gotestingmock))
    (propagated-inputs
     (list go-github-com-josharian-txtarfs
           go-github-com-otiai10-copy
           go-github-com-tenntenn-golden
           go-github-com-tenntenn-modver
           go-github-com-tenntenn-text-transform
           go-golang-org-x-mod
           go-golang-org-x-text
           go-golang-org-x-tools))
    (home-page "https://github.com/gostaticanalysis/testutil")
    (synopsis "Utilities for test of static analysis tools")
    (description
     "This package provides utilities for test of static analysis tools.")
    (license license:expat)))

(define-public go-github-com-h2non-gock
  (package
    (name "go-github-com-h2non-gock")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/h2non/gock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w6gmhyqbgf3xq8km3wip61j5y56nwxkny06rkhmvn6a3s5qkshv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/h2non/gock"
      ;; want: (context.deadlineExceededError) context deadline exceeded
      #:test-flags #~(list "-skip" "TestResponderPreExpiredContext")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (delete-file-recursively "_examples")))))))
    (propagated-inputs
     (list go-github-com-h2non-parth
           go-github-com-nbio-st))
    (home-page "https://github.com/h2non/gock")
    (synopsis "HTTP traffic mocking and testing for Go")
    (description
     "Versatile HTTP mocking made easy in @url{https://golang.org, Go} that
works with any @code{net/http} based stdlib implementation.  Inspired by the
Node @code{nock} library, it has features like:
@itemize
@item Simple and expressive API
@item Semantic API DSL for declarative HTTP mock declarations
@item Built-in helpers for easy JSON/XML mocking
@item Supports persistent and volatile TTL-limited mocks
@item Full regular expressions capable HTTP request mock matching
@item Designed for both testing and runtime scenarios
@item Match request by method, URL params, headers and bodies
@item Extensible and pluggable HTTP matching rules
@item Ability to switch between mock and real networking modes
@item Ability to filter/map HTTP requests for accurate mock matching
@item Supports map and filters to handle mocks easily
@item Wide compatible HTTP interceptor using @code{http.RoundTripper} interface
@item Works with any @code{net/http} compatible client, such as @code{gentleman}
@item Network timeout/cancellation delay simulation
@item Extensible and hackable API
@end itemize")
    (license license:expat)))

(define-public go-github-com-hexops-autogold
  (package
    (name "go-github-com-hexops-autogold")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hexops/autogold")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jw94j1h4n836j91r3l0mq4g4jr15sna4qgmkxi6jg7ah2pd4l0r"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/hexops/autogold"))
    (propagated-inputs
     (list go-github-com-fatih-color
           go-github-com-hexops-gotextdiff
           go-github-com-hexops-valast
           go-github-com-nightlyone-lockfile
           go-golang-org-x-tools))
    (home-page "https://github.com/hexops/autogold")
    (synopsis "Automatically update Go tests")
    (description
     "Package autogold makes @code{go test -update} automatically update Go
tests (golden files and Go values in e.g. @code{foo_test.go}).")
    (license (list license:asl2.0 license:expat))))

(define-public go-github-com-hexops-autogold-v2
  (package
    (inherit go-github-com-hexops-autogold)
    (name "go-github-com-hexops-autogold-v2")
    (version "2.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hexops/autogold")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0wgn8c5zkpdx3w0lki6bij8zfdvj0vjy5vnc2zrh6ks0k30dh47f"))))
    (arguments
     (list
      #:import-path "github.com/hexops/autogold/v2"))))

(define-public go-github-com-hexops-gotextdiff
  (package
    (name "go-github-com-hexops-gotextdiff")
    (version "1.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hexops/gotextdiff")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vgq6w0cfhr76qlczgm5khsj1wnjkva0vhkh3qspaa1nkfw3jny1"))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/hexops/gotextdiff"))
    (home-page "https://github.com/hexops/gotextdiff")
    (synopsis "Unified text diffing in Go")
    (description
     "This package provides a library to generate unified diffs.")
    (license license:bsd-3)))

(define-public go-github-com-hexops-valast
  (package
    (name "go-github-com-hexops-valast")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hexops/valast")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pn08if4zz7gm0g4l9wsg1psqkbqa9i0g5wnba7jr2c23253xplf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;cycles with go-github-com-hexops-autogold
      #:import-path "github.com/hexops/valast"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-mvdan-cc-gofumpt))
    (home-page "https://github.com/hexops/valast")
    (synopsis "Convert Go values to their AST")
    (description
     "This package implements a functionality to converts Go values at runtime
into their @@code{go/ast} equivalent,which may be used in debugging and
testing, as a more comprehensive and configurable version of the @code{fmt}
package's @code{%+v} and @code{%#v} formatting directives. It is similar to
e.g. @code{repr} in Python.")
    ;; Dual license.
    (license (list license:asl2.0
                   license:expat))))

(define-public go-github-com-huandu-go-assert
  (package
    (name "go-github-com-huandu-go-assert")
    (version "1.1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/huandu/go-assert")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a6plaj8vjwszflkvqvk3d37sszbqjpd7i85ddn704f1bpxn67nf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/huandu/go-assert"))
    (propagated-inputs
     (list go-github-com-davecgh-go-spew))
    (home-page "https://github.com/huandu/go-assert")
    (synopsis "Assert macros for Go")
    (description
     "Thip package provides a way to assert expression and output useful
contextual information automatically when a case fails.")
    (license license:expat)))

(define-public go-github-com-hydrogen18-memlistener
  (package
    (name "go-github-com-hydrogen18-memlistener")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hydrogen18/memlistener")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "088zv1sqxw50x95xh7n7b5s4h32mry6myx559jjl1h11h9h7szwg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/hydrogen18/memlistener"))
    (home-page "https://github.com/hydrogen18/memlistener")
    (synopsis "In memory listener for testing socket and HTTP servers in Golang")
    (description
     "This package implements a functionality for testing socket and HTTP
servers in Golang.")
    (license license:bsd-3)))

(define-public go-github-com-icrowley-fake
  (package
    (name "go-github-com-icrowley-fake")
    (version "0.0.0-20240710202011-f797eb4a99c0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/icrowley/fake")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1zb2rdck6fwjw1ib7k6gm9d9mnsig4cr2807k7v5z6nwqka1pcw1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/icrowley/fake"))
    (propagated-inputs
     (list go-github-com-corpix-uarand))
    (home-page "https://github.com/icrowley/fake")
    (synopsis "Fake data generator for Golang")
    (description
     "Package fake is the fake data generatror for go (Golang), heavily
inspired by forgery and @url{https://github.com/ffaker/ffaker,ffaker} Ruby
gems.")
    (license license:expat)))

(define-public go-github-com-jackc-fake
  (package
    (inherit go-github-com-icrowley-fake)
    (name "go-github-com-jackc-fake")
    (version "0.0.0-20150926172116-812a484cc733")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jackc/fake")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f32qgzhx7pl3s0g4v916z21kfyh5v1dv28aakxisiw23936wf68"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Module name has not been changed after been forked upstream.
            (substitute* (find-files "." "\\.go$")
              (("github.com/icrowley/fake") "github.com/jackc/fake"))))))
    (arguments
     (list
      #:import-path "github.com/jackc/fake"))
    (home-page "https://github.com/jackc/fake")
    (description
     "This package is an alternative fork of @url{github.com/icrowley/fake}
used in go-github-com-jackc-pgx.")
    (license license:expat)))

(define-public go-github-com-jackc-pgmock
  (package
    (name "go-github-com-jackc-pgmock")
    (version "0.0.0-20210724152146-4ad1a8207f65")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jackc/pgmock")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "189hp5fkvavwgg7z0z9b9xj88ypsphvb7s4dpwa5aj42jm39nqha"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jackc/pgmock"))
    (native-inputs
     (list go-github-com-jackc-pgconn-bootstrap
           go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-jackc-pgproto3-v2))
    (home-page "https://github.com/jackc/pgmock")
    (synopsis "PostgreSQL server mocking library")
    (description
     "This package implements a functionality to mock a PostgreSQL server.")
    (license license:expat)))

(define-public go-github-com-jackc-pgmock-bootstrap
  (hidden-package
   (package
     (inherit go-github-com-jackc-pgmock)
     (arguments
      (list #:tests? #f
            #:import-path "github.com/jackc/pgmock"
            #:phases
            #~(modify-phases %standard-phases
                (delete 'build))))
      (native-inputs '()))))

(define-public go-github-com-jacobsa-oglematchers
  (package
    (name "go-github-com-jacobsa-oglematchers")
    (version "0.0.0-20150720000706-141901ea67cd")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jacobsa/oglematchers")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09ff5x6vbhd9zl1z4yzyk573ifh16rry38q1rx986kbz4hqkmniq"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/jacobsa/oglematchers"
       ;; break loop with with go-github-com-jacobsa-ogletest
       #:tests? #f))
    (home-page "https://github.com/jacobsa/oglematchers")
    (synopsis "Matchers for Go testing framework")
    (description
     "Package oglematchers provides a set of matchers useful in a testing or
mocking framework.  These matchers are inspired by and mostly compatible with
Google Test for C++ and Google JS Test.")
    (license license:asl2.0)))

(define-public go-github-com-jacobsa-oglemock
  (package
    (name "go-github-com-jacobsa-oglemock")
    (version "0.0.0-20150831005832-e94d794d06ff")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jacobsa/oglemock")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "14yxf8ykwdwkcccksl6741xgzcf8qykyi58kp4maxpgscqhdl8rq"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jacobsa/oglemock"
      ;; break loop with with go-github-com-jacobsa-ogletest
      #:tests? #f))
    (native-inputs
     (list go-github-com-jacobsa-oglematchers))
    (home-page "https://github.com/jacobsa/oglemock")
    (synopsis "Mocking framework for unit tests")
    (description
     "Package oglemock provides a mocking framework for unit tests.")
    (license license:asl2.0)))

(define-public go-github-com-jacobsa-ogletest
  (package
    (name "go-github-com-jacobsa-ogletest")
    (version "0.0.0-20170503003838-80d50a735a11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jacobsa/ogletest")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lbwbxzr75g65q07ry5k4kglxqs3ym7xkvqznzm55rm3qk76v83r"))))
    (build-system go-build-system)
    (arguments
     (list
       #:import-path "github.com/jacobsa/ogletest"
       #:test-flags #~(list "-skip" "TestGoldenFiles")))
    (propagated-inputs
     (list go-github-com-jacobsa-oglematchers
           go-github-com-jacobsa-oglemock
           go-github-com-jacobsa-reqtrace
           go-golang-org-x-net))
    (home-page "https://github.com/jacobsa/ogletest")
    (synopsis "Expressive unit tests")
    (description
     "Package ogletest provides a framework for writing expressive unit tests.
It integrates with the builtin testing package, so it works with the gotest
command.  Unlike the testing package which offers only basic capabilities for
signalling failures, it offers ways to express expectations and get nice
failure messages automatically.")
    (license license:asl2.0)))

(define-public go-github-com-jacobsa-reqtrace
  (package
    (name "go-github-com-jacobsa-reqtrace")
    (version "0.0.0-20150505043853-245c9e0234cb")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jacobsa/reqtrace")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zfyijig10896v42rvxka1n4wn6lijqz40y2281187l7mq8vv5jn"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jacobsa/reqtrace"))
    (propagated-inputs
     (list go-golang-org-x-net))
    (home-page "https://github.com/jacobsa/reqtrace")
    (synopsis "Simple request tracing framework")
    (description
     "Package reqtrace contains a very simple request tracing framework.")
    (license license:asl2.0)))

(define-public go-github-com-jarcoal-httpmock
  (package
    (name "go-github-com-jarcoal-httpmock")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jarcoal/httpmock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xw73d59nl1jj18h2hp9vlgqmfvqk9bknzpimg4mjn13d4jzhqrf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jarcoal/httpmock"))
    (native-inputs
     (list go-github-com-maxatome-go-testdeep))
    (home-page "https://github.com/jarcoal/httpmock")
    (synopsis "HTTP mocking for Golang")
    (description
     "Package httpmock provides tools for mocking HTTP responses. It
implements exact URL and regexp matches.")
    (license license:expat)))

(define-public go-github-com-jbenet-go-cienv
  (package
    (name "go-github-com-jbenet-go-cienv")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jbenet/go-cienv")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qyfjvr8n5chpb5zi6r9cf0danrwds3k5lbf7vp7ygcl6wnm0vmv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jbenet/go-cienv"))
    (home-page "https://github.com/jbenet/go-cienv")
    (synopsis "CI system environment variables")
    (description
     "Package @code{cienv} implements some helper functions to use during tests.
Many times certain facilities are not available, or tests must run
differently.")
    (license license:expat)))

(define-public go-github-com-jiu2015-gotestspace
  (package
    (name "go-github-com-jiu2015-gotestspace")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Jiu2015/gotestspace")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wcvdp1wjqj3lh2vdhb2vph528vncjs3vixjriwkxrn979b59y4s"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/Jiu2015/gotestspace"
      ;; Our patching causes some discrepancies in the expected
      ;; output/values.
      ;;
      ;; expected: "goshelltest2=222"
      ;; actual  : "goshelltest1=111"
      #:test-flags
      #~(list "-skip" (string-join
                       (list "TestNewShellSpace/path_and_env_parameter"
                             "TestNewShellSpace/path_and_env_and_tem.*r$")
                       "|"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-example
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (delete-file-recursively "example"))))
          (add-after 'unpack 'preserve-PATH-from-environment
            ;; Unlike FHS systems, Guix needs to look for its commands in PATH.
            ;; Expose it by default in the test environments.
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (substitute* "options.go"
                  (("\"GIT_COMMITTER_NAME='C O Mitter'\"," all)
                   (string-append
                    all "\n\t\t\t\"PATH=\" + os.Getenv(\"PATH\"),"))))))
          (add-after 'unpack 'patch-commands
            (lambda* (#:key import-path inputs #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                ;; Runtime modules.
                (substitute* "testspace.go"
                  (("/bin/bash")
                   (search-input-file inputs "bin/bash"))
                  (("\"git\"")
                   (format #f "~s" (search-input-file inputs "bin/git"))))))))))
    (native-inputs
     (list git-minimal
           go-github-com-stretchr-testify))
    (inputs
     (list bash-minimal
           git-minimal))
    (home-page "https://github.com/Jiu2015/gotestspace")
    (synopsis "Create Go workspaces that can quickly run shell commands")
    (description
     "@code{gotestspace} is used to quickly create a working directory for
shell execution using Go, as well as a tool for customizing the execution of
the shell.  It can help you quickly create an independent workspace for unit
testing and improve the efficiency of unit test writing.")
    (license license:gpl3+)))

(define-public go-github-com-jmhodges-clock
  (package
    (name "go-github-com-jmhodges-clock")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jmhodges/clock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ys85dlg3zzzwl7p46kf5gckjm1ddgr5dai42v4p3wn9nm6ln252"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jmhodges/clock"))
    (home-page "https://github.com/jmhodges/clock")
    (synopsis "System time abstraction Golang library")
    (description
     "Package clock provides an abstraction for system time that enables
testing of time-sensitive code.")
    (license license:expat)))

(define-public go-github-com-josharian-mapfs
  (package
    (name "go-github-com-josharian-mapfs")
    (version "0.0.0-20210615234106-095c008854e6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/josharian/mapfs")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09i6shqwacx8nm6jfyhc1zvry8fcb3ddd98m96skzybv9lckq7h4"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/josharian/mapfs"))
    (home-page "https://github.com/josharian/mapfs")
    (synopsis "Fork of Go std's testing/fstest.MapFS")
    (description
     "This is a fork of the @code{MapFS} component of the Go standard
library's testing/fstest package.")
    (license license:bsd-3)))

(define-public go-github-com-josharian-txtarfs
  (package
    (name "go-github-com-josharian-txtarfs")
    (version "0.0.0-20240408113805-5dc76b8fe6bf")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/josharian/txtarfs")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "129rf6hviw46rxcnnkc8jb1k579798rrhnh1k3nn7npi260ia44m"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/josharian/txtarfs"))
    (propagated-inputs
     (list go-github-com-josharian-mapfs
           go-golang-org-x-tools))
    (home-page "https://github.com/josharian/txtarfs")
    (synopsis "Convert a txtar to an io.FS")
    (description
     "This package turns a @url{https://pkg.go.dev/golang.org/x/tools/txtar,
 txtar} into an @url{https://pkg.go.dev/io/fs, fs.FS}.")
    (license license:expat)))

(define-public go-github-com-joshdk-go-junit
  (package
    (name "go-github-com-joshdk-go-junit")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/joshdk/go-junit")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1grk90ymwpmlvid6q2rsayvbb51mwh9b6sczqn0yk5dpgykggn1v"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/joshdk/go-junit"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://github.com/joshdk/go-junit")
    (synopsis "Go library for ingesting JUnit XML reports")
    (description
     "This package implements a functionality to ingest JUnit XML reports.")
    (license license:expat)))

(define-public go-github-com-jstemmer-go-junit-report
  (package
    (name "go-github-com-jstemmer-go-junit-report")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jstemmer/go-junit-report")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x5qaicf7840l0jws26072abl6hqfzjn2pn2im0l9b4q97s7si7w"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jstemmer/go-junit-report"))
    (home-page "https://github.com/jstemmer/go-junit-report")
    (synopsis "Convert Go test output to JUnit XML")
    (description
     "go-junit-report is a tool that converts
@url{https://pkg.go.dev/cmd/go#hdr-Test_packages, @code{go test}} output to an
XML report, suitable for applications that expect JUnit-style XML
reports (e.g.  @url{http://jenkins-ci.org, Jenkins}).")
    (license license:expat)))

(define-public go-github-com-jtolds-gls
  (package
    (name "go-github-com-jtolds-gls")
    (version "4.20.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jtolds/gls")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k7xd2q2ysv2xsh373qs801v6f359240kx0vrl0ydh7731lngvk6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jtolds/gls"
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key inputs #:allow-other-keys #:rest args)
              (unless
                  ;; The tests fail when run with gccgo.
                  (false-if-exception (search-input-file inputs "/bin/gccgo"))
                (apply (assoc-ref %standard-phases 'check) args)))))))
    (home-page "https://github.com/jtolds/gls")
    (synopsis "@code{gls} provides Goroutine local storage")
    (description
     "The @code{gls} package provides a way to store a retrieve values
per-goroutine.")
    (license license:expat)))

(define-public go-github-com-kisielk-errcheck
  (package
    (name "go-github-com-kisielk-errcheck")
    (version "1.30.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/kisielk/errcheck")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hzz7xd02a16j73gni2gdqjyw1b6wia92i01ckc0x36dbgbsk1ny"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/kisielk/errcheck"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; expected 1 error, got 0: []
                       (list "TestTypeParameterizedFunctionExclude/detected"
                             ;; expected 2 errors, got 0: []
                             "TestChannelReceive/default_exclusions_without_"
                             "TestChannelReceive/with_blank_checks_enabled")
                       "|"))))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/kisielk/errcheck")
    (synopsis "Check whether @code{error} is checked in Go code")
    (description
     "@code{errcheck} finds silently ignored errors in Go code.")
    (license license:expat)))

(define-public go-github-com-ldez-tagliatelle
  (package
    (name "go-github-com-ldez-tagliatelle")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ldez/tagliatelle")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s891pqzwivmhw7xfw0m8n8fcg90xiykcg808rr869iflbkdik9n"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ldez/tagliatelle"))
    (propagated-inputs
     (list go-github-com-ettle-strcase
           go-github-com-hashicorp-go-immutable-radix-v2
           go-golang-org-x-tools))
    (home-page "https://github.com/ldez/tagliatelle")
    (synopsis "Struct tags handling linter for Golang")
    (description
     "This package implement a functionality for validating tags according to
rules you define and fixing them according to the defined rules.")
    (license license:asl2.0)))

(define-public go-github-com-marcopolo-simnet
  (package
    (name "go-github-com-marcopolo-simnet")
    (version "0.0.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/MarcoPolo/simnet")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pq0lg2xc2pigrclzf9jagrgy6k4rij4dghpdgvciwmhfchv2480"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; FIXME: imports testing/synctest: build constraints exclude all Go
      ;; files in <...>/go-1.24.11/lib/go/src/testing/synctest
      #:tests? #f
      #:import-path "github.com/marcopolo/simnet"))
    (propagated-inputs
     (list go-golang-org-x-time))
    (home-page "https://github.com/marcopolo/simnet")
    (synopsis "Simulate packet networks in process with synctest")
    (description
     "This package provides a small Go library for simulating packet networks
in-process.  It provides drop-in @code{net.PacketConn} endpoints connected
through configurable virtual links with bandwidth, latency, and MTU
constraints.  Useful for testing networking code without sockets or root
privileges.")
    (license license:bsd-3)))

(define-public go-github-com-maruel-panicparse
  (package
    (name "go-github-com-maruel-panicparse")
    (version "1.6.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/maruel/panicparse")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07hj3z47v4mzppi8r7ja20arh2kd0dih913xgb9ylapf7w5q98bn"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/maruel/panicparse"
      #:test-flags
      #~(list "-skip"
              (string-join
               ;; Failed with panic.
               (list "TestAugment"
                     "TestPanic"
                     "TestPanicweb"
                     "TestProcessTwoSnapshots"
                     "TestSnapshotHandler"
                     "TestSnapshotHandler_Err"
                     "TestSnapshotHandler_LargeMemory"
                     )
               "|"))))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-github-com-mattn-go-colorable
           go-github-com-mattn-go-isatty
           go-github-com-mgutz-ansi
           go-golang-org-x-sys))
    (home-page "https://github.com/maruel/panicparse")
    (synopsis "Toolkit for parsing Go stack traces")
    (description
     "This package provides a toolkit for parsing Go language panic stack
traces.  It simplifies the traces to make salient information more visible and
aid debugging.")
    (license license:asl2.0)))

(define-public go-github-com-marvinjwendt-testza
  (package
    (name "go-github-com-marvinjwendt-testza")
    (version "0.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/MarvinJWendt/testza")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mqvs9142wx3a352yj0zxcm8f3mclyqzzxjlpn1rsb3vrskgs8v9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/MarvinJWendt/testza"
      #:phases
      #~(modify-phases %standard-phases
          ;; An error that should be nil is not nil.  Error message: "creating
          ;; snapshot failed: <...> permission denied
          (add-before 'check 'writable-test-file
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/"
                                                       import-path
                                                       "/testdata/snapshots")
                (for-each make-file-writable
                          (list "TestSnapshotCreate_file_content.testza"
                                "TestSnapshotCreate_file_content_string.testza"))))))))
    (propagated-inputs
     (list go-atomicgo-dev-assert
           go-github-com-sergi-go-diff
           go-github-com-davecgh-go-spew
           go-github-com-klauspost-cpuid-v2
           go-github-com-pterm-pterm))
    (home-page "https://github.com/MarvinJWendt/testza")
    (synopsis "Full-featured test framework for Golang")
    (description
     "Package testza is a full-featured testing framework for Go.  It
integrates with the default test runner, so you can use it with the standard
@code{go test} tool.  Testza contains easy to use methods, like assertions,
output capturing, mocking, and much more.")
    (license license:expat)))

(define-public go-github-com-matryer-is
  (package
    (name "go-github-com-matryer-is")
    (version "1.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/matryer/is")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04wgh8j2n19a5a4p8jjnya6yl5dm07kbbcz8gq6gj980bd9fk1ir"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/matryer/is"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/matryer/is")
    (synopsis "Lightweight testing mini-framework for Golang")
    (description
     "Package is provides a lightweight extension to the standard library's
testing capabilities.")
    (license license:expat)))

(define-public go-github-com-matryer-moq
  (package
    (name "go-github-com-matryer-moq")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/matryer/moq")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s2ls1wkqapdqw4yjlbwbyp25c3iwi4pp706qlxapds5sx1izq5x"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/matryer/moq"
      #:test-flags
      #~(list "-skip"
              ;; Disable failing tests.
              (string-join (list "TestGoGenerateVendoredPackages"
                                 "TestMockGolden/TypeAlias"
                                 "TestModulesNestedPackage")
                           "|"))))
    (propagated-inputs
     (list go-github-com-pmezard-go-difflib
           go-golang-org-x-tools))
    (home-page "https://github.com/matryer/moq")
    (synopsis "Interface mocking tool for @command{go generate}")
    (description
     "Moq is a tool that generates a struct from any interface.  The struct
can be used in test code as a mock of the interface.")
    (license license:expat)))

(define-public go-github-com-matryer-try
  (package
    (name "go-github-com-matryer-try")
    (version "0.0.0-20161228173917-9ac251b645a2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/matryer/try")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19fnqmpl3p54vmxgm1hmqvdc87brqx754wf3cdhq1bj04fcbb5h9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/matryer/try"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-tests
            (lambda* (#:key import-path #:allow-other-keys)
              (substitute* (string-append "src/" import-path
                                          "/try_test.go")
                (("var value string")
                 "")
                (("value, err = SomeFunction\\(\\)")
                 "_, err = SomeFunction()")))))))
    (native-inputs
     (list go-github-com-cheekybits-is))
    (home-page "https://github.com/matryer/try")
    (synopsis "Simple idiomatic retry package for Go")
    (description "This package provides an idiomatic Go retry module.")
    (license license:expat)))

(define-public go-github-com-maxatome-go-testdeep
  (package
    (name "go-github-com-maxatome-go-testdeep")
    (version "1.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/maxatome/go-testdeep")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14i64h4kd9b2adhvxn7r2jhp0ci6vla7y7n76yg49wm61ddbw9df"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/maxatome/go-testdeep"))
    (home-page "https://github.com/maxatome/go-testdeep")
    (synopsis "Extended HTTP API testing framework")
    (description
     "Package testdeep allows flexible deep comparison, it is an adaptation of
Perl's @url{https://metacpan.org/pod/Test::Deep, Test::Deep perl}.")
    (license license:bsd-2)))

(define-public go-github-com-maxbrunsfeld-counterfeiter-v6
  (package
    (name "go-github-com-maxbrunsfeld-counterfeiter")
    (version "6.12.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/maxbrunsfeld/counterfeiter")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0c4a8gcm3l992vydldcfsvb2jk4spnmxsk2i4klqh4fpagbpa069"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/maxbrunsfeld/counterfeiter/v6"
      #:test-flags
      #~(list "-skip" "TestIntegration")
      #:test-subdirs
      #~(list "." "arguments" "command" "generator" "integration")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'go-generate
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (invoke "go" "generate" "-v" "-n" "./...")))))))
    (native-inputs
     (list go-github-com-onsi-gomega
           go-github-com-sclevine-spec
           go-golang-org-x-text
           go-golang-org-x-tools))
    (home-page "https://github.com/maxbrunsfeld/counterfeiter")
    (synopsis "Generate self-contained, type-safe test doubles in Go")
    (description
     "This package provides fake implementations of the object's
collaborators.")
    (license license:expat)))

(define-public go-github-com-mfridman-tparse
  (package
    (name "go-github-com-mfridman-tparse")
    (version "0.18.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mfridman/tparse")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x87vn1bm1lsj7sh3m3lky8m2518vjf5xsd9kgkypwk8cwm2k450"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/mfridman/tparse"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-charmbracelet-lipgloss
           go-github-com-muesli-termenv
           go-golang-org-x-term))
    (home-page "https://github.com/mfridman/tparse")
    (synopsis "Go test output summarizer library and CLI tool")
    (description
     "This package provides a Go library and a command line tool for analyzing
and summarizing @code{go test} output.")
    (license license:expat)))

(define-public go-github-com-mgechev-revive
  (package
    (name "go-github-com-mgechev-revive")
    (properties
     '((release-commit . "815ffde4de8dcb31a2de91efd6c6795d75e24380")
       (release-date . "2026-03-06T09:57:31.000Z")
       (builder . "Guix")))
    (version "1.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mgechev/revive")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zirws8wfnswzxqhpv6vjf5sc7i5yssf2zzypvhrsmk4lfn4bhyz"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            (delete-file-recursively "tools")))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/mgechev/revive"
      #:build-flags
      #~(let ((base "github.com/mgechev/revive/"))
          (list (format #f "-ldflags=-X ~s -X ~s -X ~s -X ~s"
                        (string-append base "cli.version="
                                       "v" #$version)
                        (string-append base "cli.date="
                                       #$(assoc-ref properties 'release-date))
                        (string-append base "cli.commit="
                                       (string-take
                                        #$(assoc-ref properties 'release-commit) 7))
                        (string-append base "cli.builtBy="
                                       #$(assoc-ref properties 'builder)))))
    #:test-flags
    #~(list "-skip" "TestGetDevelopmentVersion|TestAll/unexported_return.go")))
    (native-inputs
     (list go-github-com-fatih-color
           go-github-com-fatih-structtag
           go-github-com-hashicorp-go-version
           go-github-com-mgechev-dots
           go-github-com-spf13-afero))
    (propagated-inputs
     (list go-codeberg-org-chavacava-garif
           go-github-com-burntsushi-toml
           go-golang-org-x-mod
           go-golang-org-x-sync
           go-golang-org-x-tools))
    (home-page "https://revive.run/")
    (synopsis "Drop-in replacement for @code{golint}")
    (description
     "This package provides a drop-in replacement of @command{golint} -
@command{revive} a lint framework custom rules.")
    (license license:expat)))

(define-public go-github-com-mndrix-tap-go
  (package
    (name "go-github-com-mndrix-tap-go")
    (version "0.0.0-20171203230836-629fa407e90b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mndrix/tap-go")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0svfhlmspbkys795502ki8ahhcwa0ys3mn89yn333y9y0p3j6dkg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-vet=off") ;; Go@1.24 forces vet, but tests are not ready yet.
      #:import-path "github.com/mndrix/tap-go"))
    (home-page "https://github.com/mndrix/tap-go")
    (synopsis "Test Anything Protocol for Golang")
    (description
     "The @acronym{Test Anything Protocol, TAP} is a text-based interface
between tests and a test harness.  This package helps Go to generate TAP
output.")
    (license license:unlicense)))

(define-public go-github-com-modocache-gover
  (package
    (name "go-github-com-modocache-gover")
    (version "0.0.0-20171022184752-b58185e213c5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sozorogami/gover")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1w7pzqh8ljacpxhwq9f4s4ax908dgl22qfxyrx51mblylwzvm6va"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/modocache/gover"))
    (native-inputs
     (list go-github-com-onsi-ginkgo))
    (home-page "https://github.com/modocache/gover")
    (synopsis "Integration with coveralls.io for *.coverprofile files")
    (description
     "This package implements a functionality to collect all
@code{.coverprofile} files rooted in the project and concatenante them into a
single file ready for https://coveralls.io/.")
    (license license:asl2.0)))

(define-public go-github-com-mschoch-smat
  (package
    (name "go-github-com-mschoch-smat")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mschoch/smat")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qcb2jjg37krxmc915kqynghd6n26w2wxwgcafvxcwn8g0jx96qd"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/mschoch/smat"))
    (native-inputs
     (list go-github-com-boltdb-bolt))
    (home-page "https://github.com/mschoch/smat")
    (synopsis "State machine assisted testing")
    (description
     "This package provides a state machine assisted testing library for Go.")
    (license license:asl2.0)))

(define-public go-github-com-muesli-crunchy
  (package
    (name "go-github-com-muesli-crunchy")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/muesli/crunchy")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qj0xlcx9vsx3igdy8aq47d0qh4ccvlqsvrxfakr2qh1v35p4p0d"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; They try to reach https://api.pwnedpasswords.com.
      #:tests? #f
      #:import-path "github.com/muesli/crunchy"))
    (propagated-inputs (list go-github-com-xrash-smetrics))
    (home-page "https://github.com/muesli/crunchy")
    (synopsis "Finds common flaws in passwords")
    (description
     "Finds common flaws in passwords.  Like cracklib, but written in Go.")
    (license license:expat)))

(define-public go-github-com-nbio-st
  (package
    (name "go-github-com-nbio-st")
    (version "0.0.0-20140626010706-e9e8d9816f32")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/nbio/st")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14r4acm82gp9ikqnp41a06bm4mrdlbskakhibbxsc5ljav7bni27"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/nbio/st"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'delete-problematic-tests
            (lambda _
              ;; The readme_test.go file contains failing tests on
              ;; purpose to demonstrate the failing output.
              (delete-file "src/github.com/nbio/st/readme/readme_test.go"))))))
    (home-page "https://github.com/nbio/st")
    (synopsis "Tiny test framework for Go")
    (description
     "Package @code{st}, pronounced @emph{ghost}, is a tiny test framework for
making short, useful assertions in your Go tests.  @samp{Assert(t, have, want)
and Refute(t, have, want)} abort a test immediately with @code{t.Fatal}.
@samp{Expect(t, have, want) and Reject(t, have, want)} allow a test to
continue, reporting failure at the end with @code{t.Error}.  They print nice
error messages, preserving the order of @code{have} (actual result) before
@code{want} (expected result) to minimize confusion.")
    (license license:asl2.0)))

(define-public go-github-com-newmo-oss-go-caller
  (package
    (name "go-github-com-newmo-oss-go-caller")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/newmo-oss/go-caller")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hn0wj2v6yvn83lpilbcb9xpa36fmcbv83rk6fhr2rwckp2dxy8p"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/newmo-oss/go-caller"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (home-page "https://github.com/newmo-oss/go-caller")
    (synopsis "Collect stack traces at runtime")
    (description
     "This package provides a library for collecting stack traces at runtime.")
    (license license:expat)))

(define-public go-github-com-newmo-oss-gotestingmock
  (package
    (name "go-github-com-newmo-oss-gotestingmock")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/newmo-oss/gotestingmock")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1flgmarj961k4vl6d7i2740snrdfjiv4aigb87v5aznvi8bwa5d3"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/newmo-oss/gotestingmock"))
    (propagated-inputs
     (list go-github-com-newmo-oss-go-caller))
    (home-page "https://github.com/newmo-oss/gotestingmock")
    (synopsis "Mocking utilities for Go")
    (description
     "This package provides mocking utilities for unit tests in Go.")
    (license license:expat)))

(define-public go-github-com-nsf-jsondiff
  (package
    (name "go-github-com-nsf-jsondiff")
    (version "0.0.0-20260207060731-8e8d90c4c0ac")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/nsf/jsondiff")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vxh3qpks929yvxiffx3sf7n113fr5sk93figj0v1ck4raf0zzpf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/nsf/jsondiff"))
    (home-page "https://github.com/nsf/jsondiff")
    (synopsis "JsonDiff library")
    (description "This package provides a JSON wrapper for Go test output.")
    (license license:expat)))

(define-public go-github-com-onsi-ginkgo
  (package
    (name "go-github-com-onsi-ginkgo")
    (version "1.16.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/onsi/ginkgo")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hh6n7q92y0ai8k6rj2yzw6wwxikhyiyk4j92zgvf1zad0gmqqmz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/onsi/ginkgo"
      #:test-flags #~(list "-skip" "TestIntegration"
                           "-vet=off")))
    (propagated-inputs
     (list go-github-com-go-task-slim-sprig
           go-github-com-nxadm-tail
           go-github-com-onsi-gomega
           go-golang-org-x-sys
           go-golang-org-x-tools))
    (home-page "https://github.com/onsi/ginkgo")
    (synopsis "BDD-style testing framework for Go")
    (description
     "Ginkgo is a Behaviour-Driven Development testing framework for Go.  It
builds on top of Go's builtin @code{testing} library and is complemented by the
Gomega matcher library.")
    (license license:expat)))

(define-public go-github-com-onsi-ginkgo-v2
  (package
    (inherit go-github-com-onsi-ginkgo)
    (name "go-github-com-onsi-ginkgo-v2")
    (version "2.28.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/onsi/ginkgo")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jykcpa5znvzhgyc1fdjgzc57xyfwrbxwc06k27rcljigqvxkswr"))))
    (arguments
     (list
      #:import-path "github.com/onsi/ginkgo/v2"
      #:test-subdirs
      ;; XXX: Most of the tests hang, find out why, keeping bare minimal
      ;; amount.
      #~(list "dsl/..." "extensions/globals" ".")
      #:test-flags #~(list "-vet=off")))
    (native-inputs
     (list go-go-uber-org-automaxprocs)) ; for the CLI
    (propagated-inputs
     (list go-github-com-gkampitakis-go-snaps
           go-github-com-go-logr-logr
           go-github-com-go-task-slim-sprig-v3
           go-github-com-google-pprof
           go-github-com-joshdk-go-junit
           go-github-com-masterminds-semver-v3
           go-github-com-mfridman-tparse
           go-github-com-onsi-gomega
           go-golang-org-x-sys
           go-golang-org-x-tools))))

(define-public go-github-com-onsi-ginkgo-v2-bootstrap
  (hidden-package (package (inherit go-github-com-onsi-ginkgo-v2)
    (name "go-github-com-onsi-ginkgo-v2")
    (arguments
     (list
      #:tests? #f
      #:import-path "github.com/onsi/ginkgo/v2"
      #:phases
      #~(modify-phases %standard-phases (delete 'build))))
    (native-inputs '())
    (propagated-inputs
     (list go-github-com-go-logr-logr
           go-github-com-masterminds-semver-v3
           go-golang-org-x-tools)))))

(define-public go-github-com-onsi-gomega
  (package
    (name "go-github-com-onsi-gomega")
    (version "1.39.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/onsi/gomega")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1nqi9hqk90l80w3s5alfpxb4x0jsizc470hmhkk1qh3h8n2x0mk6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/onsi/gomega"))
    (native-inputs
     (list go-github-com-onsi-ginkgo-v2-bootstrap))
    (propagated-inputs
     (list go-github-com-google-go-cmp
           go-go-yaml-in-yaml-v3
           go-golang-org-x-net
           go-google-golang-org-protobuf))
    (home-page "https://github.com/onsi/gomega")
    (synopsis "Matcher library for Ginkgo")
    (description
     "Gomega is the preferred matcher/assertion library for the Ginkgo test
framework.")
    (license license:expat)))

(define-public go-github-com-otiai10-mint
  (package
    (name "go-github-com-otiai10-mint")
    (version "1.6.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/otiai10/mint")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0g5zhz4znp68427p2a1yvrxbq90y7caagdd7zsb4iygnhdszfm7w"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/otiai10/mint"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/otiai10/mint")
    (synopsis "Minimal assertion for Golang testing framework")
    (description
     "Mint (@code{mint.Mint}) is wrapper for @code{*testing.T} blending
testing type to omit repeated @code{t}.")
    (license license:expat)))

(define-public go-github-com-petermattis-goid
  (let ((commit "df67b199bc81d151c71a864c3eb1ea12bf66c852")
        (revision "4"))
    (package
      (name "go-github-com-petermattis-goid")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/petermattis/goid")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0lyr3h8cyk53xbg4asssk53zdfch3ympkk5m753zf1ggf4v3684f"))))
      (build-system go-build-system)
      (arguments
       (list
        #:import-path "github.com/petermattis/goid"))
      (home-page "https://github.com/petermattis/goid")
      (synopsis "Identify the running goroutine")
      (description
       "This package offers a method of programmatically retrieving the
current goroutine's ID.")
      (license license:asl2.0))))

(define-public go-github-com-pkg-profile
  (package
    (name "go-github-com-pkg-profile")
    (version "1.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pkg/profile")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ifr9gnycjwh7dbvsb5vgs9kzlr548cb4m45zvl8i8lgd3qhppy1"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Unit tests failing, see
      ;; <https://github.com/pkg/profile/issues/68>.
      #:tests? #f
      #:import-path "github.com/pkg/profile"
      #:phases
      #~(modify-phases %standard-phases
          ;; profile drops a cpu.pprof file inside its source directory
          ;; after tests which makes it unreproducible so we remove it.
          (add-after 'check 'delete-test-file
            (lambda* (#:key import-path tests? #:allow-other-keys)
              (when tests?
                (delete-file (string-append "src/" import-path
                                            "/cpu.pprof"))))))))
    (propagated-inputs
     (list go-github-com-felixge-fgprof))
    (home-page "https://github.com/pkg/profile")
    (synopsis "Simple profiling for Go")
    (description
     "Profile provides a simple way to manage runtime/pprof profiling of your
Go application.")
    (license license:bsd-2)))

(define-public go-github-com-powerman-check
  (package
    (name "go-github-com-powerman-check")
    (version "1.13.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/powerman/check")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jnk5nc42xf264kda0s1qc4dq8lw81ksxszizcj0af5gw6njfm29"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            (delete-file-recursively "test")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/powerman/check"
      ;; Test could not compare panic output.
      #:test-flags #~(list "-skip" "TestCheckers/PanicMatch")))
    (home-page "https://github.com/powerman/check")
    (synopsis "Helper library to complement Go testing package")
    (description
     "This package provide helpers to complement Go testing package.")
    (license license:expat)))

(define-public go-github-com-poy-onpar
  (package
    (name "go-github-com-poy-onpar")
    (version "0.3.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/poy/onpar")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1h4w1p846hw047gjlfqxh3ismdy6nripnkfqlrqvj2fvnakk2yhi"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;cycles with git.sr.ht/~nelsam/hel
      #:import-path "github.com/poy/onpar"))
    (propagated-inputs
     (list go-github-com-fatih-color))
    (home-page "https://github.com/poy/onpar")
    (synopsis " Parallel testing framework for Golang")
    (description
     "This package implements a parallel testing framework for Go.")
    (license license:expat)))

(define-public go-github-com-prashantv-gostub
  (package
    (name "go-github-com-prashantv-gostub")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/prashantv/gostub")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "035xf5w4fqlicdbbjcflsqflc0z5gmrn6wr7q41xwqfwfpraf9ah"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/prashantv/gostub"))
    (native-inputs (list go-github-com-stretchr-testify))
    (home-page "https://github.com/prashantv/gostub")
    (synopsis "Stubbing library for Go")
    (description
     "Package gostub is used for stubbing variables in tests, and resetting the
original value once the test has been run.")
    (license license:expat)))

(define-public go-github-com-quic-go-go-ossfuzz-seeds
  (package
    (name "go-github-com-quic-go-go-ossfuzz-seeds")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/quic-go/go-ossfuzz-seeds")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xl5x2hg466xhrqz1yp25bnn4p7qf63dkx2xxs8m3zdfzblavbcw"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately.
            (delete-file-recursively "testing")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/quic-go/go-ossfuzz-seeds"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://github.com/quic-go/go-ossfuzz-seeds")
    (synopsis "Go fuzzing extension library")
    (description
     "Package ossfuzzseeds writes Go native fuzz seeds as OSS-Fuzz seed corpus
files.")
    (license license:expat)))

(define-public go-github-com-rubyist-tracerx
  (package
    (name "go-github-com-rubyist-tracerx")
    (version "0.0.0-20170927163412-787959303086")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rubyist/tracerx")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xj5213r00zjhb7d2l6wlwv62g6mss50jwjpf7g8fk8djv3l29zz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/rubyist/tracerx"))
    (home-page "https://github.com/rubyist/tracerx/")
    (synopsis "Output tracing information in your Go app")
    (description
     "This package is a simple tracing application that logs messages
depending on environment variables.  It is very much inspired by git's
GIT_TRACE mechanism.")
    (license license:expat)))

(define-public go-github-com-sasha-s-go-deadlock
  (package
    (name "go-github-com-sasha-s-go-deadlock")
    (version "0.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sasha-s/go-deadlock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0arb35idnyz4n118xz7p2snazqi35gk1975h1xfk0y4riiks58yz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/sasha-s/go-deadlock"))
    (propagated-inputs
     (list go-github-com-petermattis-goid))
    (home-page "https://github.com/sasha-s/go-deadlock")
    (synopsis "Deadlock detection in go")
    (description
     "This package provides tools for detecting deadlocks at run-time in Go.")
    (license license:asl2.0)))

(define-public go-github-com-sclevine-spec
  (package
    (name "go-github-com-sclevine-spec")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sclevine/spec")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0y3rqb7dd51qnw5ns7w5sy93879ybnlg6gwslbv5mkfnrk0gl7na"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/sclevine/spec"))
    (home-page "https://github.com/sclevine/spec")
    (synopsis "BDD-style test organizer for Go")
    (description
     "Spec is a simple BDD test organizer for Go.  It minimally extends the
standard library @code{testing} package by facilitating easy organization of
Go 1.7+ @url{https://blog.golang.org/subtests, subtests}.")
    (license license:asl2.0)))

(define-public go-github-com-shabbyrobe-gocovmerge
  (package
    (name "go-github-com-shabbyrobe-gocovmerge")
    (version "0.0.0-20230507112040-c3350d9342df")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/shabbyrobe/gocovmerge")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1853x61fcc0gnqgizggqhh4w9d3i6dcdw72z3gzncr6fhb03y4mz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/shabbyrobe/gocovmerge"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/shabbyrobe/gocovmerge")
    (synopsis "Merge coverprofile results from multiple test coverage runs")
    (description
     "This package takes the results from multiple
@code{go test -coverprofile} runs and merges them into one profile.")
    (license license:bsd-2)))

(define-public go-github-com-shoenig-test
  (package
    (name "go-github-com-shoenig-test")
    (version "1.13.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/shoenig/test")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15fyk54c4ydk93yacmaxdkb82siqjq3kvyyji5vzbqcpy0alkazv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/shoenig/test"
      #:test-flags
      #~(list "-vet=off" "-skip" "TestSkip_CgroupsVersion")
      #:phases
      #~(modify-phases %standard-phases
                (add-before 'build 'go-generate
                  (lambda* (#:key import-path #:allow-other-keys)
                    (with-directory-excursion (string-append "src/" import-path)
                      (invoke "go" "generate" "-v" "-n" "./...")))))))
    (propagated-inputs (list go-github-com-google-go-cmp))
    (home-page "https://github.com/shoenig/test")
    (synopsis "Generics-oriented testing assertions library for Go")
    (description
     "A modern Go library providing generics-oriented assertions
and testing utilities.")
    (license license:mpl2.0)))

(define-public go-github-com-sivchari-containedctx
  (package
    (name "go-github-com-sivchari-containedctx")
    (version "1.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sivchari/containedctx")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06gd9sqvv9sm2vdf5bs15j5dh71hkid814c4i6xryx8cb07syzds"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;modules disabled by GO111MODULE=off
      #:import-path "github.com/sivchari/containedctx"))
    (native-inputs
     (list go-github-com-gostaticanalysis-testutil))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/sivchari/containedctx")
    (synopsis
     "Linter for Go that detects struct contained @code{context.Context} field")
    (description
     "This package is a linter that detects struct contained
@code{context.Context} field. This is discouraged technique in favour of
passing context as first argument of method or function.  For rationale please
read @url{https://go.dev/blog/context-and-structs, Contexts and structs} the
Go blog post.")
    (license license:expat)))

(define-public go-github-com-sivchari-tenv
  (package
    (name "go-github-com-sivchari-tenv")
    (version "1.12.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sivchari/tenv")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p0zs96c5cscv22a3mx2clsi48mlcj0sws4x6qygcl3vvcdpwlhx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;modules disabled by GO111MODULE=OFF
      #:import-path "github.com/sivchari/tenv"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-github-com-gostaticanalysis-testutil))
    (home-page "https://github.com/sivchari/tenv")
    (synopsis "Analyzer to detect use of Go @code{os.Setenv}")
    (description
     "This package provide a Go analyzer that detects using @code{os.Setenv}
instead of @code{t.Setenv} since Go1.17.")
    (license license:expat)))

(define-public go-github-com-smallstep-assert
  (package
    (name "go-github-com-smallstep-assert")
    (version "0.0.0-20200723003110-82e2b9b3b262")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/smallstep/assert")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05zxnirw8lmm314pxwplz391ly4wa4mmlqzjgpy0h8i395011caz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smallstep/assert"))
    (home-page "https://github.com/smallstep/assert")
    (synopsis "Assertion framework for Go")
    (description "This package provides a simple assertion framework for Go.")
    (license license:expat)))

(define-public go-github-com-smarty-assertions
  (package
    (name "go-github-com-smarty-assertions")
    (version "1.16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/smarty/assertions")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kbl6h76mjvqkgszx81allhjzy8j331dbsb090rx134swbqs0pxc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smarty/assertions"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/smarty/assertions")
    (synopsis "Fluent assertion-style functions")
    (description
     "Package assertions contains the implementations for all assertions which
are referenced in goconvey's
@url{https://github.com/smartystreets/goconvey,@code{convey}} package and
gunit @url{github.com/smarty/gunit,@code{gunit}} for use with the
@code{So(...)}  method.  They can also be used in traditional Go test
functions and even in applications.")
    (license license:expat)))

(define-public go-github-com-smarty-gunit
  (package
    (name "go-github-com-smarty-gunit")
    (version "1.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/smarty/gunit")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qf050cby21in2s5k8777vbrbjssl8glkkn6h1x24xkjmi7q3fv8"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smarty/gunit"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/smarty/gunit")
    (synopsis "Golang xUnit-style test fixture test adapter")
    (description
     "Package gunit provides @code{testing} package hooks and convenience
functions for writing tests in an @code{xUnit} style.")
    (license license:expat)))

(define-public go-github-com-smartystreets-goconvey
  (package
    (name "go-github-com-smartystreets-goconvey")
    (version "1.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/smartystreets/goconvey")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s9s7yd4jfwgirnz46kw1sfhgcgsdzfxlca6q16i6ixaqczfaap9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smartystreets/goconvey"
      #:test-flags
      ;; XXX: Figure out why these test fail.
      #~(list "-skip" (string-join
                       (list "TestShellIntegration"
                             "TestStackModeMultipleInvocationInheritance"
                             "TestStackModeMultipleInvocationInheritance2"
                             "TestStackModeMultipleInvocationInheritance3"
                             "TestWatcher"
                             #$@(if (target-arm?)
                                    '("TestInfiniteLoopWithTrailingFail")
                                    '()))
                       "|"))))
    (propagated-inputs
     (list go-github-com-jtolds-gls
           go-github-com-smarty-assertions
           go-golang-org-x-tools))
    (home-page "https://github.com/smartystreets/goconvey")
    (synopsis "Go testing tool with both a web and terminal user interface")
    (description
     "GoConvey is a testing tool for Go.  It integrates with go test, can show
test coverage and has a web user interface that will refresh automatically.")
    (license license:expat)))

(define-public go-github-com-sonatard-noctx
  (package
    (name "go-github-com-sonatard-noctx")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sonatard/noctx")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xwiqk27fdrj5r680napdrhsnri4zb9vvwwanjapzrp46dlawaks"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/sonatard/noctx"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-github-com-gostaticanalysis-analysisutil))
    (home-page "https://github.com/sonatard/noctx")
    (synopsis "Find function calls with context.Context")
    (description
     "This package provides a Go linter that finds function calls without
@code{context.Context}.")
    (license license:expat)))

(define-public go-github-com-sourcegraph-go-diff
  (package
    (name "go-github-com-sourcegraph-go-diff")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sourcegraph/go-diff")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18kypvvc751mz98s1wxxgvyrzg59wriwnqmvr3xd3pnp53gzpkz0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/sourcegraph/go-diff"))
    (native-inputs (list go-github-com-google-go-cmp))
    (home-page "https://github.com/sourcegraph/go-diff")
    (synopsis "Diff parser and printer for Go")
    (description
     "This package provides a unified diff parser and printer for Go.")
    (license license:expat)))

(define-public go-github-com-ssgreg-nlreturn-v2
  (package
    (name "go-github-com-ssgreg-nlreturn-v2")
    (version "2.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ssgreg/nlreturn")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fp505fxczcwzdnsij324q2jq9293qi53dr4i115sgc1r6zjgbh0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/ssgreg/nlreturn/v2"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/ssgreg/nlreturn")
    (synopsis "Linter requiring new line before return statements")
    (description
     "This package implements a linter that requires a new line before return
and branch statements except when the return is alone inside a statement
group (such as an if statement) to increase code clarity.")
    (license license:expat)))

(define-public go-github-com-stbenjam-no-sprintf-host-port
  (package
    (name "go-github-com-stbenjam-no-sprintf-host-port")
    (version "0.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/stbenjam/no-sprintf-host-port")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05pldq9j08nykxsb6nagks5pd54g9hsqwpmnj6pgr2a5dhkdhiy0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/stbenjam/no-sprintf-host-port"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/stbenjam/no-sprintf-host-port")
    (synopsis "Linter to check for abuse of sprintf")
    (description
     "This linter checks that @code{sprintf} is not used to construct
a @code{host:port} combination in a URL.")
    (license license:expat)))

(define-public go-github-com-stretchr-testify
  (package
    (name "go-github-com-stretchr-testify")
    (version "1.11.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/stretchr/testify")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01z104142yrnih9vq3zrhypalh1d3kmyddyapqxgzggvhsw5b6pl"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Tests are shaky on non x86_64 architectures, check if some may
      ;; be enabled.
      #:tests? (target-x86-64?)
      #:import-path "github.com/stretchr/testify"
      #:test-flags #~(list "-vet=off")))
    (propagated-inputs
     (list go-github-com-davecgh-go-spew
           go-github-com-pmezard-go-difflib
           go-github-com-stretchr-objx
           go-gopkg-in-yaml-v3))
    (home-page "https://github.com/stretchr/testify")
    (synopsis "Go helper library for tests and invariant checking")
    (description
     "This package provide many tools for testifying that your code will
behave as you intend.

Features include:
@itemize
@item Easy assertions
@item Mocking
@item HTTP response trapping
@item Testing suite interfaces and functions.
@end itemize")
    (license license:expat)))

(define-public go-github-com-stvp-go-udp-testing
  (package
    (name "go-github-com-stvp-go-udp-testing")
    (version "0.0.0-20201019212854-469649b16807")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/stvp/go-udp-testing")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03dzhwnvbshiivbcawaxsl963d8hh18yf3ydvzvhyjgz60g8lxil"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/stvp/go-udp-testing"))
    (home-page "https://github.com/stvp/go-udp-testing")
    (synopsis "UDP test helpers for Golang")
    (description
     "This package implements UDP test helpers.  It lets assert that certain
strings must or must not be sent to a given local UDP listener.")
    (license license:expat)))

(define-public go-github-com-swaggest-assertjson
  (package
    (name "go-github-com-swaggest-assertjson")
    (version "1.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/swaggest/assertjson")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0nqnk33x4s5mcqjbkpzcj2is7yz4sdqb10ghx1vxwnc0kq8zm9rr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/swaggest/assertjson"
      #:test-flags #~(list "-skip" "TestEquals_message")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (for-each delete-file
                          (list "example_test.go"))))))))
    (native-inputs
     (list go-github-com-bool64-dev
           go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-bool64-shared
           go-github-com-iancoleman-orderedmap
           go-github-com-sergi-go-diff
           go-github-com-yosuke-furukawa-json5
           go-github-com-yudai-golcs))
    (home-page "https://github.com/swaggest/assertjson")
    (synopsis "JSON equality assertions for Golang")
    (description
     "This package provides JSON equality assertions for Golang.")
    (license license:expat)))

(define-public go-github-com-tailscale-depaware
  (package
    (name "go-github-com-tailscale-depaware")
    (version "0.0.0-20250112153213-b748de04d81b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tailscale/depaware")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x6ljpmmdpi5z1iky56akprbhw0z7xsqvvvxvwwh19lkl75gxdf5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tailscale/depaware"))
    (propagated-inputs
     (list go-github-com-pkg-diff
           go-golang-org-x-tools))
    (home-page "https://github.com/tailscale/depaware")
    (synopsis "Dependencies checker for Golang")
    (description
     "This package implements a functionality to scan and report for
dependencies which are checked in to the repository.  It provides a library
and CLI tool.")
    (license license:bsd-3)))

(define-public go-github-com-tdewolff-test
  (package
    (name "go-github-com-tdewolff-test")
    (version "1.0.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tdewolff/test")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ihlcnygwdgxq068b29d3n9n1gdbb2j03sc0al1qk5i5dkvgziyx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tdewolff/test"))
    (home-page "https://github.com/tdewolff/test")
    (synopsis "Go test helper functions")
    (description
     "This package implements a few functions that are useful for io testing,
such as readers and writers that fail after N consecutive reads/writes.")
    (license license:expat)))

(define-public go-github-com-tenntenn-golden
  (package
    (name "go-github-com-tenntenn-golden")
    (version "0.5.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tenntenn/golden")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09w3h7c4z930z91dg7bfs9m680pw9zgqyyikw88gisv1z86y3qlz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tenntenn/golden"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-github-com-josharian-txtarfs
           go-golang-org-x-tools))
    (home-page "https://github.com/tenntenn/golden")
    (synopsis "Utilities for golden file tests")
    (description "This package provides utilities for golden file tests.")
    (license license:expat)))

(define-public go-github-com-tenntenn-modver
  (package
    (name "go-github-com-tenntenn-modver")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tenntenn/modver")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p4402lizz5ny0l49yxa65ryhx09wm8g13lx4pw0nw0s4r06rw3g"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tenntenn/modver"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-github-com-hashicorp-go-version))
    (home-page "https://github.com/tenntenn/modver")
    (synopsis "Utility for Go modules")
    (description "This package provides utilities for Go modules.")
    (license license:expat)))

(define-public go-github-com-tenntenn-text-transform
  (package
    (name "go-github-com-tenntenn-text-transform")
    (version "0.0.0-20250402111347-ba836492e880")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tenntenn/text")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19f302js8pxyqnl189992zp6pl169b4gpgn6wywpdir77vm56pih"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tenntenn/text/transform"
      #:unpack-path "github.com/tenntenn/text"))
    (propagated-inputs
     (list go-golang-org-x-text))
    (home-page "https://github.com/tenntenn/text")
    (synopsis "Text transformation utilities")
    (description "This package provides text transformation utilities in Go.")
    (license license:expat)))

(define-public go-github-com-tetafro-godot
  (package
    (name "go-github-com-tetafro-godot")
    (version "1.5.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tetafro/godot")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17pmszjxsawmqxmrkikziv63asd5v7mrnriikxq2ac00ssabyry8"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-skip" "TestReplace")    ;requires writing to source dir
      #:import-path "github.com/tetafro/godot"))
    (propagated-inputs
     (list go-go-yaml-in-yaml-v3))
    (home-page "https://github.com/tetafro/godot")
    (synopsis "Linter that checks that comments end in a period")
    (description
     "This package checks if comments contain a period at the end of the last
sentence if needed.")
    (license license:expat)))

(define-public go-github-com-timakin-bodyclose
  (package
    (name "go-github-com-timakin-bodyclose")
    (version "0.0.0-20241222091800-1db5c5ca4d67")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/timakin/bodyclose")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0b5kygys5b5v17mnzwy3yxlq7v36fscmr3g8na27303sjnzdd5mk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/timakin/bodyclose"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-github-com-gostaticanalysis-analysisutil))
    (home-page "https://github.com/timakin/bodyclose")
    (synopsis "Static analysis tool for res.Body")
    (description
     "@code{bodyclose} is a static analysis tool which checks whether
@code{res.Body} is correctly closed.")
    (license license:expat)))

(define-public go-github-com-timonwong-loggercheck
  (package
    (name "go-github-com-timonwong-loggercheck")
    (version "0.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/timonwong/loggercheck")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05m425zvdq2crgi47nzb9sjanm4dlv61zj89ap7y8ky6draydl89"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/timonwong/loggercheck"
      #:test-flags
      ;; 2 test group segfault.
      #~(list "-skip" "TestLinter|TestOptions")))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/timonwong/loggercheck")
    (synopsis "Go linter for common logger libraries")
    (description
     "This package provides a Go linter for common logger libraries:
@itemize
@item @code{kitlog}
@item @code{klog}
@item @code{logr}
@item @code{log/slog}
@item @code{zap}
@end itemize")
    (license license:expat)))

(define-public go-github-com-tj-assert
  (package
    (name "go-github-com-tj-assert")
    (version "0.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tj/assert")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1j5swk3fjq1h5fpqkipddz2ccnbidr7qrpm5dpdaflg9q5jnc673"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tj/assert"))
    (propagated-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://github.com/tj/assert")
    (synopsis "Golang @code{testify/assert} but as @code{testify/require}")
    (description
     "Package assert implements the same assertions as the
@url{https://github.com/stretchr/testify, assert} package but stops test
execution when a test fails.")
    (license license:expat)))

(define-public go-github-com-tomarrell-wrapcheck-v2
  (package
    (name "go-github-com-tomarrell-wrapcheck-v2")
    (version "2.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tomarrell/wrapcheck")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0g4s58sawxig3anv5mjh98nw80zj2gjcylkfxihbaxz0n35ba6cx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/tomarrell/wrapcheck/v2"))
    (native-inputs
     (list go-github-com-spf13-viper
           go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-gobwas-glob
           go-golang-org-x-tools
           go-gopkg-in-yaml-v3))
    (home-page "https://github.com/tomarrell/wrapcheck")
    (synopsis "Go linter to check errors are properly wrapped")
    (description
     "This package provides a simple Go linter to check that errors from
external packages are wrapped during return to help identify the error source
during debugging.")
    (license license:expat)))

(define-public go-github-com-tommy-muehle-go-mnd-v2
  (package
    (name "go-github-com-tommy-muehle-go-mnd-v2")
    (version "2.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tommy-muehle/go-mnd")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0j45zxmh1jza54sif7jx2qdw503z2nxvkjccsh3wd8sif0v4jqfc"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "vendor")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tommy-muehle/go-mnd/v2"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/tommy-muehle/go-mnd")
    (synopsis "Magic number detector for Golang")
    (description
     "This package provides a vet analyzer to detect magic numbers.")
    (license license:expat)))

(define-public go-github-com-ultraware-funlen
  (package
    (name "go-github-com-ultraware-funlen")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ultraware/funlen")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z5l1xjq0ymad4x221lb8v3j5a4p1c8r7kajyj9b5hfc9y2mjqcg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ultraware/funlen"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/ultraware/funlen")
    (synopsis "Go linter for function length")
    (description
     "This package is a linter that checks for long functions.  It can check
both on the number of lines and the number of statements.")
    (license license:expat)))

(define-public go-github-com-ultraware-whitespace
  (package
    (name "go-github-com-ultraware-whitespace")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ultraware/whitespace")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1117m5mwf0j3ksgqyjxyyvdk76nl206lvhn65bhc22klgqbrg7lv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ultraware/whitespace"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/ultraware/whitespace")
    (synopsis "Whitespace linter for Go")
    (description
     "This package is a linter that checks for unnecessary newlines at the
start and end of functions, if, for, etc.")
    (license license:expat)))

(define-public go-github-com-uudashr-gocognit
  (package
    (name "go-github-com-uudashr-gocognit")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/uudashr/gocognit")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s4yj8sl8i3m6gm747h5lb76kbfn8lj43rb05vh1r1jws57jr08b"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/uudashr/gocognit"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/uudashr/gocognit")
    (synopsis "Calculate cognitive complexity of Go methods")
    (description
     "This package calculates cognitive complexities of functions (and
methods) in Go source code.")
    (license license:expat)))

(define-public go-github-com-uudashr-iface
  (package
    (name "go-github-com-uudashr-iface")
    (version "1.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/uudashr/iface")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qs7d4nhsw9rkvws5a4vh00ap8w5cfjcg635368p8hm534sc4q90"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/uudashr/iface"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/uudashr/iface")
    (synopsis "Detect overuse of interfaces in Go")
    (description
     "This package provides analyzers that designed to identify the incorrect
use of interfaces, helping developers avoid interface pollution.")
    (license license:asl2.0)))

(define-public go-github-com-viant-assertly
  (package
    (name "go-github-com-viant-assertly")
    (version "0.9.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/viant/assertly")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mli7kfkaz3k4izx76w14qhq5a8bp6x1zw9471idrhg5wxg1mr1r"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/viant/assertly"
      #:test-flags #~(list "-skip" "TestAssertCoalesceWithZero")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; failed to expand macro 1<ds:env[\"USER\"]>3, path:[/]:,
              ;; failed to lookup USER in env.
              (setenv "USER" "guix"))))))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-viant-toolbox))
    (home-page "https://github.com/viant/assertly")
    (synopsis "Data structure testing library)")
    (description
     "This library enables complex data structure testing, specifically:
@itemize
@item realtime transformation or casting of incompatible data types with
directives system
@item consistent way of testing of unordered structures
@item contains, Range, RegExp support on any data structure deeph level
@item switch case directive to provide expected value alternatives based on
actual switch/case input match
@item macro system enabling complex predicate and expression evaluation, and
customization
@end itemize")
    (license license:asl2.0)))

(define-public go-github-com-viant-assertly-bootstrap
  (hidden-package
   (package
     (inherit go-github-com-viant-assertly)
     (arguments
      (list #:tests? #f
            #:import-path "github.com/viant/assertly"
            #:phases
            #~(modify-phases %standard-phases
                (delete 'build))))
      (native-inputs '())
      (propagated-inputs '()))))

(define-public go-github-com-warpfork-go-testmark
  (package
    (name "go-github-com-warpfork-go-testmark")
    (version "0.12.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/warpfork/go-testmark")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06v2x3c5qgbj585a2abksr3hgvgdx61j153rjarqi9cvvzwh1xpr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/warpfork/go-testmark"
      #:test-flags #~(list "-vet=off")))
    (propagated-inputs
     (list go-github-com-warpfork-go-fsx))
    (home-page "https://github.com/warpfork/go-testmark")
    (synopsis "Parser for @code{testmark} format")
    (description
     "@code{go-testmark} is a library to parse, patch data and test fixtures from
Markdown files, using the
@url{https://github.com/warpfork/go-testmark?tab=readme-ov-file#what-is-the-testmark-format,
testmark} format, which itself is a subset of Markdown format.")
    (license (list license:asl2.0 license:expat))))

;; XXX: This project was archived by the owner on Sep 7, 2022.  Consider to
;; remove when nothing depends on it.
(define-public go-github-com-warpfork-go-wish
  (package
    (name "go-github-com-warpfork-go-wish")
    (version "0.0.0-20220906213052-39a1cc7a02d0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/warpfork/go-wish")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rqbxmqwzy1q2zwy3mszp0li0pg8zzh3j9l8wlzr6p1pq2idallq"))
       (patches (search-patches
                 "go-github-com-warpfork-go-wish-fix-tests.patch"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/warpfork/go-wish"
      #:test-flags
      #~(list "-vet=off"
              "-skip" (string-join
                       (list "ExampleGetUnifiedDiffCode"
                             "TestDiff"
                             "TestGoTestOutputFun/non-verbose"
                             "TestGoTestOutputFun/verbose"
                             "TestGoTestOutputTree/non-verbose"
                             "TestGoTestOutputTree/verbose"
                             "TestOmitFilenames"
                             "TestOptions")
                       "|"))))
    (home-page "https://github.com/warpfork/go-wish")
    (synopsis "Test assertions for Golang")
    (description
     "@code{wish} is a test assertion library for Golang, designed to
gracefully enhance standard library testing package and behaviors of the
@command{go test} command.")
    (license license:expat)))

(define-public go-github-com-xen0n-gosmopolitan
  (package
    (name "go-github-com-xen0n-gosmopolitan")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/xen0n/gosmopolitan")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12hpsczihbivy0jqs69h4zzy6askyq1lh410242cmk8av3i0n0sd"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/xen0n/gosmopolitan"))
    (propagated-inputs (list go-golang-org-x-tools go-golang-org-x-text))
    (home-page "https://github.com/xen0n/gosmopolitan")
    (synopsis "Linter for internationalization anti-patterns")
    (description
     "This package checks your Go codebase for code smells that may prove to
be a hindrance to internationalization and/or localization.")
    (license license:gpl3)))

(define-public go-github-com-yagipy-maintidx
  (package
    (name "go-github-com-yagipy-maintidx")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/yagipy/maintidx")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0y4372r9j5izwvq4gcc4sm9qrq8qv2l81ywibm1wm95avw62cj55"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;see: <https://github.com/yagipy/maintidx/issues/9>
      #:import-path "github.com/yagipy/maintidx"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://github.com/yagipy/maintidx")
    (synopsis "Measure maintainibility indices")
    (description
     "This package measures the maintainability index of Go functions.")
    (license license:expat)))

(define-public go-github-com-ykadowak-zerologlint
  (package
    (name "go-github-com-ykadowak-zerologlint")
    (version "0.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ykadowak/zerologlint")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0l5qy8g9sz79z4vbf2f02b9mcfppyrd4h550x4vgh2vm7lnrvhy6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f       ;tests need GO111MODULE=on
      #:import-path "github.com/ykadowak/zerologlint"))
    (propagated-inputs
     (list go-github-com-gostaticanalysis-comment
           go-golang-org-x-tools))
    (home-page "https://github.com/ykadowak/zerologlint")
    (synopsis "Detect incorrect usage of zerolog")
    (description
     "@code{zerologlint} is a linter for @url{https://github.com/rs/zerolog,
zerolog} that can be run with @code{go vet} or through
@url{https://golangci-lint.run/, golangci-lint}.  It detects the wrong usage
of @code{zerolog} that a user forgets to dispatch @code{zerolog.Event} with
@code{Send} or @code{Msg} like functions, in which case nothing will be
logged.")
    (license license:expat)))

(define-public go-github-com-ysmood-goob
  (package
    (name "go-github-com-ysmood-goob")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ysmood/goob")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z4632i1mx9rxslq7b9jd4zg600wangxyirh99fxsv0i2jprak53"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ysmood/goob"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; Tests require GODEBUG="tracebackancestors=N" environment
              ;; setting.
              (setenv "GODEBUG" "tracebackancestors=1000"))))))
    (native-inputs
     (list go-github-com-ysmood-gotrace))
    (home-page "https://github.com/ysmood/goob")
    (synopsis "Go observable pattern library")
    (description
     "Goob is a Go implementation of the observable pattern, providing a
simple way to create observable objects and subscribe to their changes.")
    (license license:expat)))

(define-public go-github-com-ysmood-got
  (package
    (name "go-github-com-ysmood-got")
    (version "0.42.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ysmood/got")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0nlkclkxnmzji6vfacyzl4khfsgdsj8x3m8w33q6f8cr5944vh0y"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ysmood/got"
      #:test-flags
      ;; Tests fail due to: ANSI escape/terminal color differences
      #~(list "-skip" "TestAssertionColor|TestColor")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; Tests require GODEBUG="tracebackancestors=N" environment
              ;; setting.
              (setenv "GODEBUG" "tracebackancestors=1000"))))))
    (native-inputs
     (list go-github-com-sergi-go-diff
           go-github-com-ysmood-gotrace))
    (propagated-inputs
     (list go-github-com-ysmood-gop))
    (home-page "https://github.com/ysmood/got")
    (synopsis "Go test helpers and assertion library")
    (description
     "Got is a Go test helper library that provides assertion functions and
utilities for writing cleaner test code.")
    (license license:expat)))

(define-public go-github-com-ysmood-gotrace
  (package
    (name "go-github-com-ysmood-gotrace")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ysmood/gotrace")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06jzxbi27mknkx5kp5zramca16r9i423dhmlp17r4r75znhklgaz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ysmood/gotrace"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; Tests require GODEBUG="tracebackancestors=N" environment
              ;; setting.
              (setenv "GODEBUG" "tracebackancestors=1000"))))))
    (home-page "https://github.com/ysmood/gotrace")
    (synopsis "Go goroutine tracer")
    (description
     "Gotrace is a Go library for tracing goroutines, useful for debugging
goroutine leaks and understanding goroutine lifecycles.")
    (license license:expat)))

(define-public go-github-com-zeebo-assert
  (package
    (name "go-github-com-zeebo-assert")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zeebo/assert")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xfklg04ic4xl5q7xy913jzvn2v9bxmrsnm4lyjqznninysgs9xb"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zeebo/assert"))
    (home-page "https://github.com/zeebo/assert")
    (synopsis "High-level assertions for tests")
    (description
     "@code{assert} is a testing library that provides high-level assertions API
based on Go @code{testing} library procedures.")
    (license license:cc0)))

(define-public go-gitlab-com-bosi-decorder
  (package
    (name "go-gitlab-com-bosi-decorder")
    (version "0.4.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.com/bosi/decorder")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0g9x5f7mhvdzwki57902qgb4ih2gipkg255nf9hjv30flfnl2294"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "gitlab.com/bosi/decorder"
      #:test-flags #~(list "-vet=off")))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://gitlab.com/bosi/decorder")
    (synopsis "Declaration order and number linter for golang")
    (description
     "This package provides a declaration order linter for Go.  In case of
this tool declarations are @code{type}, @code{const}, @code{var} and
@code{func}.")
    (license license:expat)))

(define-public go-go-abhg-dev-requiredfield
  (package
    (name "go-go-abhg-dev-requiredfield")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/abhinav/requiredfield")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15dccs71is06wi8xi3y2nnwpcpqbsh4pas4iggdr514aix8ljknf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.abhg.dev/requiredfield"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://go.abhg.dev/requiredfield")
    (synopsis "Linter for required struct fields")
    (description
     "This package implements a linter that checks for required fields during
struct initialization.")
    (license license:bsd-3)))

(define-public go-go-abhg-dev-testing-stub
  (package
    (name "go-go-abhg-dev-testing-stub")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/abhinav/stub-go")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04by4hq9lhmz3ij2rdl053nr76l65q5w8w41khxgr5xak8s63yq6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.abhg.dev/testing/stub"))
    (home-page "https://github.com/abhinav/stub-go/tree")
    (synopsis "Trivial stubbing package for Go")
    (description
     "Package stub provides helper functions to replace global variables for testing,
and restore them afterwards.")
    (license license:bsd-3)))

(define-public go-go-bug-st-testifyjson
  (package
    (name "go-go-bug-st-testifyjson")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bugst/go-testifyjson")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02l6x8d1l7hxnqy1a6gwdhbqvxj91v199rkj8awcqm0zrj6r7c2n"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.bug.st/testifyjson"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-itchyny-gojq))
    (home-page "https://go.bug.st/testifyjson")
    (synopsis "Unit-test JSON output in Golang")
    (description
     "Package testifyjson is a collection of utilities and helper function for
unit testing JSON output in Go.")
    (license license:bsd-3)))

(define-public go-go-etcd-io-gofail
  (package
    (name "go-go-etcd-io-gofail")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/etcd-io/gofail")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0wxjaq1v5w0wjyv84af5cazrmv369i1416ar0dx8r9ag1szcfvpc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.etcd.io/gofail"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key import-path #:allow-other-keys)
              (delete-file-recursively
               (string-append "src/" import-path "/examples")))))))
    (native-inputs (list go-github-com-stretchr-testify))
    (home-page "https://pkg.go.dev/go.etcd.io/gofail")
    (synopsis "Failpoints for go")
    (description
     "This package provides an implementation of
@url{http://www.freebsd.org/cgi/man.cgi?query=fail,failpoints} for Golang.")
    (license license:asl2.0)))

(define-public go-go-shabbyrobe-org-gocovmerge
  (package
    (name "go-go-shabbyrobe-org-gocovmerge")
    (version "0.0.0-20230507111327-fa4f82cfbf4d")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.sr.ht/~shabbyrobe/gocovmerge")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sbr6i1m5hjbnlfad8cl8w30949r02c66l85hcmyyd9ka30mqr23"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.shabbyrobe.org/gocovmerge"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://go.shabbyrobe.org/gocovmerge")
    (synopsis "gocovmerge")
    (description
     "Package gocovmerge takes the results from multiple @code{go test
-coverprofile} runs and merges them into one profile.  It is a maintained fork
of @url{https://github.com/wadey/gocovmerge}.")
    (license license:bsd-2)))

(define-public go-go-simpler-org-assert
  (package
    (name "go-go-simpler-org-assert")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-simpler/assert")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pg3yhicggby978n8war9n5zzigr95mvnsipnk6zgsjn6gyvjdm5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go-simpler.org/assert"))
    (home-page "https://go-simpler.org/assert")
    (synopsis "Assertions for the standard testing package")
    (description
     "This package implements assertions for the standard @code{testing}
package, and is a minimalistic replacement for the @code{stretchr/testify}
package.")
    (license license:mpl2.0)))

(define-public go-go-simpler-org-musttag
  (package
    (name "go-go-simpler-org-musttag")
    (version "0.14.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-simpler/musttag")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15kvnppc2q8ay1m8lhag0bmdx08kc68lzv78699qkyi6bcw68ajf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go-simpler.org/musttag"
      #:test-flags #~(list "-skip" "TestAnalyzer")))
    (native-inputs
     (list go-go-simpler-org-assert))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://go-simpler.org/musttag")
    (synopsis "Enforce field tags in (un)marshaled structs")
    (description
     "This package checks that exported fields of a struct passed to a
@code{Marshal}-like function are annotated with the relevant tag.")
    (license license:mpl2.0)))

(define-public go-go-simpler-org-sloglint
  (package
    (name "go-go-simpler-org-sloglint")
    (version "0.7.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/go-simpler/sloglint")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0y5hw79hib5g4fwwr1qdr0k6424vhj0hfs0rj2kxlqfwr3sn99qk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go-simpler.org/sloglint"))
    (propagated-inputs
     (list go-github-com-ettle-strcase
           go-golang-org-x-tools))
    (home-page "https://pkg.go.dev/go-simpler.org/sloglint")
    (synopsis "Ensure consistent code style when using @code{log/slog}")
    (description
     "Package sloglint implements the sloglint analyzer.  The @code{log/slog}
API allows two different types of arguments: key-value pairs and attributes.")
    (license license:mpl2.0)))

(define-public go-go-uber-org-goleak
  (package
    (name "go-go-uber-org-goleak")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/uber-go/goleak")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14rvkxh3znp9jzbdjqdkrly3zfg3rmhgg5845biqqrq17w8jvv5s"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "go.uber.org/goleak"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://pkg.go.dev/go.uber.org/goleak")
    (synopsis "Goroutine leak detector")
    (description
     "Go package to verify that there are no unexpected goroutines running at
the end of a test.")
    (license license:expat)))

(define-public go-go-uber-org-mock
  (package
    (name "go-go-uber-org-mock")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/uber-go/mock")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0svwxxdaix45hy3j4p9r27pqqfk8ghdp20ylp7f0ja97wzx0p1c1"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - github.com/uber-go/mock/bazel
            ;; - github.com/uber-go/mock/mockgen/internal/tests/generics
            ;; - github.com/uber-go/mock/mockgen/internal/tests/typed
            ;; - github.com/uber-go/mock/tools
            (for-each delete-file-recursively
                      (list"bazel"
                           "mockgen/internal/tests/generics"
                           "mockgen/internal/tests/typed"
                           "tools"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "go.uber.org/mock"
      #:test-flags
      ;; Assertions fail in two tests.
      #~(list "-skip" "Test_packageModeParser_parsePackage|TestAliases")))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-mod
           go-golang-org-x-tools))
    (home-page "https://pkg.go.dev/go.uber.org/mock")
    (synopsis "Mocking framework for the Golang")
    (description
     "This package provides a mocking framework which integrates well with
built-in @code{testing} package, but can be used in other contexts too.")
    (license license:asl2.0)))

(define-public go-golang-org-x-lint
  (package
    (name "go-golang-org-x-lint")
    (version "0.0.0-20241112194109-818c5a804067")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/lint")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06ni2jpd3s5bzg2qrry58svakkg9k43gkgkrbk8f8x886qnhnimp"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/lint"))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://golang.org/x/lint")
    (synopsis "Linter for Go source code")
    (description
     "This is a linter for Go source code.  Unlike gofmt, it doesn't reformat
the source code, it only prints out style mistakes.")
    (license license:bsd-3)))

;; XXX: Unmaintained since 2020, see
;; <https://github.com/go-check/check/issues/111>.
(define-public go-gopkg-in-check-v1
  (package
    (name "go-gopkg-in-check-v1")
    (version "1.0.0-20201130134442-10cb98267c6c")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/go-check/check")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1jwxndf8rsyx0fgrp47d99rp55yzssmryb92jfj3yf7zd8rjjljn"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Most tests failed.
      #:tests? #f
      #:import-path "gopkg.in/check.v1"))
    (propagated-inputs
     (list go-github-com-kr-pretty))
    (home-page "https://gopkg.in/check.v1")
    (synopsis "Test framework for the Go language")
    (description "This package provides a test library for the Go language.")
    (license license:bsd-2)))

(define-public go-gopkg-in-dnaeon-go-vcr-v4
  (package
    (name "go-gopkg-in-dnaeon-go-vcr-v4")
    (version "4.0.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dnaeon/go-vcr")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1q84gcwsbnk1i6a540rf9220j80wmfm5gpxhgq5bgw6a18lmbvkk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "gopkg.in/dnaeon/go-vcr.v4"
      #:test-flags #~(list "-vet=off")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'make-test-file-writable
            (lambda* (#:key import-path #:allow-other-keys)
              ;; Tests write to the file: middleware_test.go:42: open
              ;; testdata/middleware.yaml: permission denied
              (with-directory-excursion (string-append "src/" import-path)
                (make-file-writable "examples/testdata/middleware.yaml"))))
          (add-after 'check 'remove-examples
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (delete-file-recursively "examples")))))))
    (propagated-inputs
     (list go-go-yaml-in-yaml-v4))
    (home-page "https://github.com/dnaeon/go-vcr")
    (synopsis "Record and replay your HTTP interactions")
    (description
     "@@code{go-vcr} simplifies testing by recording your HTTP interactions
and replaying them in future runs in order to provide fast, deterministic and
accurate testing of your code.")
    (license license:bsd-2)))

(define-public go-gopkg-in-h2non-gock-v1
  (package/inherit go-github-com-h2non-gock
    (name "go-gopkg-in-h2non-gock-v1")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "gopkg.in/h2non/gock.v1")))))

(define-public go-gopkg-in-go-playground-assert-v1
  (package
    (inherit go-github-com-go-playground-assert-v2)
    (name "go-gopkg-in-go-playground-assert-v1")
    (version "1.2.1")
    (home-page "https://github.com/go-playground/assert")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1h4amgykpa0djwi619llr3g55p75ia0mi184h9s5zdl8l4rhn9pm"))))
    (arguments
     (list #:import-path "gopkg.in/go-playground/assert.v1"))))

(define-public go-gotest-tools-v3
  (package
    (name "go-gotest-tools-v3")
    (version "3.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gotestyourself/gotest.tools")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00kv9j55sgidyya8n0m11sp8ianqy7iknyqhi1qr0ck9mq9bnj1s"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - gotest.tools/x/generics
            (for-each delete-file-recursively
                      (list "x/generics"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "gotest.tools/v3"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; Most of these failing tests can't read test file
                       ;; maybe due to the symlink can't be resolved properly
                       ;; or have assertion not equal.
                       (list "TestEqual_WithGoldenUpdate"
                             "TestMigrateFileReplacesTestingT"
                             "TestMigrateFileWithNamedCmpPackage"
                             "TestMigrateFileWithCommentsOnAssert"
                             "TestMigrateFileConvertNilToNilError"
                             "TestMigrateFileConvertAssertNew"
                             "TestMigrateFileWithExtraArgs"
                             "TestMigrate_AssertAlreadyImported"
                             "TestMigrate_AssertAlreadyImportedWithAlias"
                             "TestWaitOnSocketWithTimeout"
                             "TestWaitOnSocketWithTimeout/connection_to_"
                             ;; poll_test.go:113: assertion failed: string
                             ;; "timeout hit after 10ms: first check never
                             ;; completed" does not contain "assertion failed:
                             ;; 3 (int) != 4 (int)"
                             #$@(if (target-arm?)
                                    '("TestWaitOn_WithCompare")
                                    '()))
                       "|"))))
    (propagated-inputs
     (list go-github-com-google-go-cmp
           go-golang-org-x-tools))
    (home-page "https://gotest.tools")
    (synopsis "gotest.tools")
    (description
     "Package gotesttools is a collection of packages to augment
@code{testing} and support common patterns.

Packages:
@itemize
@item @code{assert} - compare values and fail the test when a comparison fails
@item @code{env} - test code which uses environment variables
@item @code{fs} - create temporary files and compare a filesystem tree to an
expected value
@item @code{golden} - compare large multi-line strings against values frozen
in golden files
@item @code{icmd} - execute binaries and test the output
@item @code{poll} - test asynchronous code by polling until a desired state is
reached
@item @code{skip} - skip a test and print the source code of the condition
used to skip the test
@end itemize")
    (license license:asl2.0)))

(define-public go-honnef-co-go-tools
  (package
    (name "go-honnef-co-go-tools")
    (version "0.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dominikh/go-tools")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19mm7mc5z0xkjhjz2rzb4wlfpyr5hl653g1f8cjnwbfzz6hnbsf1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "honnef.co/go/tools"
      #:unpack-path "honnef.co/go/tools"
      #:test-subdirs
      ;; XXX: To bypass build faileur in
      ;; internal/xtools-internal/typesinternal: relocation target
      ;; golang.org/x/tools/go/types/typeutil.usedIdent not defined.
      #~(list "analysis/..."
              "go/..."
              "internal/passes/buildir"
              "internal/renameio"
              "internal/xtools-internal/aliases"
              "internal/xtools-internal/astutil"
              "internal/xtools-internal/astutil/free"
              "internal/xtools-internal/expect"
              "internal/xtools-internal/gocommand"
              "internal/xtools-internal/graph"
              "internal/xtools-internal/packagestest"
              "internal/xtools-internal/proxydir"
              "internal/xtools-internal/testfiles"
              "internal/xtools-internal/typeparams"
              "internal/xtools-internal/typesinternal/typeindex"
              "internal/xtools-internal/versions"
              "lintcmd/..."
              "pattern"
              "printf"
              "quickfix/..."
              "simple/..."
              "staticcheck/..."
              "unused")
      #:test-flags
      #~(list "-skip" (string-join
                       (list "TestCalls"
                             "TestFree124"
                             "TestOrigin/alias"
                             "TestOrigin/localalias"
                             "TestRmdirAfterGoList_Direct/0s"
                             "TestRmdirAfterGoList_Direct/30s")
                       "|"))))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-golang-org-x-tools-go-expect))
    (propagated-inputs
     (list go-github-com-burntsushi-toml
           go-golang-org-x-exp
           go-golang-org-x-exp-typeparams
           go-golang-org-x-mod
           go-golang-org-x-sync
           go-golang-org-x-tools))
    (home-page "https://staticcheck.dev/")
    (synopsis "Staticcheck advanced Go linter library")
    (description
     "This package provides the Go source code for the @code{go-staticcheck}
advanced Go linter.")
    (license license:expat)))

(define-public go-modernc-org-ccorpus2
  (package
    (name "go-modernc-org-ccorpus2")
    (version "1.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/cznic/ccorpus2")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mwgi0jdj5a595wlllr5rn3gvl7cqz7fnjx28hn3ia9cs1nxkk0a"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "modernc.org/ccorpus2"))
    (home-page "https://gitlab.com/cznic/ccorpus2")
    (synopsis "Continuation of ccorpus using @code{embed.FS}")
    (description
     "This package provides a test corpus of C code.")
    ;; TODO: assets directory provides a lot of example sources for testing
    ;; taken from other projects, check it covered by the licenses.
    (license license:bsd-3)))

(define-public go-modernc-org-scannertest
  (package
    (name "go-modernc-org-scannertest")
    (version "1.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.com/cznic/scannertest")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06hk8pqaihhmfxfprg1fmdl2y8ffvrblm10z7qq3l921jjxc1ch7"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "modernc.org/scannertest"))
    (propagated-inputs
     (list go-modernc-org-lex
           go-modernc-org-lexer))
    (home-page "https://gitlab.com/cznic/scannertest")
    (synopsis "Helpers for automated testing of scanners/lexers/tokenizers")
    (description
     "This package provides helpers for automated testing of
scanners/lexers/tokenizers.")
    (license license:expat)))

(define-public go-mvdan-cc-unparam
  (package
    (name "go-mvdan-cc-unparam")
    (properties '((commit . "2fa3d841b0c8e173319678a0a49267c7aecf488e")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260823230713-2fa3d841b0c8")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mvdan/unparam")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kmdxhd07q9riz98kzs3b42r049mnrg5wg9rakmn7i73x8zj4yrm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "mvdan.cc/unparam"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'remove-failing-test-scripts
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (for-each delete-file
                          (list "testdata/script/impl.txtar"
                                "testdata/script/paramuses.txtar"
                                "testdata/script/stubs.txtar"
                                "testdata/script/typealias.txtar"
                                "testdata/script/usedas.txtar"))))))))
    (native-inputs
     (list go-github-com-rogpeppe-go-internal))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://mvdan.cc/unparam/")
    (synopsis "Find unused parameters in Go")
    (description
     "Reports unused function parameters and results in Go code.")
    (license license:bsd-3)))

(define-public go-pgregory-net-rapid
  (package
    (name "go-pgregory-net-rapid")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/flyingmutant/rapid")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s5rpv88d0kgvbdm9wwk7879w9n5n04g3w3hh33qg3hafpgrfr8s"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "pgregory.net/rapid"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda* (#:key tests? import-path #:allow-other-keys)
              ;; synctest.Run not supported with asynctimerchan!=0
              (setenv "GODEBUG" "asynctimerchan=0"))))))
    (home-page "https://pgregory.net/rapid/")
    (synopsis "Go property-based testing library")
    (description
     "@code{Rapid} is a Go library for property-based testing.

Rapid checks that properties you define hold for a large number of
automatically generated test cases.  If a failure is found, rapid
automatically minimizes the failing test case before presenting it.

Features:
@itemize
@item imperative Go API with type-safe data generation using generics
@item data generation biased to explore \"small\" values and edge cases more
thoroughly
@item fully automatic minimization of failing test cases
@item persistence and automatic re-running of minimized failing test cases
@item support for state machine (\"stateful\" or \"model-based\") testing
@item no dependencies outside the Go standard library
@end itemize")
    (license license:mpl2.0)))

(define-public go-sigs-k8s-io-randfill
  (package
    (name "go-sigs-k8s-io-randfill")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kubernetes-sigs/randfill")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1nk0vk269jw0k155yna43jx9lz4dbzhlhp98jrk8iwqn7k250my6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "sigs.k8s.io/randfill"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://sigs.k8s.io/randfill")
    (synopsis "Fuzz testing for Golang")
    (description
     "Package randfill is a library for populating go objects with random values.")
    (license license:asl2.0)))

(define-public go-znkr-io-diff
  (package
    (name "go-znkr-io-diff")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/znkr/diff")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s3slsr9d21zbcks9c7l3vli2pam2waww4bk63dy4qw9qsgaga90"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - znkr.io/diff/internal/benchmarks
            (delete-file-recursively "internal/benchmarks")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "znkr.io/diff"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-golang-org-x-tools))
    (home-page "https://znkr.io/diff")
    (synopsis "Difference algorithm module for Go")
    (description
     "Package diff provides functions to efficiently compare two slices
similar to the Unix diff command line tool to compare files.")
    (license license:asl2.0)))

;;;
;;; Executables:
;;;

(define-public go-check-sumtype
  (package/inherit go-github-com-alecthomas-go-check-sumtype
    (name "go-check-sumtype")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _)
        "github.com/alecthomas/go-check-sumtype/cmd/go-check-sumtype")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/alecthomas/go-check-sumtype")))
    (native-inputs
     (package-propagated-inputs go-github-com-alecthomas-go-check-sumtype))
    (inputs '())
    (propagated-inputs '())))

(define-public go-ciinfo
  (package/inherit go-github-com-gkampitakis-ciinfo
    (name "go-ciinfo")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-github-com-gkampitakis-ciinfo)
       ((#:tests? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/gkampitakis/ciinfo/ciinfo")))
    (native-inputs
     (package-propagated-inputs go-github-com-gkampitakis-ciinfo))
    (propagated-inputs '())
    (inputs '())))

(define-public go-containedctx
  (package/inherit go-github-com-sivchari-containedctx
    (name "go-containedctx")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/sivchari/containedctx/cmd/containedctx")
       ((#:install-source? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/sivchari/containedctx")))
    (native-inputs
     (package-propagated-inputs go-github-com-sivchari-containedctx))
    (inputs '())
    (propagated-inputs '())))

(define-public go-diff
  (package/inherit go-github-com-sourcegraph-go-diff
    (name "go-diff")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/sourcegraph/go-diff/cmd/go-diff")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/sourcegraph/go-diff")))
    (native-inputs
     (package-propagated-inputs go-github-com-gkampitakis-ciinfo))
    (inputs '())
    (propagated-inputs '())))

(define-public go-dupword
  (package/inherit go-github-com-abirdcfly-dupword
    (name "go-dupword")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/Abirdcfly/dupword/cmd/dupword")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/Abirdcfly/dupword")))
    (native-inputs
     (package-propagated-inputs go-github-com-abirdcfly-dupword))
    (inputs '())
    (propagated-inputs '())))

(define-public go-errcheck
  (package/inherit go-github-com-kisielk-errcheck
    (name "go-errcheck")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? #t #t) #f)
       ((#:skip-build? #t #t) #f)
       ((#:install-source? #t #t) #f)))
    (native-inputs
     (package-propagated-inputs go-github-com-kisielk-errcheck))
    (propagated-inputs '())
    (inputs '())))

(define-public go-ginkgo
  (package/inherit go-github-com-onsi-ginkgo-v2
    (name "ginkgo")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-github-com-onsi-ginkgo-v2)
       ((#:tests? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/onsi/ginkgo/ginkgo")
       ((#:unpack-path _ "") "github.com/onsi/ginkgo")))
    (native-inputs
     (append (package-native-inputs go-github-com-onsi-ginkgo-v2)
             (package-propagated-inputs go-github-com-onsi-ginkgo-v2)))
    (propagated-inputs '())
    (inputs '())
    (description
     (string-append (package-description go-github-com-onsi-ginkgo-v2)
                    "  This package provides an command line interface (CLI)
tool."))))

(define-public go-gci
  (package/inherit go-github-com-daixiang0-gci
    (name "go-gci")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)))
    (native-inputs
     (append (package-native-inputs go-github-com-daixiang0-gci)
             (package-propagated-inputs go-github-com-daixiang0-gci)))
    (propagated-inputs '())
    (inputs '())))

(define-public go-loggercheck
  (package/inherit go-github-com-timonwong-loggercheck
    (name "go-loggercheck")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/timonwong/loggercheck/cmd/loggercheck")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/timonwong/loggercheck")))
    (native-inputs
     (package-propagated-inputs go-github-com-timonwong-loggercheck))
    (inputs '())
    (propagated-inputs '())))

(define-public go-nakedret
  (package/inherit go-github-com-alexkohler-nakedret-v2
    (name "go-nakedret")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/alexkohler/nakedret/v2/cmd/nakedret")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/alexkohler/nakedret/v2")))
    (native-inputs
     (package-propagated-inputs go-github-com-alexkohler-nakedret-v2))
    (inputs '())
    (propagated-inputs '())))

(define-public go-nlreturn
  (package/inherit go-github-com-ssgreg-nlreturn-v2
    (name "go-nlreturn")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/ssgreg/nlreturn/v2/cmd/nlreturn")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/ssgreg/nlreturn/v2")))
    (native-inputs
     (package-propagated-inputs go-github-com-ssgreg-nlreturn-v2))
    (inputs '())
    (propagated-inputs '())))

(define-public go-noctx
  (package/inherit go-github-com-sonatard-noctx
    (name "go-noctx")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/sonatard/noctx/cmd/noctx")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/sonatard/noctx")))
    (native-inputs
     (package-propagated-inputs go-github-com-sonatard-noctx))
    (inputs '())
    (propagated-inputs '())))

(define-public go-nosprintfhostport
  (package/inherit go-github-com-stbenjam-no-sprintf-host-port
    (name "go-nosprintfhostport")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _)
        "github.com/stbenjam/no-sprintf-host-port/cmd/nosprintfhostport")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/stbenjam/no-sprintf-host-port")))
    (native-inputs
     (package-propagated-inputs go-github-com-stbenjam-no-sprintf-host-port))
    (inputs '())
    (propagated-inputs '())))

(define-public go-pgmockproxy
  (package/inherit go-github-com-jackc-pgmock
    (name "go-pgmockproxy")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-github-com-jackc-pgmock)
       ((#:tests? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/jackc/pgmock/pgmockproxy")
       ((#:unpack-path _ "") "github.com/jackc/pgmock")))
    (native-inputs
     (append (package-native-inputs go-github-com-jackc-pgmock)
             (package-propagated-inputs go-github-com-jackc-pgmock)))
    (propagated-inputs '())
    (inputs '())
    (description
     "@code{pgmockproxy} is a PostgreSQL proxy that logs the messages back and
forth between the PostgreSQL client and server.  This can aid in building a
mocking script by running commands against a real server to observe the
results.  It can also be used to debug applications that speak the PostgreSQL
wire protocol without needing to use a tool like Wireshark.")))

(define-public go-pprof
  (package
    (inherit go-github-com-google-pprof)
    (name "go-pprof")
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:import-path "github.com/google/pprof"))
    (description
     (string-append (package-description go-github-com-google-pprof)
                    "  This package provides an command line interface (CLI)
tool."))))

(define-public go-staticcheck
  (package/inherit go-honnef-co-go-tools
    (name "go-staticcheck")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-honnef-co-go-tools)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "honnef.co/go/tools/cmd/staticcheck")))
    (native-inputs (package-propagated-inputs go-honnef-co-go-tools))
    (propagated-inputs '())
    (inputs '())
    (synopsis "Staticcheck advanced Go linter")
    (description
     "Staticcheck is a state of the art linter for the Go programming language.
Using static analysis, it finds bugs and performance issues, offers
simplifications, and enforces style rules.")))

(define-public go-structlayout
  (package/inherit go-honnef-co-go-tools
    (name "go-structlayout")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-honnef-co-go-tools)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "honnef.co/go/tools/cmd/structlayout")))
    (native-inputs (package-propagated-inputs go-honnef-co-go-tools))
    (propagated-inputs '())
    (inputs '())
    (synopsis "Display the layout (field sizes and padding) of structs in Go")
    (description "This package prints the layout of a struct in Go, which is
the byte offset and size of each field, respecting padding.  This information
is printed in human-readable form by default, or as JSON with the @code{-json}
flag.")))

(define-public go-structlayout-optimize
  (package/inherit go-honnef-co-go-tools
    (name "go-structlayout-optimize")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-honnef-co-go-tools)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "honnef.co/go/tools/cmd/structlayout-optimize")))
    (native-inputs (package-propagated-inputs go-honnef-co-go-tools))
    (propagated-inputs '())
    (inputs '())
    (synopsis "Reorder struct fields to minimize the amount of padding in Go")
    (description "This package reads @code{go-structlayout} JSON on stdin and
reorders fields to minimize the amount of padding.  It can emit JSON to feed
into @code{go-structlayout-pretty}.")))

(define-public go-structlayout-pretty
  (package/inherit go-honnef-co-go-tools
    (name "go-structlayout-pretty")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-honnef-co-go-tools)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "honnef.co/go/tools/cmd/structlayout-pretty")))
    (native-inputs (package-propagated-inputs go-honnef-co-go-tools))
    (propagated-inputs '())
    (inputs '())
    (synopsis "Format the output of go-structlayout with ASCII art in Go")
    (description "This package takes @code{go-structlayout}-like JSON and
prints an ASCII fraphic representing the memory layout.")))

(define-public go-tagalign
  (package/inherit go-github-com-4meepo-tagalign
    (name "go-tagalign")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/4meepo/tagalign/cmd/tagalign")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/4meepo/tagalign")))
    (native-inputs (package-propagated-inputs go-github-com-4meepo-tagalign))
    (inputs '())
    (propagated-inputs '())))

(define-public go-tenv
  (package/inherit go-github-com-sivchari-tenv
    (name "go-tenv")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/sivchari/tenv/cmd/tenv")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/sivchari/tenv")))
    (native-inputs (package-propagated-inputs go-github-com-sivchari-tenv))
    (inputs '())
    (propagated-inputs '())))

(define-public go-testdox
  (package
    (inherit go-github-com-bitfield-gotestdox)
    (name "go-testdox")
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/bitfield/gotestdox/cmd/gotestdox"
      #:unpack-path "github.com/bitfield/gotestdox"))
    (description
     (string-append (package-description go-github-com-bitfield-gotestdox)
                    "  This package provides an command line interface (CLI)
tool."))))

(define-public go-wrapcheck
  (package/inherit go-github-com-tomarrell-wrapcheck-v2
    (name "go-wrapcheck")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/tomarrell/wrapcheck/v2/cmd/wrapcheck")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/tomarrell/wrapcheck/v2")))
    (native-inputs
     (append
      (package-native-inputs go-github-com-tomarrell-wrapcheck-v2)
      (package-propagated-inputs go-github-com-tomarrell-wrapcheck-v2)))
    (inputs '())
    (propagated-inputs '())))

(define-public go-wsl
  (package/inherit go-github-com-bombsimon-wsl-v4
    (name "go-wsl")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/bombsimon/wsl/v4/cmd/wsl")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "github.com/bombsimon/wsl/v4")))
    (native-inputs
     (package-propagated-inputs go-github-com-bombsimon-wsl-v4))
    (inputs '())
    (propagated-inputs '())))

(define-public godot
  (package/inherit go-github-com-tetafro-godot
    (name "godot")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "github.com/tetafro/godot/cmd/godot")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #f) #f)
       ((#:unpack-path _ "") "github.com/tetafro/godot")))
    (native-inputs
     (package-propagated-inputs go-github-com-tetafro-godot))
    (propagated-inputs '())
    (inputs '())))

(define-public protogetter
  (package/inherit go-github-com-ghostiam-protogetter
    (name "protogetter")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #f) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/ghostiam/protogetter/cmd/protogetter")
       ((#:unpack-path _ "") "github.com/ghostiam/protogetter")))
    (native-inputs
     (package-propagated-inputs go-github-com-ghostiam-protogetter))
    (propagated-inputs '())
    (inputs '())))

(define-public revive
  (package/inherit go-github-com-mgechev-revive
    (name "revive")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #f) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)))
    (native-inputs
     (append
      (package-native-inputs go-github-com-mgechev-revive)
      (package-propagated-inputs go-github-com-mgechev-revive)))
    (inputs '())
    (propagated-inputs '())))

(define-public unparam
  (package
    (inherit go-mvdan-cc-unparam)
    (name "unparam")
    (arguments
     (list #:tests? #f
           #:install-source? #f
           #:import-path "mvdan.cc/unparam"))))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above by existing packages with similar
;;; functionality or similar names.
;;;
