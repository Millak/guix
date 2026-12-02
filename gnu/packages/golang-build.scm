;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2017-2020 Leo Famulari <leo@famulari.name>
;;; Copyright © 2019 Brian Leung <bkleung89@gmail.com>
;;; Copyright © 2019, 2020 Vagrant Cascadian <vagrant@debian.org>
;;; Copyright © 2020 Danny Milosavljevic <dannym@scratchpost.org>
;;; Copyright © 2020 HiPhish <hiphish@posteo.de>
;;; Copyright © 2020 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2020 Ryan Prior <rprior@protonmail.com>
;;; Copyright © 2020, 2022-2024, 2026 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2021 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2021 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2021 Sarah Morgensen <iskarian@mgsn.dev>
;;; Copyright © 2021 hackeryarn <artemchernyak@gmail.com>
;;; Copyright © 2022 (unmatched-parenthesis <paren@disroot.org>
;;; Copyright © 2023 Artyom V. Poptsov <poptsov.artyom@gmail.com>
;;; Copyright © 2023 Felix Lechner <felix.lechner@lease-up.com>
;;; Copyright © 2023 Katherine Cox-Buday <cox.katherine.e@gmail.com>
;;; Copyright © 2023 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2023 Timo Wilken <guix@twilken.net>
;;; Copyright © 2024 Hilton Chain <hako@ultrarare.space>
;;; Copyright © 2024-2026 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2024 Troy Figiel <troy@troyfigiel.com>
;;; Copyright © 2025 Patrick Norton <patrick.147.norton@gmail.com>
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
;;; Modules (libraries) which are part of the Golang project but outside the
;;; main Golang tree, see <https://pkg.go.dev/golang.org/x>
;;;
;;; Since they are bound to be relied on by many, their dependencies should be
;;; kept minimal, and this module should not depend on other modules
;;; containing Golang packages.
;;;
;;; Please: Try to add new module packages in alphabetic order.
;;;
;;; Code:

(define-module (gnu packages golang-build)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system go)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (gnu packages)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages protobuf))


(define-public go-buf-build-gen-go-bufbuild-protovalidate-protocolbuffers-go
  (package
    (name "go-buf-build-gen-go-bufbuild-protovalidate-protocolbuffers-go")
    (version "0.14.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bufbuild/protovalidate")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vqbs3d42f03xli0k427s4i237gbx8262dvs3jsb7x00pqxwg5gd"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f
      #:import-path "github.com/bufbuild/protovalidate"
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            ;; See: <https://github.com/bufbuild/protovalidate-go/issues/250>.
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (mkdir "build")
                (invoke "protoc"
                        "-Iproto/protovalidate"
                        "--go_out=build"
                        "--go_opt=default_api_level=API_HYBRID"
                        "buf/validate/validate.proto"))))
          (replace 'install
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (let ((output-src (string-append #$output "/src")))
                  (mkdir-p output-src)
                  (copy-recursively "build" output-src))))))))
    (native-inputs
     (list protobuf
           protoc-gen-go))
    (home-page "https://pkg.go.dev/buf.build/gen/go/bufbuild/protovalidate/protocolbuffers/go")
    (synopsis "Semantic validation library for Protobuf")
    (description
     "Protovalidate is the semantic validation library for Protobuf.  It
provides standard annotations to validate common rules on messages and fields,
as well as the ability to use CEL to write custom rules.  It's the next
generation of protoc-gen-validate.")
    (license license:asl2.0)))

(define-public go-cel-dev-expr
  (package
    (name "go-cel-dev-expr")
    (version "0.24.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/google/cel-spec")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fzy5njwzg48h1mqbfhczyq6hxmbq3yzdivkjh1x8ipj19v4hvfl"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "cel.dev/expr"))
    (propagated-inputs
     (list go-google-golang-org-genproto-googleapis-rpc
           go-google-golang-org-protobuf))
    (home-page "https://cel.dev/")
    (synopsis "Common Expression Language")
    (description
     "The Common Expression Language (CEL) implements common semantics for
expression evaluation, enabling different applications to more easily
interoperate.")
    (license license:asl2.0)))

(define-public go-github-com-bradenaw-juniper
  (package
    (name "go-github-com-bradenaw-juniper")
    (version "0.15.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bradenaw/juniper")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dykj5fdxsml61hdibbsk7wnp9ckvrcdyzbmcq0z1di4lw8b8kzl"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; "non-constant format string in call to (*testing.common).Logf"
      #:test-flags
      #~(list "-vet=off")
      #:skip-build? #t
      #:import-path "github.com/bradenaw/juniper"))
    (propagated-inputs (list go-golang-org-x-sync go-golang-org-x-exp))
    (home-page "https://github.com/bradenaw/juniper")
    (synopsis "Extensions to the Go standard library using generics")
    (description
     "Juniper is a library of extensions to the Go standard library using generics,
including containers, iterators, and streams.

@itemize
@item @code{container/tree} contains a @code{Map} and @code{Set} that keep
elements in sorted order. They are implemented using a B-tree, which performs
better than a binary search tree.
@item @code{container/deque} contains a double-ended queue implemented with a
ring buffer.
@item @code{container/xheap} contains a min-heap similar to the standard
library's @code{container/heap} but more ergonomic, along with a
@code{PriorityQueue} that allows setting priorities by key.
@item @code{container/xlist} contains a linked-list similar to the standard
library's @code{container/list}, but type-safe.
@item @code{xslices} contains some commonly-used slice operations, like
@code{Chunk}, @code{Reverse}, @code{Clear}, and @code{Join}.
@item @code{iterator} contains an iterator interface used by the containers,
along with functions to manipulate them, like @code{Map}, @code{While}, and
@code{Reduce}.
@item @code{stream} contains a stream interface, which is an iterator that can
fail. Useful for iterating over collections that require I/O. It has most of
the same combinators as @code{iterator}, plus some extras like @code{Pipe} and
@code{Batch}.
@item @code{parallel} contains some shorthand for common uses of goroutines to
process slices, iterators, and streams in parallel, like
@code{parallel.MapStream}.
@item @code{xsort} contains extensions to the standard library package
@code{sort}. Notably, it also has the definition for @code{xsort.Less}, which
is how custom orderings can be defined for sorting and also for ordered
collections like from @code{container/tree}.
@item You can probably guess what's in the packages @code{xerrors},
@code{xmath}, @code{xmath/xrand}, @code{xsync}, and @code{xtime}.
@end itemize")
    (license license:expat)))

(define-public go-github-com-ebitengine-purego
  (package
    (name "go-github-com-ebitengine-purego")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ebitengine/purego")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qkjn7xswbfrly8bwryww0jwfdasig9bfx24dnwryz8iakkyww6f"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ebitengine/purego"
      ;; TODO: This failed test should be proper checked.
      ;; ld:
      ;; /tmp/guix-build-go-github-com-ebitengine-purego-0.9.0.drv-0/ccguQKNs.o:
      ;; relocation R_X86_64_32 against `.bss' can not be used when making a
      ;; shared object; recompile with -fPIC ld: failed to set dynamic section
      ;; sizes: bad value collect2: error: ld returned 1 exit status
      #:test-flags #~(list "-skip" "TestNestedDlopenCall")))
    (home-page "https://github.com/ebitengine/purego")
    (synopsis "Library for calling C functions from Go without Cgo")
    (description
     "This package provides a library for calling C functions from Go without
Cgo.

Features:
@itemize
@item build for other platforms easily without a C compiler
@item efficiently cache entirely Go builds
@item using Cgo generates a C wrapper function for each C function called
@item load symbols at runtime and use it as a plugin system
@item call into other languages that are compiled into shared objects
@item works even with @code{CGO_ENABLED=1} so incremental porting is possible
@end itemize")
    (license license:asl2.0)))

(define-public go-github-com-goccmack-gocc
  (package
    (name "go-github-com-goccmack-gocc")
    (version "1.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/goccmack/gocc")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rv0v0k13lql0z9s9bffkjsan32a0i0m8405w3xng1y0jk3706mh"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/goccmack/gocc"
      ;; Test requiring gocc in PATH.
      #:test-flags #~(list "-skip" "TestEmptyKeyword")))
    (propagated-inputs
     (list go-golang-org-x-mod))
    (home-page "https://github.com/goccmack/gocc")
    (synopsis "Parser/Scanner Generator")
    (description
     "Gocc is a compiler kit for Go written in Go.  Gocc generates lexers and
parsers or stand-alone DFAs or parsers from a BNF.  Lexers are DFAs, which
recognise regular languages. Gocc lexers accept UTF-8 input.  Gocc parsers are
PDAs, which recognise LR-1 languages.  Optional LR1 conflict handling
automatically resolves shift / reduce and reduce / reduce conflicts.")
    (license license:asl2.0)))

(define-public go-github-com-golang-glog
  (package
    (name "go-github-com-golang-glog")
    (version "1.2.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golang/glog")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15gza8cb5qs8brwqjn1lpbm9p5z5332m44gmxz9m0qxkr27lcmhr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/golang/glog"
      #:test-flags #~(list "-vet=off")))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (home-page "https://github.com/golang/glog")
    (synopsis "Leveled execution logs for Golang")
    (description
     "This package implements logging analogous to C++ package
@url{https://github.com/google/glog,glog} INFO/ERROR/V setup.  It provides
functions that have a name matched by regex:.")
    (license license:asl2.0)))

(define-public go-github-com-golang-protobuf
  (package
    (name "go-github-com-golang-protobuf")
    (version "1.5.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/golang/protobuf")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bk7sa9ymi87hd2fv9jamxnxb3qjriamf2nsm8avp6ka37mrkz01"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/golang/protobuf"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-google-golang-org-protobuf))
    (home-page "https://github.com/golang/protobuf")
    (synopsis "Go support for Protocol Buffers")
    (description
     "This package provides Go support for the Protocol Buffers data
serialization format.")
    (license license:bsd-3)))

(define-public go-github-com-google-btree
  (package
    (name "go-github-com-google-btree")
    (version "1.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/btree")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k3jfj24sp4qk494wxj055vf5fjwskiydscy4a42s5jiwgcjr9gz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/google/btree"))
    (home-page "https://github.com/google/btree")
    (synopsis "Simple, ordered, in-memory data structure for Go programs")
    (description
     "This package provides an in-memory B-Tree implementation for Go, useful
as an ordered, mutable data structure.")
    (license license:asl2.0)))

(define-public go-github-com-google-go-cmdtest
  (package
    (name "go-github-com-google-go-cmdtest")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/go-cmdtest")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zkghc60ymxmg19j90r6j7clq3xifh5m9kg1bgr4zpr5sv148x72"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/google/go-cmdtest"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-source
            (lambda _
              (substitute* "src/github.com/google/go-cmdtest/cmdtest_test.go"
                ;; Since Go 1.24, fmt procedures are checked to use a constant
                ;; format string.
                (("t.Errorf\\(diff)")
                 "t.Errorf(\"%s\", diff)")))))))
    (propagated-inputs
     (list go-github-com-google-renameio go-github-com-google-go-cmp))
    (home-page "https://github.com/google/go-cmdtest")
    (synopsis "Testing for your CLI")
    (description
     "The cmdtest package simplifies testing of command-line interfaces.  It
provides a simple, cross-platform, shell-like language to express command
execution.  It can compare actual output with the expected output, and can
also update a file with new \"golden\" output that is deemed correct.")
    (license license:asl2.0)))

(define-public go-github-com-google-go-cmp
  (package
    (name "go-github-com-google-go-cmp")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/go-cmp")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1cys8lz68za30z5cabvwrpnv2pg1ppqxdncmiz8iy2j624a5kg15"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/google/go-cmp/cmp"
      #:unpack-path "github.com/google/go-cmp"
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? import-path inputs #:allow-other-keys)
              (when tests?
                ;; The tests fail when run with gccgo.
                (let ((gccgo? (false-if-exception
                               (search-input-file inputs "/bin/gccgo"))))
                  (if gccgo?
                      (format #t "skipping tests with gccgo compiler~%")
                      ;; XXX: Workaround for go-build-system's lack of Go
                      ;; modules support.
                      (with-directory-excursion (string-append "src/" import-path)
                        (invoke "go" "test" "-v" "./..."))))))))))
    (synopsis "Determine equality of values in Go")
    (home-page "https://github.com/google/go-cmp")
    (description
     "This package is intended to be a more powerful and safer
alternative to @code{reflect.DeepEqual} for comparing whether two values are
semantically equal.")
    (license license:bsd-3)))

(define-public go-github-com-google-renameio
  (package
    (name "go-github-com-google-renameio")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/renameio")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13vc7p43zz5pmgli4k18b15khxpca1zd8v1ga0ryq7ddyz55fg7i"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/google/renameio"))
    (home-page "https://github.com/google/renameio/")
    (synopsis "Atomically create or replace a file or symbolic link")
    (description
     "@code{renameio} Go package provides a way to atomically create or
replace a file or symbolic link.")
    (license license:asl2.0)))

(define-public go-github-com-google-renameio-v2
  (package/inherit go-github-com-google-renameio
    (name "go-github-com-google-renameio-v2")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/renameio")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13vc7p43zz5pmgli4k18b15khxpca1zd8v1ga0ryq7ddyz55fg7i"))))
    (arguments
     (list
      #:import-path "github.com/google/renameio/v2"))))

(define-public go-github-com-google-uuid
  (package
    (name "go-github-com-google-uuid")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/uuid")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "131d01minir79dq6d4jq55018343yidl5cs2bfhynx1klnr7ssam"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/google/uuid"))
    (home-page "https://github.com/google/uuid/")
    (synopsis "Generate and inspect UUIDs based on RFC 4122 and DCE 1.1")
    (description
     "The uuid package generates and inspects UUIDs based on RFC 4122 and DCE
1.1: Authentication and Security Services.")
    (license license:bsd-3)))

(define-public go-github-com-ledongthuc-pdf
  (package
    (name "go-github-com-ledongthuc-pdf")
    (version "0.0.0-20261125152515-e8918f005efa")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ledongthuc/pdf")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0k691mqadidsfc2sk2jl1n2zzv2nqmlzdlghgv1hwq8bs7a9qk3n"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ledongthuc/pdf"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-build
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (substitute* "pdfpasswd/main.go"
                  ((" // import .*") ""))))))))
    (home-page "https://github.com/ledongthuc/pdf")
    (synopsis "PDF Reader in Go")
    (description
     "Package pdf implements reading of PDF files. It's an alternative fork of
@url{https://github.com/rsc/pdf}.")
    (license license:bsd-3)))

(define-public go-github-com-magefile-mage
  (package
    (name "go-github-com-magefile-mage")
    (version "1.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/magefile/mage")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zjglw9ra0mc77d6i3yavhihp94qzr9rqx1lhs9whm3qw7gyz4v9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/magefile/mage"
      #:test-flags
      #~(list "-tags" "CI"
              "-skip" (string-join
                       ;; Some tests need the "mage" binary to bootstrap
                       ;; tests, other fail on comparing output of options.
                       (list "TestBootstrap"
                             "TestGoModules"
                             "TestGoRun"
                             "TestInvalidAlias"
                             "TestMagefilesFolderMixedWithMagefiles"
                             "TestNoArgNoDefaultList"
                             "TestTimeout"
                             "TestWrongDependency")
                       "|"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (home-page "https://github.com/magefile/mage")
    (synopsis "Make/rake-like dev tool for Golang")
    (description
     "Mage is a make-like build tool using for Go.  It implements a
functionality of writing plain-old go functions which Mage automatically uses
as Makefile-like runnable targets consistent across a project.  This package
provides a source library and built command @command{mage}.")
    (license license:asl2.0)))

(define-public go-github-com-matttproud-golang-protobuf-extensions
  (package
    (name "go-github-com-matttproud-golang-protobuf-extensions")
    (version "1.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/matttproud/golang_protobuf_extensions")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xqsf9vpcrd4hp95rl6kgmjvkv1df4aicfw4l5vfcxcwxknfx2xs"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/matttproud/golang_protobuf_extensions"))
    (propagated-inputs
     (list go-github-com-golang-protobuf))
    (home-page "https://github.com/matttproud/golang_protobuf_extensions")
    (synopsis "Support for streaming Protocol Buffer messages for Golang")
    (description
     "This package provides various Protocol Buffer extensions for the Go
language (golang), namely support for record length-delimited message
streaming.")
    (license license:asl2.0)))

(define-public go-github-com-matttproud-golang-protobuf-extensions-v2
  (package
    (name "go-github-com-matttproud-golang-protobuf-extensions-v2")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://github.com/matttproud/golang_protobuf_extensions")
         (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0jw4vjycwx0a82yvixmp25805krdyqd960y8lnyggllb6br0vh41"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/matttproud/golang_protobuf_extensions/v2"
      #:skip-build? #t))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-github-com-golang-protobuf
           go-google-golang-org-protobuf))
    (home-page "https://github.com/matttproud/golang_protobuf_extensions")
    (synopsis "Streaming Protocol Buffers in Go")
    (description
     "This package provides various Protocol Buffer extensions for the Go
language, namely support for record length-delimited message streaming.")
    (license license:asl2.0)))

(define-public go-github-com-mmcloughlin-avo
  (package
    (name "go-github-com-mmcloughlin-avo")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mmcloughlin/avo")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lv771lb9nxaxqiz7l83k35rc82588xihixxrik6yapg13v675mp"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/mmcloughlin/avo"))
    (propagated-inputs
     (list go-golang-org-x-arch
           go-golang-org-x-sys
           go-golang-org-x-tools))
    (home-page "https://github.com/mmcloughlin/avo")
    (synopsis "Generate x86 Assembly with Go")
    (description
     "The avo package presents a familiar assembly-like interface that
simplifies development without sacrificing performance.")
    (license license:bsd-3)))

;; XXX: This repository has been archived by the owner on Dec 1, 2021. It is
;; now read-only.
(define-public go-github-com-pkg-errors
  (package
    (name "go-github-com-pkg-errors")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pkg/errors")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1761pybhc2kqr6v5fm8faj08x9bql8427yqg6vnfv6nhrasx1mwq"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Tests fail with a newer version of Golang (1.21) due to some API
      ;; changes in how the module path is calculated which is not reflected
      ;; in tests.
      #:tests? #f
      #:import-path "github.com/pkg/errors"))
    (home-page "https://github.com/pkg/errors")
    (synopsis "Go error handling primitives")
    (description
     "This package provides @code{error}, which offers simple error handling
primitives in Go.")
    (license license:bsd-2)))

(define-public go-github-com-twitchyliquid64-golang-asm
  (package
    (name "go-github-com-twitchyliquid64-golang-asm")
    (version "0.15.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/twitchyliquid64/golang-asm")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1akw41i0snxqw9lqzmnn4gx6hd5js5dr1vmfkm49wxans4k14vw4"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/twitchyliquid64/golang-asm"
      #:test-flags
      #~(list "-vet=off")))   ;Go@1.24 forces vet, but tests are not ready yet.
    (home-page "https://github.com/twitchyliquid64/golang-asm")
    (synopsis "Assembler from the Go compiler, in library form")
    (description
     "This package provides a mirror of the assembler from the Go compiler, with
import paths re-written for the assembler to be functional as a standalone
library.")
    (license license:bsd-3)))

(define-public go-github-com-yuin-goldmark
  (package
    (name "go-github-com-yuin-goldmark")
    (version "1.8.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/yuin/goldmark")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ibzl8m4f01zdsxgg96fryh3hfy0y5rmlch5kz67h94akr9syw4h"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/yuin/goldmark"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                ;; We need to extend the timeout on some architectures.
                ;; 64 is the default in extra_test.go.
                (setenv "GOLDMARK_TEST_TIMEOUT_MULTIPLIER"
                        (number->string (* 64 5)))))))))
    (home-page "https://github.com/yuin/goldmark/")
    (synopsis "Markdown parser")
    (description
     "This package provides a markdown parser.")
    (license license:expat)))

(define-public go-github-com-yuin-goldmark-v2
  (package
    (inherit go-github-com-yuin-goldmark)
    (name "go-github-com-yuin-goldmark-v2")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/yuin/goldmark")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pz5k0890hjfwr2zl5rlj05hxyqbbz1zff6ldgdq4m2803xx7hqi"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/yuin/goldmark"
      ;; panic: exit status 1: go: modules disabled by GO111MODULE=off; see
      ;; 'go help modules'.
      #:test-flags #~(list "-skip" "TestDoc")))))

(define-public go-github-com-yuin-goldmark-emoji
  (package
    (name "go-github-com-yuin-goldmark-emoji")
    (version "1.0.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/yuin/goldmark-emoji")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09n5ws797ma47kj0jwg0g2gkwq899kb40ny62r9f44wg6dkrpppr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/yuin/goldmark-emoji"))
    (propagated-inputs
     (list go-github-com-yuin-goldmark))
    (home-page "https://github.com/yuin/goldmark-emoji")
    (synopsis "Emoji extension for the goldmark markdown parser")
    (description
     "This package provides an emoji is a extension for the
@url{http://github.com/yuin/goldmark,goldmark}.")
    (license license:expat)))

(define-public go-github-com-yuin-goldmark-emoji-v2
  (package
    (inherit go-github-com-yuin-goldmark-emoji)
    (name "go-github-com-yuin-goldmark-emoji-v2")
    (version "2.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/yuin/goldmark-emoji")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19n6ghl71b2lmf6zy7pg5q3mjawjnmgc55lfasbn3r4qy89y5kww"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/yuin/goldmark-emoji/v2"))
    (propagated-inputs
     (list go-github-com-yuin-goldmark-v2))))

(define-public go-golang-org-x-arch
  (package
    (name "go-golang-org-x-arch")
    (version "0.30.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/arch")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fy4zd7a7n7fm4ikypdd35yr041hanhmaddv7difn87yccx2bpx1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/arch"
      #:test-subdirs #~(list "arm/..."
                             "arm64/..."
                             "loong64/..."
                             "ppc64/..."
                             ;; "riscv64/..."; failed to build tests
                             "s390x/..."
                             "x86/...")))
    (native-inputs
     (list go-rsc-io-pdf))
    (home-page "https://go.googlesource.com/arch")
    (synopsis "Machine architecture information used by the Go toolchain")
    (description
     "This package provides a machine architecture information used by the Go
toolchain.  The parts needed in the main Go repository are copied in.")
    (license license:bsd-3)))

(define-public go-golang-org-x-crypto
  (package
    (name "go-golang-org-x-crypto")
    (version "0.56.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/crypto")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g8ih6bkhwwbfgcyrnsn564cx1531hv7927bz0r1vh9qhsnwi0z4"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately.
            (for-each delete-file-recursively
                      (list "argon2/_asm"
                            "blake2b/_asm/AVX2"
                            "blake2b/_asm/standard"
                            "blake2s/_asm"
                            "chacha20poly1305/_asm"
                            "internal/poly1305/_asm"
                            "salsa20/salsa/_asm"
                            "x509roots/fallback"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/crypto"
      ;; panic: testing: test using t.Setenv or t.Chdir can not use t.Parallel
      #:test-flags #~(list "-skip" "TestWithPebble")
      #:phases
      #~(modify-phases %standard-phases
          ;; Network access required: go mod download -json
          ;; github.com/google/wycheproof@v0.0.0-20191219022705-2196000605e4.
          ;;
          ;; internal/wycheproof/wycheproof_test.go
          ;; Download the JSON test files from github.com/google/wycheproof
          ;; using `go mod download -json` so the cached source of the testdata
          ;; can be used in the following tests.
          ;;
          ;; <https://github.com/google/wycheproof> ->
          ;; <https://github.com/C2SP/wycheproof>
          ;;
          ;; The structs for these tests are generated from the schemas
          ;; provided in
          ;; <https://github.com/google/wycheproof/tree/master/schemas> using
          ;; <https://github.com/a-h/generate>.
          (add-after 'unpack 'remove-test-files
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (for-each delete-file
                          (find-files "internal/wycheproof" ".*_test\\.go$"))))))))
    (native-inputs
     (list go-golang-org-x-net-bootstrap
           go-golang-org-x-text-bootstrap))
    (propagated-inputs
     (list go-golang-org-x-sys
           go-golang-org-x-term))
    (home-page "https://go.googlesource.com/crypto/")
    (synopsis "Supplementary cryptographic libraries in Go")
    (description
     "This package provides supplementary cryptographic libraries for the Go
language.")
    (license license:bsd-3)))

(define-public go-golang-org-x-crypto-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-crypto)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/crypto"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-crypto-x509roots-fallback
  (package
    (name "go-golang-org-x-crypto-x509roots-fallback")
    (version "0.0.0-20260921070245-7a4a4d6beae2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/crypto")
             (commit (go-version->git-ref version
                                          #:subdir "x509roots/fallback"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bs3pnbi6vbs3xn9qf7j1fmwrybrkx7yr8ghdpzr5v0dg5bj6052"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/crypto/x509roots/fallback"
      #:unpack-path "golang.org/x/crypto"))
    (home-page "https://go.googlesource.com/crypto")
    (synopsis "Fallback X.509 trusted roots")
    (description
     "Package fallback embeds a set of fallback X.509 trusted roots in the
application by automatically invoking
@url{https://pkg.go.dev/crypto/x509#SetFallbackRoots, x509.SetFallbackRoots}}.
This allows the application to work correctly even if the operating system
does not provide a verifier or system roots pool.")
    (license license:bsd-3)))

(define-public go-golang-org-x-exp
  (package
    (name "go-golang-org-x-exp")
    (properties '((commit . "e88cd73687aa969fbec16261e6c467ab22a053f2")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260824195058-e88cd73687aa")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/exp")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0krgskxx4c6q7kmpcik2pd1a1nkafabllnz3wx5f23qfrqrmcvpa"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately.
            (for-each delete-file-recursively
                      (list "event" "jsonrpc2" "shiny" "sumdb" "typeparams"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/exp"
      #:test-flags
      #~(list "-skip"
              (string-join
               (list
                ;; gorelease_test.go:310: error running `go mod init`: go:
                ;; modules disabled by GO111MODULE=off; see 'go help modules'
                "TestRelease_gitRepo_uncommittedChanges"
                ;; constraints_test.go:104:
                ;; /gnu/store/<hash>-go-1.24.3/lib/go/bin/go
                ;; mod tidy: exit status 1 go: modules disabled by
                ;; GO111MODULE=off; see 'go help modules'
                "TestFailure")
               "|"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-benchmarks
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (delete-file-recursively "slog/benchmarks")))))))
    (native-inputs
     (list go-golang-org-x-tools-go-packages-packagestest))
    (propagated-inputs
     (list go-github-com-google-go-cmp
           go-golang-org-x-mod
           go-golang-org-x-tools))
    (home-page "https://go.googlesource.com/exp")
    (synopsis "Experimental and deprecated Go packages")
    (description
     "This subrepository holds experimental and deprecated (in the @code{old}
directory) packages.")
    (license license:bsd-3)))

(define-public go-golang-org-x-exp-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-exp)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/exp"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-exp-typeparams
  (package
    (name "go-golang-org-x-exp-typeparams")
    ;; Note: Beware, the updater gets this wrong.  Take the latest version
    ;; string from
    ;; <https://pkg.go.dev/golang.org/x/exp/typeparams?tab=versions>.
    (version "0.0.0-20251009144603-d2f985daa21b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/exp")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kn9bcbrkdvg4f8kvc0cdahyyy72w2jf9v9c95k67k0b46fwh3i6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/exp/typeparams"
      #:unpack-path "golang.org/x/exp"
      ;; Could not import go/ast (can't find import: "go/ast").
      #:test-flags #~(list "-skip" "TestAPIConsistency")))
    (home-page "https://pkg.go.dev/golang.org/x/exp/typeparams")
    (synopsis "Golang common utilities for writing tools")
    (description
     "Package typeparams contains common utilities for writing tools that
interact with generic Go code, as introduced with Go 1.18.

Many of the types and functions in this package are proxies for the new APIs
introduced in the standard library with Go 1.18.  For example, the
typeparams.Union type is an alias for @code{go/types.Union}, and the
@code{ForTypeSpec} function returns the value of the
@code{go/ast.TypeSpec.TypeParams} field.  At Go versions older than 1.18 these
helpers are implemented as stubs, allowing users of this package to write code
that handles generic constructs inline,even if the Go version being used to
compile does not support generics.")
    (license license:bsd-3)))

(define-public go-golang-org-x-image
  (package
    (name "go-golang-org-x-image")
    (version "0.45.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/image")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fyaf0hgqzgav1y5zqwvldkwwszi1wgwwv3ibhlw20d0bxb993m0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/image"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key import-path #:allow-other-keys)
              (delete-file-recursively
               (string-append "src/" import-path "/example")))))))
    (propagated-inputs
     (list go-golang-org-x-sys
           go-golang-org-x-text))
    (home-page "https://pkg.go.dev/golang.org/x/image")
    (synopsis "Supplemental Go image libraries")
    (description
     "This package provides supplemental Go libraries for image processing.")
    (license license:bsd-3)))

(define-public go-golang-org-x-image-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-image)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/image"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-mobile
  (package
    (name "go-golang-org-x-mobile")
    (properties '((commit . "4776eadac327bcb80cebc7413c91f8b4abf8ffa1")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260821190718-4776eadac327")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/mobile")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ccb576fbk3zgsvz8rjvpbc3j7n78nzpv50fn2nqa1snjmw7ig2b"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:test-flags
      #~(list "-skip"
              (string-join
               ;; Permission denied to read or write go.mod file.
               (list "TestDocs/Modules"
                     "TestGobind/Modules"
                     ;; build_test.go:100: cannot set -o when building
                     ;; non-main package
                     "TestAndroidBuild"
                     ;; iOS test fails; bind_test.go:460: error message does
                     ;; not contain "go.dev/issue/77183".
                     "TestBindMissingMobileModule"
                     ;; archNDK() in cmd/gomobile/env.go only maps GOARCH 386
                     ;; and amd64 (plus arm64 on darwin) and panics otherwise,
                     ;; so TestInit crashes with "unsupported GOARCH" on
                     ;; non-x86 Linux.
                     #$@(if (target-x86?)
                            '()
                            '("TestInit"))
                     ;; panic: unsupported GOARCH: arm64 [recovered,
                     ;; repanicked]
                     #$@(if (target-aarch64?)
                            '("TestBuildEnvInitCleanup")
                            '()))
               "|"))
      #:import-path "golang.org/x/mobile"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-examples
            (lambda* (#:key import-path #:allow-other-keys)
              (delete-file-recursively
               (string-append "src/" import-path "/example")))))))
    (native-inputs
     (list go-golang-org-x-tools-go-packages-packagestest))
    (inputs
     (list openal
           mesa))
    (propagated-inputs
     (list #;go-golang-org-x-exp-shiny
           go-golang-org-x-image
           go-golang-org-x-mod
           go-golang-org-x-sync
           go-golang-org-x-tools))
    (home-page "https://golang.org/x/mobile")
    (synopsis "Mobile devices support for Golang")
    (description
     "This package implements a functionality for using Go on mobile platforms.")
    (license license:bsd-3)))

(define-public go-golang-org-x-mod
  (package
    (name "go-golang-org-x-mod")
    (version "0.40.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/mod")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06cblp63sdb5069am55rfga3yx16mmvk2jz6iwcskvar7q5p1nf0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/mod"
      ;; Test tries to access:
      ;; "http://ct.googleapis.com/logs/argon2020/ct/v1/get-sth": dial tcp:
      ;; lookup ct.googleapis.com
      #:test-flags #~(list "-skip" "TestCertificateTransparency")))
    (native-inputs
     (list go-golang-org-x-tools-bootstrap))
    (home-page "https://golang.org/x/mod")
    (synopsis "Tools to work directly with Go module mechanics")
    (description
     "This repository holds packages for writing tools that work directly
with Go module mechanics.  That is, it is for direct manipulation of Go
modules themselves.

The specific case of loading packages should still be done by invoking the
@command{go} command, which remains the single point of truth for package
loading algorithms.")
    (license license:bsd-3)))

(define-public go-golang-org-x-mod-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-mod)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/mod"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-net
  (package
    (name "go-golang-org-x-net")
    (version "0.58.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/net")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06hrivsa2j32pgmqv5lrf291fjq9bgfnninhv7mbcinljm0a8cvw"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/net"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; gotrack_test.go:24: did not see panic from check in
                       ;; other goroutine
                       (list "TestGoroutineLock"
                             ;; Golang does not support "-race" on ARM, one
                             ;; test fails with error: ThreadSanitizer:
                             ;; unsupported VMA range.
                             #$@(if (target-arm?) '("TestRace") '()))
                       "|"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda* (#:key tests? import-path #:allow-other-keys)
              ;; See: <https://go.dev/blog/synctest>.
              (setenv "GODEBUG" "asynctimerchan=0"))))))
    (propagated-inputs
     (list go-golang-org-x-crypto
           go-golang-org-x-sys
           go-golang-org-x-term
           go-golang-org-x-text))
    (home-page "https://go.googlesource.com/net")
    (synopsis "Go supplemental networking libraries")
    (description
     "This package provides supplemental Go networking libraries.")
    (license license:bsd-3)))

(define-public go-golang-org-x-net-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-net)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/net"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-sync
  (package
    (name "go-golang-org-x-sync")
    (version "0.22.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/sync")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fabk6ys8hbhc454glbix8bg2g06bpm8fwyd4gkrzlhcy38yb62m"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/sync"))
    (home-page "https://go.googlesource.com/sync/")
    (synopsis "Additional Go concurrency primitives")
    (description
     "This package provides Go concurrency primitives in addition to the ones
provided by the language and @code{sync} and @code{sync/atomic} packages.
The package provides several Golang submodules:
@itemize
@item @code{errgroup} - synchronization, error propagation, and Context
cancellation for groups of goroutines working on subtasks of a common task
@item @code{semaphore} - a weighted semaphore implementation
@item @code{singleflight} - a duplicate function call suppression mechanism
@item @code{syncmap} - a concurrent map implementation
@end itemize")
    (license license:bsd-3)))

(define-public go-golang-org-x-sync-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-sync)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/sync"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-sys
  (package
    (name "go-golang-org-x-sys")
    (version "0.47.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/sys")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16jnfsdfwwnldkspgnyhi70br0y3ygl8r7wm08yd3s4dff93xpaa"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:test-flags
      #~(list #$@(if (target-arm?)
                     '("-skip" (string-join
                                (list "TestParseOrigDstAddr/udp4"
                                      "TestIoctlGetEthtoolDrvinfo"
                                      "TestIoctlGetEthtoolTsInfo"
                                      "TestRlimitAs")
                                "|"))
                     '()))
      #:import-path "golang.org/x/sys"))
    (home-page "https://go.googlesource.com/sys")
    (synopsis "Go support for low-level system interaction")
    (description
     "This package provides supplemental libraries offering Go support for
low-level interaction with the operating system.")
    (license license:bsd-3)))

;; This is the only one dependency for esbuild, which is the main tool to
;; produce all Node packages, keep it away from other golang.
(define-public go-golang-org-x-sys-for-esbuild
  (hidden-package
   (package
     (inherit go-golang-org-x-sys)
     (name "go-golang-org-x-sys")
     (version "0.25.0")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
              (url "https://go.googlesource.com/sys")
              (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "0hdysrba8imiifb4ksjgbhkzhk1mksm1g3fj59i3bas1zdc5lbgp"))))
     (arguments
     (list
      #:skip-build? #t
      #:phases
      (if (target-ppc32?)
          #~(modify-phases %standard-phases
              (add-after 'unpack 'patch-for-unsupported-architecture
                (lambda* (#:key import-path #:allow-other-keys)
                  (with-directory-excursion (string-append "src/" import-path)
                    (with-output-to-file "cpu/cpu_ppc.go"
                      (lambda ()
                        (format #t "//go:build ppc~@
                                ~@
                                package cpu~@
                                ~@
                                const cacheLineSize = 32~@
                                func initOptions() {}~%")))))))
          #~%standard-phases)
      #:test-flags
      #~(list #$@(cond
                   ;; TODO: Remove this branch of the conditional,
                   ;; it is not necessary to skip these tests.
                   ((target-aarch64?)
                    '("-skip" (string-join
                                (list "TestParseOrigDstAddr/udp4"
                                      "TestIoctlGetEthtoolDrvinfo"
                                      "TestIoctlGetEthtoolTsInfo"
                                      "TestRlimitAs")
                                "|")))
                   ((or (target-arm32?)
                        (target-riscv64?))
                    '("-skip" "TestSockaddrALG"))
                   ((not (supported-package? go))
                    '("-run" "Test[^PktInfo]"))
                   (#t '())))
      #:import-path "golang.org/x/sys")))))

(define-public go-golang-org-x-telemetry
  (package
    (name "go-golang-org-x-telemetry")
    (properties '((commit . "3ef544be842145257e8635e98d367e959e2f77ba")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260902144106-3ef544be8421")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/telemetry")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0v8spfkf6qybqxd7mrz2fgf1m0kqn35nr107z78lhcr89gcka7p3"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - golang.org/x/telemetry/config
            ;; - golang.org/x/telemetry/godev
            (for-each delete-file-recursively (list "config" "godev"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/telemetry"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; Tests fail with error: failed to download config
                       ;; module.
                       (list "TestConcurrentStart" ;got 0 report dates, want 3
                             "TestStart"           ;no upload occurred on 2786
                             "TestDownload"
                             ;; got err clone: checking out
                             ;; https://go.googlesource.com/tools: fork/exec
                             ;; /bin/sh: no such file or directory
                             "TestReadPCLineTable"
                             "TestUpdateIssues"
                             ;; querying go info: listing toolchain versions:
                             ;; listing versions: exit status 1 (stderr: go:
                             ;; list -m cannot be used with GO111MODULE=off
                             "TestLoadedChartsAreValid"
                             "TestRun_Basic"
                             "TestRun_Retries"
                             "TestRun_MultipleUploads"
                             "TestRun_EmptyUpload"
                             "TestRun_MissingDate"
                             "TestRun_ModeHandling"
                             "TestRun_DebugLog"
                             "TestRun_Concurrent")
                       "|"))))
    (propagated-inputs
     (list go-golang-org-x-mod
           go-golang-org-x-sync
           go-golang-org-x-sys))
    (home-page "https://go.googlesource.com/telemetry")
    (synopsis "Go Telemetry library")
    (description
     "This package provides the Go Telemetry server code and libraries, used
for hosting @url{https://telemetry.go.dev, telemetry.go.dev} and instrumenting
Go toolchain programs with opt-in telemetry.")
    (license license:bsd-3)))

(define-public go-golang-org-x-telemetry-config
  (package
    (name "go-golang-org-x-telemetry-config")
    (version "0.68.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/telemetry")
             (commit (go-version->git-ref version
                                          #:subdir "config"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0v5427r8il5bj9h86d7dy1k1g9jag9c7vmbq0kmrzhfn6l0c310c"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/telemetry/config"
      #:unpack-path "golang.org/x/telemetry"))
    (home-page "https://golang.org/x/telemetry")
    (synopsis "Subset of telemetry data for Golang telemetry")
    (description
     "The config package holds the config.json file defining the Go telemetry
upload configuration and contains no actual Go code, and exists only so the
config.json file can be served by module proxies.

An upload configuration specifies the set of values that are permitted in
telemetry uploads: GOOS, GOARCH, Go version, and per-program counters.")
    (license license:bsd-3)))

(define-public go-golang-org-x-term
  (package
    (name "go-golang-org-x-term")
    (version "0.45.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/term")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "031n9igqc9q855wzs5n0cxb2br12nifnja2fyr1rs4d98wk5xw5w"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/term"))
    (propagated-inputs
     (list go-golang-org-x-sys))
    (home-page "https://pkg.go.dev/golang.org/x/term")
    (synopsis "Go terminal/console support")
    (description "@code{term} provides support functions for dealing with
terminals, as commonly found on Unix systems.")
    (license license:bsd-3)))

(define-public go-golang-org-x-term-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-term)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/term"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-text
  (package
    (name "go-golang-org-x-text")
    (version "0.41.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/text")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mk0nhgh5g8x39vx9dg0556901y8s8186z4vk0xk5873769jcidg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/text"
      #:test-flags
      #~(list "-skip"
              (string-join
               (list
                ;; TestLinking fails with error: "dict_test.go:19: size(base)
                ;; - size(compact) = 4929873 - 4898852 = was 31021; want >
                ;; 1.5MB
                "TestLinking"
                "TestFullCycle")         ;requires go module support
               "|"))))
    (home-page "https://go.googlesource.com/text")
    (native-inputs
     (list go-golang-org-x-mod-bootstrap
           go-golang-org-x-sync-bootstrap
           go-golang-org-x-tools-bootstrap))
    (synopsis "Supplemental Go text processing libraries")
    (description
     "This package provides supplemental Go libraries for text processing.")
    (license license:bsd-3)))

(define-public go-golang-org-x-text-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-text)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/text"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-time
  (package
    (name "go-golang-org-x-time")
    (version "0.14.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/time")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xinpch5wm57hrf3d8iasxyszibqclsr911l7527al4y92myjn3x"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/time"))
    (home-page "https://godoc.org/golang.org/x/time/rate")
    (synopsis "Supplemental Go time libraries")
    (description
     "This package provides supplemental Go libraries related to
time.")
    (license license:bsd-3)))

(define-public go-golang-org-x-tools
  (package
    (name "go-golang-org-x-tools")
    (version "0.49.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/tools")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d6i9yrbsv517gi2ylpmx9cbxb3caafgl9rfzvr6hdcp1pbq7ppr"))
       (modules '((guix build utils)))
       (snippet
        '(begin
           ;; Submodules with their own go.mod files and packaged separately.
           (delete-file-recursively "gopls")))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/tools"
      ;; TODO: About 200+ tests fail, try to enable more.
      #:test-subdirs
      #~(list "./blog/..."
              "./container/..."
              "./copyright/..."
              "./cover/..."
              "./go/ast/..."
              "./go/buildutil/..."
              "./go/cfg/..."
              "./go/gccgoexportdata/..."
              "./go/gcexportdata/..."
              "./go/internal/..."
              "./go/loader/..."
              "./go/types/..."
              "./imports/..."
              "./playground/..."
              "./refactor/importgraph/..."
              "./refactor/rename/..."
              "./refactor/satisfy/..."
              "./txtar/...")
      #:test-flags
      #~(list "-skip" (string-join
                       (list
                        ;; The GenericPaths test fails with "invalid memory
                        ;; address or nil pointer dereference".
                        "TestGenericPaths" "TestIssue70418"
                        ;; The ordering and paths tests fail because they
                        ;; can't find test packages (perhaps because we do not
                        ;; support Go modules).
                        "TestOrdering" "TestPaths"
                        ;; /go/src/main/0.go:4:6: declared and not used:
                        ;; unused.  Renamed 2 occurrences in 1 file in 1
                        ;; package.
                        "TestRewrites")
                       "|"))))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-github-com-yuin-goldmark
           go-golang-org-x-mod
           go-golang-org-x-net
           go-golang-org-x-sync
           go-golang-org-x-telemetry))
    (home-page "https://go.googlesource.com/tools/")
    (synopsis "Tools that support the Go programming language")
    (description
     "This package provides miscellaneous tools that support the
Go programming language.")
    (license license:bsd-3)))

(define-public go-golang-org-x-tools-bootstrap
  (hidden-package
   (package
     (inherit go-golang-org-x-tools)
     (arguments
      (list #:skip-build? #t
            #:tests? #f
            #:import-path "golang.org/x/tools"))
     (native-inputs '())
     (propagated-inputs '()))))

(define-public go-golang-org-x-tools-go-expect
  (package
    (name "go-golang-org-x-tools-go-expect")
    (version "0.1.1-deprecated")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/tools")
              (commit (go-version->git-ref version
                                           #:subdir "go/expect"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sjvngpahkb5x573i855fjlb1fdmr6n269nmb5xxnbabjb27mnvg"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "go" "expect")
            (delete-all-but "." "go")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/tools/go/expect"
      #:unpack-path "golang.org/x/tools"))
    (propagated-inputs (list go-golang-org-x-mod))
    (home-page "https://golang.org/x/tools")
    (synopsis "Interpreting structured comments in Golang")
    (description
     "Package expect provides support for interpreting structured comments in
Go source code (including go.mod and go.work files) as test expectations.")
    (license license:bsd-3)))

(define-public go-golang-org-x-tools-go-packages-packagestest
  (package
    (name "go-golang-org-x-tools-go-packages-packagestest")
    (version "0.1.1-deprecated")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/tools")
              (commit (go-version->git-ref version
                                           #:subdir "go/packages/packagestest"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sjvngpahkb5x573i855fjlb1fdmr6n269nmb5xxnbabjb27mnvg"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "go" "packages")
            (delete-all-but "go/packages" "packagestest")
            (delete-all-but "." "go")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/tools/go/packages/packagestest"
      #:unpack-path "golang.org/x/tools"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-golang-org-x-tools-go-expect))
    (home-page "https://golang.org/x/tools")
    (synopsis "Temporary testing projects for Golang")
    (description
     "Package packagestest creates temporary projects on disk for testing go
tools on.")
    (license license:bsd-3)))

(define-public go-golang-org-x-tools-godoc
  (package
    (name "go-golang-org-x-tools-godoc")
    (version "0.1.0-deprecated")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/tools")
             (commit (go-version->git-ref version
                                          #:subdir "godoc"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1blk22apy424j9v58lfy4pxnrgh93yqchqhxsnf78dmx4vx5yi9r"))
       (modules '((guix build utils)))
       (snippet
        #~(begin (delete-all-but "." "godoc")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/tools/godoc"
      #:unpack-path "golang.org/x/tools"))
    (propagated-inputs
     (list go-golang-org-x-tools
           go-github-com-yuin-goldmark))
    (home-page "https://golang.org/x/tools")
    (synopsis "Code for running a godoc server.")
    (description
     "This package provides most of the code for running a @code{godoc}
 server.")
    (license license:bsd-3)))

(define-public go-golang-org-x-vuln
  (package
    (name "go-golang-org-x-vuln")
    ;; XXX: Newer version of govulncheck requires golang.org/x/telemetry,
    ;; which needs to be discussed if it may be included in Guix.
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/vuln")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lx5c97x2yxx5jmj1skyqdkxp7k3df8qjfchgyaxccs3y1xicb2y"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "golang.org/x/vuln"
      ;; ts.RunParallel undefined (type *cmdtest.TestSuite has no field or
      ;; method RunParallel)
      ;;
      ;; go: modules disabled by GO111MODULE=off
      #:test-flags #~(list "-skip" "TestVet|TestGoModTidy|Test58509")
      #:test-subdirs #~(list "internal/..." "scan/..." ".")))
    (native-inputs
     (list go-golang-org-x-tools-go-packages-packagestest))
    (propagated-inputs
     (list go-github-com-google-go-cmdtest
           go-github-com-google-go-cmp
           go-golang-org-x-mod
           go-golang-org-x-sync
           go-golang-org-x-telemetry
           go-golang-org-x-tools))
    (home-page "https://golang.org/x/vuln")
    (synopsis "Go Vulnerability Management")
    (description
     "This repository contains packages for accessing and analyzing data from
the @url{https://vuln.go.dev,Go Vulnerability Database}.")
    (license license:bsd-3)))

(define-public go-golang-org-x-xerrors
  (package
    (name "go-golang-org-x-xerrors")
    (version "0.0.0-20240903120638-7835f813f4da")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://go.googlesource.com/xerrors")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1amjwicv2k6mkafa27ghwavc19jy8vi8kfndpj6vrgn0p5rc4kkc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "golang.org/x/xerrors"))
    (home-page "https://godoc.org/golang.org/x/xerrors")
    (synopsis "Go 1.13 error values")
    (description
     "This package holds the transition packages for the new Go 1.13 error
values.")
    (license license:bsd-3)))

(define-public go-google-golang-org-genproto-googleapis-rpc
  ;; No release or version tags, use the latest commit.
  (let ((commit "49b9836ed3ff1e1dd329d17e442987447e931c7d")
        (revision "1"))
    (package
      (name "go-google-golang-org-genproto-googleapis-rpc")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/googleapis/go-genproto")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0pr2qvmrg9f3nrbvmw8ir37mki92nkb9km8zlpxslzmxbjmiwjxb"))))
      (build-system go-build-system)
      (arguments
       (list
        #:skip-build? #t
        #:import-path "google.golang.org/genproto/googleapis/rpc"
        #:unpack-path "google.golang.org/genproto"))
      (propagated-inputs
       (list go-google-golang-org-protobuf))
      (home-page "https://google.golang.org/genproto")
      (synopsis "Common types for gRPC API")
      (description
       "This package provides a @code{rpc} Google's API gRPC type derived from
@code{google.golang.org/protobuf}.")
      (license license:asl2.0))))

(define-public go-google-golang-org-protobuf
  (package
    (name "go-google-golang-org-protobuf")
    (version "1.36.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://go.googlesource.com/protobuf")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02v902sl3g325id0670h5s6ixwsxb7i3yfmhyfq00wa3jxzkgv7g"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; TODO: Check if need/can generare *.go from proto files.
      #:skip-build? #t
      #:import-path "google.golang.org/protobuf"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (home-page "https://google.golang.org/protobuf")
    (synopsis "Go library for Protocol Buffers")
    (description
     "The protobuf package provides a Go implementation of Protocol Buffers, a
language and platform neutral, extensible mechanism for serializing structured
data.  It is a successor to @code{go-github-com-golang-protobuf} with an
improved and cleaner API.")
    (license license:bsd-3)))

(define-public go-rsc-io-pdf
  (package
    (name "go-rsc-io-pdf")
    (version "0.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rsc/pdf")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01qjjwa8nn5a2jzd360xqg5zc8s0i2fpwcn2w2g6y2jgn9wl8x84"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f
      #:import-path "rsc.io/pdf"))
    (home-page "https://rsc.io/pdf")
    (synopsis "PDF reader for Golang")
    (description "Package pdf implements reading of PDF files.")
    (license license:bsd-3)))

;;;
;;; Executables:
;;;

(define-public go-exp
  (package/inherit go-golang-org-x-exp
    (name "go-exp")
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:import-path "golang.org/x/exp/cmd/..."
      #:unpack-path "golang.org/x/exp"))
    (native-inputs
     (package-propagated-inputs go-golang-org-x-exp))
    (propagated-inputs '())
    (inputs '())
    (description
     "This package provides a collection of Go CLI tools from golang.org/x/exp
module.

@itemize

@item @command{apidiff} - determines whether two versions of a package are
compatiblep.

@item @command{gorelease} - helps module authors avoid common problems before
releasing a new version of a module.

@item @command{modgraphviz} - converts @code{go mod graph} output into
Graphviz's DOT language, for use with Graphviz visualization and analysis
tools like dot, dotty, and sccmap.

@command{txtar} - writes or extracts a text-based file archive in the format
provided by the golang.org/x/tools/txtar package.
@end itemize")))

(define-public go-tools
  (package/inherit go-golang-org-x-tools
    (name "go-tools")
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:import-path "golang.org/x/tools"
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key import-path #:allow-other-keys #:rest arguments)
              (for-each
               (lambda (cmd)
                 (apply (assoc-ref %standard-phases 'build)
                        `(,@arguments #:import-path
                          ,(string-append import-path "/cmd/" cmd))))
               (list "bisect" "bundle" "callgraph"
                     "compilebench" "deadcode" "digraph" "eg" "file2fuzz"
                     "fiximports" "go-contrib-init" "godex" "goimports"
                     "gomvpkg" "gonew" "goyacc" "html2article"
                     "present" "present2md" "signature-fuzzer/fuzz-driver"
                     "signature-fuzzer/fuzz-runner" "splitdwarf" "ssadump"
                     "stress" "stringer" "toolstash")))))))
    (native-inputs
     (package-propagated-inputs go-golang-org-x-tools))
    (propagated-inputs '())
    (inputs '())
  (description
   "This package provides a collection Go CLI tools to cover common
development needs.

@itemize
@item bisect - fnds changes responsible for causing a failure.
@item bundle - creates a single-source-file version of a source package
suitable for inclusion in a particular target package
@item callgraph - a tool for reporting the call graph of a Go program.
@item compilebench - benchmarks the speed of the Go compiler
@item deadcode - reports unreachable functions in Go programs
@item digraph - performs queries over unlabelled directed graphs represented
in text form
@item eg - performs example-based refactoring
@item file2fuzz - converts binary files, such as those used by go-fuzz, to the
Go fuzzing corpus format
@item fiximports - fixes import declarations to use the canonical import path
for packages that have an \"import comment\" as defined by
https://golang.org/s/go14customimport
@item fuzz-driver - emits function-signature test code
@item fuzz-runner - performs test runs using \"fuzz-driver\"
@item go-contrib-init - helps new Go contributors get their development
environment set up for the Go contribution process
@item godex - prints (dumps) exported information of packages or selected
package objects
@item goimports - updates Go import lines, adding missing ones and removing
unreferenced ones
@item gomvpkg - moves go packages, updating import declarations
@item gonew - starts a new Go module by copying a template module
@item goyacc - version of yacc for Go
@item html2article - takes an HTML file and outputs a corresponding article
file in present format
@item present - displays slide presentations and articles
@item present2md - converts legacy-syntax present files to Markdown-syntax
present files
@item splitdwarf - uncompresses and copies the DWARF segment of a Mach-O
executable into the \"dSYM\" file
@item ssadump - displays and interprets the SSA form of Go programs
@item stress - catches sporadic failures
@item stringer - automates the creation of methods that satisfy the
@code{fmt.Stringer} interface
@item toolstash - provides a way to save, run, and restore a known good copy of
the Go toolchain and to compare the object files generated by two toolchains
@end itemize")))

(define-public govulncheck
  (package
    (inherit go-golang-org-x-vuln)
    (name "govulncheck")
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:import-path "golang.org/x/vuln/cmd/govulncheck"
      #:unpack-path "golang.org/x/vuln"))))

(define-public protoc-gen-go
  (package
    (inherit go-github-com-golang-protobuf)
    (name "protoc-gen-go")
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:import-path "github.com/golang/protobuf/protoc-gen-go"
      #:unpack-path "github.com/golang/protobuf"))
    (synopsis "Protoc plugin to generate a Go protocol buffer package")))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above by existing packages with similar
;;; functionality or similar names.
;;;
