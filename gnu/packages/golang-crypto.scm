;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2017-2020 Leo Famulari <leo@famulari.name>
;;; Copyright © 2018 Pierre Neidhardt <mail@ambrevar.xyz>
;;; Copyright © 2019 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2019 Vagrant Cascadian <vagrant@debian.org>
;;; Copyright © 2020 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2020, 2022, 2025 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2021 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2021 BonfaceKilz <me@bonfacemunyoki.com>
;;; Copyright © 2021 Collin J. Doering <collin@rekahsoft.ca>
;;; Copyright © 2021 LibreMiami <packaging-guix@libremiami.org>
;;; Copyright © 2021 Raghav Gururajan <rg@raghavgururajan.name>
;;; Copyright © 2021 Sarah Morgensen <iskarian@mgsn.dev>
;;; Copyright © 2021 Vagrant Cascadian <vagrant@debian.org>
;;; Copyright © 2022 (unmatched-parenthesis <paren@disroot.org>
;;; Copyright © 2022 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2022, 2023, 2025 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2023 Benjamin <benjamin@uvy.fr>
;;; Copyright © 2023 Clément Lassieur <clement@lassieur.org>
;;; Copyright © 2023 Felix Lechner <felix.lechner@lease-up.com>
;;; Copyright © 2023 Jack Hill <jackhill@jackhill.us>
;;; Copyright © 2023 Miguel Ángel Moreno <mail@migalmoreno.com>
;;; Copyright © 2023 conses <contact@conses.eu>
;;; Copyright © 2023, 2024, 2026 Artyom V. Poptsov <poptsov.artyom@gmail.com>
;;; Copyright © 2024 Jean Simard <woshilapin@tuziwo.info>
;;; Copyright © 2024 Jesse Eisses <jesse@eisses.email>
;;; Copyright © 2024 Superfly Johnson <superfly.johnson@yahoo.com>
;;; Copyright © 2024 Troy Figiel <troy@troyfigiel.com>
;;; Copyright © 2025 Roman Scherer <roman@burningswell.com>
;;; Copyright © 2025 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2025 Arthur Rodrigues <arthurhdrodrigues@proton.me>
;;; Copyright © 2025 Patrick Norton <patrick.147.norton@gmail.com>
;;; Copyright © 2025 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;; Copyright © 2026 Evgeny Pisemsky <mail@pisemsky.site>
;;; Copyright © 2026 Justin Veilleux <terramorpha@cock.li>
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
;;; Golang modules (libraries) related to Cryptography: encryption algorithms,
;;; hashing functions, TLS, key management, digital signatures, password
;;; hashing etc.
;;;
;;; Please: Try to add new module packages in alphabetic order.
;;;
;;; Code:

(define-module (gnu packages golang-crypto)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system go)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (gnu packages)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages golang-build)
  #:use-module (gnu packages golang-check)
  #:use-module (gnu packages golang-compression)
  #:use-module (gnu packages golang-web)
  #:use-module (gnu packages golang-xyz)
  #:use-module (gnu packages password-utils)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages prometheus)
  #:use-module (gnu packages security-token)
  #:use-module (gnu packages specifications)
  #:use-module (gnu packages tls))


;;;
;;; Libraries:
;;;

(define-public go-c2sp-org-cctv-age
  (package
    (name "go-c2sp-org-cctv-age")
    (version "0.0.0-20240306222714-3ec4d716e805")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/C2SP/CCTV")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00bk05ca94lm3b029ycwj0krmg2gfjv1c3pc7dvq9gmwwzr564v5"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Sub folders containing different projects with their own
            ;; licenses.
            (for-each delete-file-recursively
                      (list "ML-KEM" "RFC6979" "ed25519" "jq255"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "c2sp.org/CCTV/age"
      #:unpack-path "c2sp.org/CCTV"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://c2sp.org/CCTV/age")
    (synopsis "Community Cryptography Test Vectors")
    (description
     "This package provides a large set of test vectors for the age file
encryption format, as well as a framework to easily generate them.

The test suite can be applied to any age implementation, regardless of the
language it's implemented in, and the level of abstraction of its
interface.  For the simplest, most universal integration, the implementation
can just attempt to decrypt the test files, check the operation only succeeds
if expect is success, and compare the decrypted payload.  Test vectors
involving unimplemented features (such as passphrase encryption or armoring)
can be ignored.")
    ;; age/internal/LICENSE: Redistribution and use in source and binary
    ;; forms, with or without modification, are permitted provided that the
    ;; following conditions are met
    ;;
    ;; age/README: The vectors in the testdata folder are available under the
    ;; terms of the Zero-Clause BSD (reproduced below), CC0 1.0, or Unlicense
    ;; license, to your choice.
    (license license:cc0)))

(define-public go-filippo-io-age
  (package
    (name "go-filippo-io-age")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/FiloSottile/age")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1l1al4hxfmc9c1yyjciif1pnxp0m6v4bicyf3nym2njmv16ina4y"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Age source bundles manpages already. Seems OK not to rebuild
            ;; them with ronn, they are pretty auditable.
            (with-directory-excursion "doc"
              (for-each delete-file '("age.1.html"
                                      "age.1.ronn"
                                      "age-keygen.1.html"
                                      "age-keygen.1.ronn")))))))
    (build-system go-build-system)
    (arguments
     (list
      #:build-flags #~(list (string-append "-ldflags=-X main.Version="
                                           #$version))
      #:embed-files #~(list "armor.*" "header_crlf" "hmac_.*" "scrypt.*"
                            "stanza_.*" "stream_.*" "version_unsupported"
                            "x25519.*" "x25519_.*")
      #:import-path "filippo.io/age"))
    (native-inputs
     (list go-c2sp-org-cctv-age
           go-github-com-rogpeppe-go-internal))
    (propagated-inputs
     (list go-filippo-io-edwards25519
           go-filippo-io-hpke
           go-filippo-io-nistec
           go-golang-org-x-crypto
           go-golang-org-x-sys
           go-golang-org-x-term))
    (home-page "https://filippo.io/age")
    (synopsis "Secure file encryption tool, format, and Go library")
    (description
     "This package implements file encryption according to the
@url{https://age-encryption.org/v1} specification.  It features small explicit
keys, no configuration options, and Unix-style composability.")
    (license license:bsd-3)))

(define-public go-filippo-io-bigmod
  (package
    (name "go-filippo-io-bigmod")
    ;; New version is not released yet.
    (properties '((commit . "f8a47775ebe55ce8751fc76f03e1fe4a506b0ec5")
                  (revision . "0")
                  (go-pseudo-version . "0.1.1-0.20260103110540-f8a47775ebe5")))
    (version (git-version "0.1.1"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/FiloSottile/bigmod")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gvg6v8hxc19lxfgklvyw4nn8163gayrwd5frmap15ap7ah2lrkw"))))
    (build-system go-build-system)
    (propagated-inputs
     (list go-golang-org-x-sys))
    (arguments
     '(#:import-path "filippo.io/bigmod"))
    (home-page "https://github.com/FiloSottile/bigmod")
    (synopsis "Constant-time library for big integers modulo a prime")
    (description "Bigmod is a constant-time library for big integers modulo a
prime, usable for cryptographic applications.  Exported from
crypto/internal/bigmod, the backend of crypto/rsa and crypto/ecdsa.")
    (license license:bsd-3)))

(define-public go-filippo-io-edwards25519
  (package
    (name "go-filippo-io-edwards25519")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/FiloSottile/edwards25519")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0iz8sprg66v3dp7rgmpgfdr6h9mdfpnw1s2pyxyjgwbs3zd98q1k"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Tests hang forewer on ARM64.
      #:tests? (not (target-aarch64?))
      #:import-path "filippo.io/edwards25519"))
    (home-page "https://filippo.io/edwards25519")
    (synopsis "Group logic for the twisted Edwards curve")
    (description
     "This package implements the edwards25519 elliptic curve in Go, exposing
the necessary APIs to build a wide array of higher-level primitives.")
    (license license:bsd-3)))

(define-public go-filippo-io-hpke
  (package
    (name "go-filippo-io-hpke")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/FiloSottile/hpke")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13krc56z39p910qwh87i0dysclz8lz9drjnhqnvzikrk2gdd78y4"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "filippo.io/hpke"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://filippo.io/hpke")
    (synopsis "Hybrid Public Key Encryption (HPKE) in Golang")
    (description
     "This package implements Hybrid Public Key Encryption (HPKE) as defined
in @url{https://www.rfc-editor.org/rfc/rfc9180.html RFC 9180}.")
    (license license:bsd-3)))

(define-public go-filippo-io-keygen
  (package
    (name "go-filippo-io-keygen")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/FiloSottile/keygen")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0m20ily1ivi8yvkmr847m8w9i21s0nb4z3wyknmz3gxaci5qzh62"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "filippo.io/keygen"
      #:test-flags #~(list "-short")))
    (native-inputs
     (list go-github-com-canonical-go-sp800-90a-drbg))
    (propagated-inputs
     (list go-filippo-io-bigmod
           go-golang-org-x-crypto))
    (home-page "https://filippo.io/keygen")
    (synopsis "Deterministic key generation for Go")
    (description
     "Package keygen implements deterministic key generation algorithms.")
    (license license:isc)))

(define-public go-filippo-io-nistec
  (package
    (name "go-filippo-io-nistec")
    (version "0.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/FiloSottile/nistec")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kjykdajjv370naxvq7yjlf7slv4flpkkgdvyrl7i3s0j0dj0mkm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "filippo.io/nistec"))
    (propagated-inputs
     (list go-golang-org-x-sys))
    (home-page "https://filippo.io/nistec")
    (synopsis "NIST P elliptic curves in Golang")
    (description
     "This package implements the elliptic curves from
@url{https://csrc.nist.gov/pubs/sp/800/186/final, NIST SP 800-186}.")
    (license license:bsd-3)))

(define-public go-github-com-42wim-sshsig
  (package
    (name "go-github-com-42wim-sshsig")
    (version "0.0.0-20260317195500-b9f38cf0d432")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/42wim/sshsig")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0wxbfcjjkn7399g73gxgj4f4631wl1a8s1kpbdwnafzzbyz9islf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/42wim/sshsig"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/42wim/sshsig")
    (synopsis "Armored SSH signatures in Go")
    (description
     "Package sshsig implements signing/verifying armored SSH signatures.  It
may be used to sign data and verify signatures using SSH private keys or SSH
agent.  It gives the same output as using @command{ssh-keygen}, eg when
signing @code{ssh-keygen -Y sign -f keyfile -n namespace data}.")
    (license license:asl2.0)))

(define-public go-github-com-99designs-keyring
  (package
    (name "go-github-com-99designs-keyring")
    (version "1.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/99designs/keyring")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mkvy7scyq07rkqhabfmkd8imcm4h9y7zj9palj04znpihpixa5m"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/99designs/keyring"
      #:test-flags
      #~(list "-skip" (string-join
                       (list "TestLibSecretKeysWhenEmpty"
                             "TestLibSecretKeysWhenNotEmpty"
                             "TestLibSecretGetWhenEmpty"
                             "TestLibSecretGetWhenNotEmpty"
                             "TestLibSecretRemoveWhenEmpty"
                             "TestLibSecretRemoveWhenNotEmpty")
                       "|")
              "-vet=off")))
    (native-inputs
     (list gnupg go-github-com-stretchr-testify password-store))
    (propagated-inputs
     (list go-github-com-dvsekhvalnov-jose2go
           go-github-com-godbus-dbus
           go-github-com-gsterjov-go-libsecret
           go-github-com-mitchellh-go-homedir
           go-github-com-mtibben-percent
           go-golang-org-x-sys
           go-golang-org-x-term))
    (home-page "https://github.com/99designs/keyring")
    (synopsis "Go library providing a uniform interface for various secure
credential stores")
    (description
     "Keyring provides utility functions for and a common interface to a range
of secure credential storage services.  Originally developed as part of AWS
Vault, a command line tool for securely managing AWS access from developer
workstations.

Currently Keyring supports the following backends: macOS/OSX Keychain, Windows
pcredential store, Pass, Secret Service, KDE Wallet, Encrypted File.")
    (license license:expat)))

(define-public go-github-com-aead-chacha20
  (package
    (name "go-github-com-aead-chacha20")
    (version "0.0.0-20180709150244-8b13a72661da")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aead/chacha20")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gbmgq5kbqmbyrsav57ql4jzbvqvp1q7yvcd5fl3wf5g94iyv56r"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/aead/chacha20"))
    (propagated-inputs
     (list go-golang-org-x-sys))
    (home-page "https://github.com/aead/chacha20")
    (synopsis "ChaCha20 and XChaCha20 stream ciphers")
    (description
     "ChaCha is a stream cipher family created by Daniel Bernstein.  The most
common ChaCha variant is ChaCha20 (20 rounds).  ChaCha20 is standardized in
RFC 7539.")
    (license license:expat)))

(define-public go-github-com-aead-siphash
  (package
    (name "go-github-com-aead-siphash")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aead/siphash")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01kd1z82sc4nh3nj9c25aryyp396s7jrqc2kz9d7qq1vy2hdbznc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/aead/siphash"))
    (home-page "https://github.com/aead/siphash")
    (synopsis "SipHash pseudo-random function")
    (description
     "This package implements the @code{SipHash-64} and @code{SipHash-128}
pseudo-random-functions - with the recommended parameters: c = 2 and d = 4.
@code{SipHash} computes a message authentication code (MAC) from a
variable-length message and a 128 bit secret key. @code{SipHash} was designed
to be efficient, even for short inputs, with performance comparable to
non-cryptographic hash functions.")
    (license license:expat)))

(define-public go-github-com-aperturerobotics-jacobsa-crypto
  (let ((commit "b1eb679742a8deed015a4406384eea6bd985d08a")
        (revision "0"))
    (package
      (name "go-github-com-aperturerobotics-jacobsa-crypto")
      (version (git-version "1.0.1" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/aperturerobotics/jacobsa-crypto")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "16dxigj8m6q18xqsy72iq287rh4fw0y0b9yqlw0qkclb8379n1z2"))))
      (build-system go-build-system)
      (arguments
       (list #:import-path "github.com/aperturerobotics/jacobsa-crypto"
             ;; Source-only package.
             #:tests? #f
             #:phases
             #~(modify-phases %standard-phases
                 ;; Source-only package.
                 (delete 'build))))
      (home-page "https://github.com/aperturerobotics/jacobsa-crypto")
      (synopsis "Cryptography missing from the Go standard library")
      (description "This repository contains Go packages related to
cryptographic standards that are not included in the Go standard library.")
      (license license:asl2.0))))

;; XXX: Deprecated in upstream: This repository has been archived by the owner
;; on Nov 10, 2020. It is now read-only.
;; Consider to remove when nothing is depend on it.
(define-public go-github-com-apparentlymart-go-openvpn-mgmt
  (let ((commit "4d2ce95ae600ee04eeb020ee0997aabb82752210")
        (revision "0"))
    (package
      (name "go-github-com-apparentlymart-go-openvpn-mgmt")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/apparentlymart/go-openvpn-mgmt")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1dn431jnswg5ns1ah10wswnw6wiv48zq21zr5xp1178l4waswj7k"))))
      (build-system go-build-system)
      (arguments
       (list
        #:skip-build? #t
        #:import-path "github.com/apparentlymart/go-openvpn-mgmt"))
      (home-page "https://github.com/apparentlymart/go-openvpn-mgmt")
      (synopsis "Go client library for OpenVPN's management protocol")
      (description
       "Go-OpenVPN-Mgmt implements a client for the OpenVPN management
interface.  It can be used to monitor and control an OpenVPN process running
with its management port enabled.")
      (license license:expat))))

(define-public go-github-com-blanu-dust
  (package
    (name "go-github-com-blanu-dust")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://github.com/blanu/Dust")
         (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lya21w06ramq37af5hdiafbrv5k1csjm7k7m00v0bfxg3ni01bs"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Examples are all broken.
            (delete-file-recursively "modelgen/examples")
            ;; Fix module path in test file.
            (substitute* "go/huffman/huffman_test.go"
              (("github.com/blanu/Dust/go/DustModel/huffman")
               "github.com/blanu/Dust/go/huffman"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/blanu/Dust"
      #:test-flags #~(list "-vet=off")))
    (propagated-inputs
     (list go-github-com-operatorfoundation-ed25519
           go-github-com-op-go-logging
           go-golang-org-x-crypto))
    (home-page "https://github.com/blanu/Dust")
    (synopsis "Censorship-resistant internet transport protocol")
    (description
     "Dust is an Internet protocol designed to resist a number of attacks
currently in active use to censor Internet communication.  While adherence to
the theoretical maxims of cryptographic security is observed where possible,
the focus of Dust is on real solutions to real attacks.")
    (license
     (list
      ;; Skein.
      license:bsd-2
      ;; Others.
      license:expat))))

(define-public go-github-com-bradenhilton-cityhash
  (package
    (name "go-github-com-bradenhilton-cityhash")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bradenhilton/cityhash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rfmbis47m42w05inqmph7jk6kza79miq9ifqlsdiax38b684yky"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bradenhilton/cityhash"))
    (home-page "https://github.com/bradenhilton/cityhash")
    (synopsis "Google CityHash version 1 in Golang")
    (description
     "This package provides a Go implementation of Google City Hash,
originated from https://github.com/zhenjl/cityhash and
https://github.com/zentures/cityhash projects.")
    (license license:expat)))

(define-public go-github-com-bramvdbogaerde-go-scp
  (package
    (name "go-github-com-bramvdbogaerde-go-scp")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/bramvdbogaerde/go-scp")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16rf7fzrfhqadlzcxfqi3q7dv73hjmnr4fgad33psrjan1kq5w78"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ;Tests fail, as they try to connect to a local server
      #:import-path "github.com/bramvdbogaerde/go-scp"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/bramvdbogaerde/go-scp")
    (synopsis "Golang scp client")
    (description
     "This package is a simple scp package to copy files over SSH.")
    (license license:mpl2.0)))

(define-public go-github-com-btcsuite-btcd-btcec
  (let ((commit "67e573d211ace594f1366b4ce9d39726c4b19bd0")
        (revision "0"))
    (package
      (name "go-github-com-btcsuite-btcd-btcec")
      (version (git-version "0.12.0-beta" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/btcsuite/btcd")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "04s92gsy71w1jirlr5lkk9y6r5cparbas7nmf6ywbp7kq7fn8ajn"))))
      (build-system go-build-system)
      (arguments
       '(#:unpack-path "github.com/btcsuite/btcd"
         #:import-path "github.com/btcsuite/btcd/btcec"))
      (native-inputs
       (list go-github-com-davecgh-go-spew))
      (home-page "https://github.com/btcsuite/btcd")
      (synopsis "Elliptic curve cryptography to work with Bitcoin")
      (description "Package @command{btcec} implements elliptic curve
cryptography needed for working with Bitcoin (secp256k1 only for now).  It is
designed so that it may be used with the standard crypto/ecdsa packages
provided with Go.  A comprehensive suite of test is provided to ensure proper
functionality.  Package @command{btcec} was originally based on work from
ThePiachu which is licensed under the same terms as Go, but it has
significantly diverged since then.  The @command{btcsuite} developers original
is licensed under the liberal ISC license.

Although this package was primarily written for btcd, it has intentionally
been designed so it can be used as a standalone package for any projects
needing to use secp256k1 elliptic curve cryptography.")
      (license license:isc))))

(define-public go-github-com-btcsuite-btcd-btcec-v2
  (package
    (name "go-github-com-btcsuite-btcd-btcec-v2")
    (version "2.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/btcsuite/btcd")
              (commit (go-version->git-ref version #:subdir "btcec"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04apnqisk42zzi6s2hnv53cqwxv7s7wqsvffd5l00bf1raql1dq2"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "." "btcec" "chainhash")
            ;; This is a workaround to provide a correct import-path.
            (rename-file "btcec" "tmp")
            (mkdir-p "btcec/v2")
            (copy-recursively "tmp" "btcec/v2")
            (delete-file-recursively "tmp")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/btcsuite/btcd/btcec/v2"
      #:unpack-path "github.com/btcsuite/btcd"))
    (native-inputs
     (list go-github-com-davecgh-go-spew go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-btcsuite-btcd-chaincfg-chainhash
           go-github-com-btcsuite-btcd-chainhash-v2
           go-github-com-decred-dcrd-dcrec-secp256k1-v4))
    (home-page "https://github.com/btcsuite/btcd")
    (synopsis "Elliptic curves for Bitcoin")
    (description
     "This package implements elliptic curves needed for Bitcoin.")
    (license license:isc)))

(define-public go-github-com-btcsuite-btcd-chaincfg-chainhash
  (package
    (name "go-github-com-btcsuite-btcd-chaincfg-chainhash")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/btcsuite/btcd")
             (commit (go-version->git-ref version
                                          #:subdir "chaincfg/chainhash"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "007gkn1xwpicdj77kk42ij9sd7r21bcvgiri3yw6xnkdlnsg3bkq"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "chaincfg" "chainhash")
            (delete-all-but "." "chaincfg")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/btcsuite/btcd/chaincfg/chainhash"
      #:unpack-path "github.com/btcsuite/btcd"))
    (home-page "https://github.com/btcsuite/btcd")
    (synopsis "Bitcoin hash functionality in Go")
    (description "This package provides Bitcoin hash functionality.")
    (license license:isc)))

(define-public go-github-com-btcsuite-btcd-chainhash-v2
  (package
    (name "go-github-com-btcsuite-btcd-chainhash-v2")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/btcsuite/btcd")
              (commit (go-version->git-ref version #:subdir "chainhash"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04apnqisk42zzi6s2hnv53cqwxv7s7wqsvffd5l00bf1raql1dq2"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (delete-all-but "." "chainhash")
            ;; This is a workaround to provide a correct import-path.
            (rename-file "chainhash" "tmp")
            (mkdir-p "chainhash/v2")
            (copy-recursively "tmp" "chainhash/v2")
            (delete-file-recursively "tmp")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/btcsuite/btcd/chainhash/v2"
      #:unpack-path "github.com/btcsuite/btcd"))
    (home-page "https://github.com/btcsuite/btcd")
    (synopsis "Generic hash type and associated functions for Go")
    (description
     "Chainhash provides a generic hash type and associated functions that
allows the specific hash algorithm to be abstracted.")
    (license license:isc)))

(define-public go-github-com-bwesterb-go-ristretto
  (package
    (name "go-github-com-bwesterb-go-ristretto")
    (version "1.2.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bwesterb/go-ristretto")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0833dv1aa62qc8z28hag49j2cxhcyzd4ajgirigybcygxrb9jryy"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/bwesterb/go-ristretto"))
    (home-page "https://github.com/bwesterb/go-ristretto")
    (synopsis "Operations on the Ristretto prime-order group")
    (description "This is a pure Go implementation of the group operations on
the Ristretto prime-order group built from Edwards25519.")
    (license license:expat)))

(define-public go-github-com-byteness-go-libsecret
  (package
    (name "go-github-com-byteness-go-libsecret")
    (version "0.0.0-20260108215642-107379d3dee0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ByteNess/go-libsecret")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02k29fm5j28aa97hbmzxw778vbfca7z1l1xipm4da5is79mfivgy"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/byteness/go-libsecret"))
    (propagated-inputs
     (list go-github-com-godbus-dbus-v5))
    (home-page "https://github.com/byteness/go-libsecret")
    (synopsis "Manage secrets via the @code{Secret Service} DBus API")
    (description
     "This native Go library manages secrets via the freedesktop.org
@code{Secret Service} DBus interface.  It's a maintained fork of
@url{https://github.com/gsterjov/go-libsecret}.")
    (license license:expat)))

(define-public go-github-com-byteness-keyring
  (package
    (name "go-github-com-byteness-keyring")
    (version "1.13.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ByteNess/keyring")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1rzlgpjjqsr55b54c6l31g9qdpshwscxrj69zfzwng6g5iifmcg7"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Remove when all inputs are packaged.
      #:skip-build? #t
      #:tests? #f
      #:import-path "github.com/byteness/keyring"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-1password-connect-sdk-go
           go-github-com-1password-onepassword-sdk-go
           go-github-com-byteness-go-libsecret
           go-github-com-byteness-percent
           go-github-com-danieljoos-wincred
           go-github-com-dvsekhvalnov-jose2go
           go-github-com-godbus-dbus-v5
           go-golang-org-x-sys
           go-golang-org-x-term
           go-google-golang-org-protobuf

           ;; TODO: Complete packaging.
           ;; go-github-com-byteness-go-keychain
           #;go-github-com-noamcohen97-touchid-go))
    (home-page "https://github.com/byteness/keyring")
    (synopsis "Uniform interface across a range of secure credential stores")
    (description
     "Package keyring provides a uniform API over a range of desktop
credential storage engines.  It's a maintained fork of
@url{https://github.com/99designs/keyring}.")
    (license license:expat)
    ;; XXX: Don't expose since it's a partial package.
    (properties '((hidden? . #t)))))

(define-public go-github-com-c2sp-wycheproof
  (package
    (name "go-github-com-c2sp-wycheproof")
    (version "0.0.0-20260902155932-3fa63dd0344a")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/C2SP/wycheproof")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bv92fsr0k9cllvy0hasillqj8x33wi8xsii6p9nwwvhgx8z48qf"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Build constraints exclude all Go files.
      #:tests? #f
      #:import-path "github.com/c2sp/wycheproof"))
    (propagated-inputs
     (list go-filippo-io-edwards25519
           go-github-com-atombender-go-jsonschema
           go-github-com-santhosh-tekuri-jsonschema-v6))
    (home-page "https://github.com/c2sp/wycheproof")
    (synopsis "Tests crypto libraries against known attacks")
    (description
     "This package provide a @url{https://github.com/C2SP, community managed}
collection of test vectors that can be used by cryptography library developers
to test against known attacks, specification inconsistencies, and other
various implementation bugs.")
    (license license:asl2.0)))

(define-public go-github-com-cespare-xxhash
  (package
    (name "go-github-com-cespare-xxhash")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cespare/xxhash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qyzlcdcayavfazvi03izx83fvip8h36kis44zr2sg7xf6sx6l4x"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/cespare/xxhash"))
    (propagated-inputs
     (list go-github-com-spaolacci-murmur3
           go-github-com-oneofone-xxhash))
    (home-page "https://github.com/cespare/xxhash")
    (synopsis "Go implementation of xxHash")
    (description
     "Package xxhash implements the 64-bit variant of @code{xxHash} (XXH64) as
described at @url{https://xxhash.com/}.")
    (license license:expat)))

(define-public go-github-com-cespare-xxhash-v2
  (package
    (inherit go-github-com-cespare-xxhash)
    (name "go-github-com-cespare-xxhash-v2")
    (version "2.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cespare/xxhash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fhpn8iwb0p44sqi1hflgxpvy83krpi8gd0dd66m7756wszy3g6r"))
       (modules '((guix build utils)))
       (snippet '(delete-file-recursively "xxhashbench"))))
    (arguments
     (list
      #:import-path "github.com/cespare/xxhash/v2"
      #:test-subdirs #~(list "xxhsum/..." ".")
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key inputs #:allow-other-keys #:rest args)
              (unless
                  ;; The tests fail when run with gccgo.
                  (false-if-exception (search-input-file inputs "/bin/gccgo"))
                (apply (assoc-ref %standard-phases 'check) args)))))))
    (propagated-inputs '())))

(define-public go-github-com-chmduquesne-rollinghash
  (let ((commit "9a5199be7309f50c496efc87d29bd08788605ae7")
        (revision "1"))
    (package
      (name "go-github-com-chmduquesne-rollinghash")
      (version (git-version "4.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/chmduquesne/rollinghash")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1gkdgsgrmwagwyp4lmd4k11mbwi8f1yw9c9rhnkmav87gy1k84jr"))))
      (build-system go-build-system)
      (arguments
       (list
        #:import-path "github.com/chmduquesne/rollinghash/"
        #:test-flags #~(list "-vet=off")))
      (propagated-inputs
       (list go-code-cloudfoundry-org-bytefmt))
      (home-page "https://github.com/chmduquesne/rollinghash")
      (synopsis "Rolling hashes in Go")
      (description
       "This package provides a Go implementation of several rolling hashes.")
      (license license:expat))))

(define-public go-github-com-cloudflare-circl
  (package
    (name "go-github-com-cloudflare-circl")
    (version "1.6.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cloudflare/circl")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cskszcdzr33lz2yhnbwlhmgrfhi4w4hh8zh054qq2nqfqyl951m"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            (for-each delete-file-recursively
                      (list "pke/kyber/internal/common/asm"
                            "sign/internal/dilithium/asm"
                            "simd/keccakf1600/internal/asm"))))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/cloudflare/circl"))
    (propagated-inputs
     (list go-github-com-bwesterb-go-ristretto
           go-golang-org-x-crypto
           go-golang-org-x-sys))
    (home-page "https://blog.cloudflare.com/introducing-circl")
    (synopsis "Cloudflare Interoperable Reusable Cryptographic Library")
    (description "CIRCL (Cloudflare Interoperable, Reusable Cryptographic
Library) is a collection of cryptographic primitives written in Go.  The goal
of this library is to be used as a tool for experimental deployment of
cryptographic algorithms targeting Post-Quantum (PQ) and Elliptic Curve
Cryptography (ECC).")
    (license license:bsd-3)))

(define-public go-github-com-cloudflare-redoctober
  (package
    (name "go-github-com-cloudflare-redoctober")
    (version "0.0.0-20241112165158-ce2ad370627b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cloudflare/redoctober")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mlmm68x0y4m6dzris6ggkhzfxpd99df4syj3zc6350q3fxi0kv9"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "vendor")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/cloudflare/redoctober"
      #:test-flags #~(list "-vet=off")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-imports
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (substitute* "server/server.go"
                  (("github.com/coreos/go-systemd/activation")
                   "github.com/coreos/go-systemd/v22/activation")))))
          (add-before 'check 'fix-bin-path-for-tests
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (substitute* "redoctober_test.go"
                  (("\\./redoctober")
                   (string-append #$output "/bin/redoctober")))))))))
    (propagated-inputs
     (list go-github-com-coreos-go-systemd-v22
           ;; Reporting to Sentry is not enabled by default in
           ;; <report/report.go>.
           go-github-com-getsentry-sentry-go
           go-github-com-prometheus-client-golang
           go-golang-org-x-crypto))
    (home-page "https://github.com/cloudflare/redoctober")
    (synopsis "Cloudflare Red October key management support for Golang")
    (description
     "This package provides an implementation of the Red October keyserver
protocol for Golang.  It uses the
@url{https://en.wikipedia.org/wiki/Two-person_rule, Two-Person Rule} to
protect sensitive data, which means it supports generating, distributing, and
recovering keys among multiple parties with configurable quorum requirements.
The package include Go source library and @code{redoctober} command.")
    (license license:bsd-2)))

(define-public go-github-com-cloudwego-base64x
  (package
    (name "go-github-com-cloudwego-base64x")
    (version "0.1.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cloudwego/base64x")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1f394m92xspc03sfwijbbn86ywm4q31aw86hd4d87ckrnbxp3mrc"))
       (snippet
        #~(begin (use-modules (guix build utils))
                 (delete-file-recursively "bench")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/cloudwego/base64x"
      ;; 'base64x.go' references 'b64encode' and 'b64decode',
      ;; which are defined only in 'native_amd64.go' (restricted
      ;; to amd64 by its filename), so compilation fails on
      ;; non-x86-64.
      #:skip-build? (not (target-x86-64?))
      #:tests? (and (not (%current-target-system))
                    (target-x86-64?))))
    (native-inputs
     (list go-github-com-davecgh-go-spew
           go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-bytedance-sonic-loader
           go-github-com-klauspost-cpuid-v2))
    (home-page "https://github.com/cloudwego/base64x")
    (synopsis "Drop-in replacement of the std @code{encoding/base64} library")
    (description
     "This package provides a drop-in replacement of the Golang standard
@code{encoding/base64} library.")
    (license (list license:asl2.0 license:asl2.0))))

(define-public go-github-com-codahale-rfc6979
  (package
    (name "go-github-com-codahale-rfc6979")
    (version "0.0.0-20141003034818-6a90f24967eb")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/codahale/rfc6979")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07p51hmvvzvn84mg1c3kmp799j7jf7w15770qw8qz9q7j8frx03f"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/codahale/rfc6979"))
    (home-page "https://github.com/codahale/rfc6979")
    (synopsis "Deterministic ECDSA signatures in Go")
    (description
     "This package implements @url{https://www.rfc-editor.org/rfc/rfc6979, RFC
6979}, which describes how to generate deterministic ECDSA signatures.
Deterministic signatures remove the need for a random number generator during
signing.")
    (license license:isc)))

(define-public go-github-com-containerd-imgcrypt-v2
  (package
    (name "go-github-com-containerd-imgcrypt-v2")
    (version "2.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/containerd/imgcrypt")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vmq8fkqz0vcm1023lmrka8siasg5kj59k21101kk4n632zzwwn4"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - github.com/containerd/imgcrypt/cmd
            (delete-file-recursively "cmd")))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Cycles with go-github-com-containerd-containerd-v2
      #:tests? #f
      #:import-path "github.com/containerd/imgcrypt/v2"))
    (propagated-inputs
     (list go-github-com-containerd-errdefs
           go-github-com-containerd-platforms
           go-github-com-containerd-typeurl-v2
           go-github-com-containers-ocicrypt
           go-github-com-opencontainers-go-digest
           go-github-com-opencontainers-image-spec))
    (home-page "https://github.com/containerd/imgcrypt")
    (synopsis "OCI Image Encryption Package")
    (description
     "The @code{imgcrypt} library provides API extensions for containerd to
support encrypted container images.")
    (license license:asl2.0)))

(define-public go-github-com-containerd-imgcrypt
  (package
    (inherit go-github-com-containerd-imgcrypt-v2)
    (name "go-github-com-containerd-imgcrypt")
    (version "1.1.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/containerd/imgcrypt")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vr82v8g45zjm2khkq66fffs4ykkwnc0cjv4ylc5xbgb3z4zm4y7"))))
    (arguments
     (list
      #:tests? #f       ;source only package
      #:import-path "github.com/containerd/imgcrypt"))
    (propagated-inputs
     (list ;; go-github-com-containerd-containerd    ;cycles
           go-github-com-containerd-typeurl
           go-github-com-containers-ocicrypt
           go-github-com-gogo-protobuf
           go-github-com-opencontainers-go-digest
           go-github-com-opencontainers-image-spec))))

(define-public go-github-com-containers-libtrust
  (package
    (name "go-github-com-containers-libtrust")
    (version "0.0.0-20230121012942-c1716e8a8d01")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/containers/libtrust")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xlyiravmpryz4piaczjwg09q599nfxr3vlgnbv55x3jvy71j0yg"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; tlsdemo contains demo executables (separate main packages) which
            ;; are meant to be run with "go run"--not compiled together.
            (delete-file-recursively "tlsdemo")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/containers/libtrust"))
    (home-page "https://github.com/containers/libtrust")
    (synopsis "Primitives for identity and authorization for containers")
    (description
     "Libtrust is a library for managing authentication and authorization
using public key cryptography.  It provides authorization and access control
through a distributed trust graph.  It's maintained fork of
@url{https://github.com/docker-archive-public/docker.libtrust}.")
    (license license:asl2.0)))

(define-public go-github-com-containers-ocicrypt
  (package
    (name "go-github-com-containers-ocicrypt")
    (version "1.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/containers/ocicrypt")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hy08qfb68hggw343axaj2k262zv40a7gb464kvp5j0f4qi43p74"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/containers/ocicrypt"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; pkcs11helpers_test.go:72: No module could be found;
                       ;; it's just empty test file.
                       (list "TestParsePkcs11KeyFileGood"
                             ;; Tests search for gnutls, when added still
                             ;; failing.
                             "TestKeyWrapPkcs11Invalid"
                             "TestKeyWrapPkcs11Success"
                             "TestPkcs11EncryptDecrypt"
                             "TestPkcs11EncryptDecryptPubkey")
                       "|"))))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-go-jose-go-jose-v4
           go-github-com-golang-protobuf
           go-github-com-miekg-pkcs11
           go-github-com-opencontainers-go-digest
           go-github-com-opencontainers-image-spec
           go-github-com-sirupsen-logrus
           go-github-com-smallstep-pkcs7
           go-github-com-stefanberger-go-pkcs11uri
           go-golang-org-x-crypto
           go-golang-org-x-term
           go-google-golang-org-grpc
           go-gopkg-in-yaml-v3))
    (home-page "https://github.com/containers/ocicrypt")
    (synopsis "Encryption libraries for Encrypted OCI Container images")
    (description
     "The @code{ocicrypt} library is the OCI image spec implementation of container
image encryption.  More details of the spec can be seen in the
@url{https://github.com/opencontainers/image-spec/pull/775, OCI repository}.
The purpose of this library is to encode spec structures and consts in code,
as well as provide a consistent implementation of image encryption across
container runtimes and build tools.")
    (license license:asl2.0)))

(define-public go-github-com-cronokirby-saferith
  (package
    (name "go-github-com-cronokirby-saferith")
    (version "0.33.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cronokirby/saferith")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0g510g9zcqp6rjjxlqdv72jsb0m7hmahcia3nvmw5gac1nml7q2q"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/cronokirby/saferith"))
    (home-page "https://github.com/cronokirby/saferith")
    (synopsis "Safe arbitrary-sized arithmetic")
    (description
     "The purpose of this package is to provide a version of arbitrary sized
arithmetic, in a safer (i.e. constant-time) way, for cryptography.")
    (license license:expat)))

(define-public go-github-com-davidlazar-go-crypto
  (package
    (name "go-github-com-davidlazar-go-crypto")
    (version "0.0.0-20200604182044-b73af7476f6c")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/davidlazar/go-crypto")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10lbh8ask8hswgz2bavi6gq00dqc3y7apvkha1dhnbicwj9jqf38"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/davidlazar/go-crypto"
      #:phases
      #~(modify-phases %standard-phases
          ;; XXX: Run all tests, workaround for go-build-system's lack of Go
          ;; modules support.
          (delete 'build)
          (replace 'check
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (when tests?
                (with-directory-excursion (string-append "src/" import-path)
                  (invoke "go" "test" "-v" "./..."))))))))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/davidlazar/go-crypto")
    (synopsis "Cryptographic packages for Golang")
    (description
     "This package produces a collection of cryptographic utilities,
including the following:
@itemize
@item @code{drbg}: a cryptographically secure pseudorandom number generator as
specified in
@url{https://nvlpubs.nist.gov/nistpubs/SpecialPublications/NIST.SP.800-90Ar1.pdf,NIST SP
800-90A}
@item @code{encoding/base32}: a compact base32 encoder
@item @code{secretkey}: user-friendly secret keys that can be used with
secretbox
@item @code{salsa20}: a streaming interface (cipher.Stream) for the Salsa20
stream cipher
@item @code{poly1305}: a streaming interface (hash.Hash) for the Poly1305
one-time authenticator as specified in
@url{http://cr.yp.to/mac/poly1305-20050329.pdf, poly1305}
@end itemize")
    (license license:expat)))

(define-public go-github-com-dchest-siphash
  (package
    (name "go-github-com-dchest-siphash")
    (version "1.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dchest/siphash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d6vbg5i5r6pgfk3vh93a20jdj67lgr17dk2iml7fffw67i25a2c"))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/dchest/siphash"))
    (home-page "https://github.com/dchest/siphash")
    (synopsis "Go library for pseudorandom functions")
    (description
     "SipHash is a family of pseudorandom functions (PRFs) optimized
for speed on short messages.")
    (license license:cc0)))

(define-public go-github-com-decred-dcrd-crypto-blake256
  (package
    (name "go-github-com-decred-dcrd-crypto-blake256")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/decred/dcrd")
             (commit (go-version->git-ref version #:subdir "crypto/blake256"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mjzlyz2a3516g46kv421nacjd7p4g9l8ih4i7xijvsi480s5pja"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packed as separated
            ;; packages.
            (for-each
             delete-file-recursively
             (list "addrmgr" "bech32" "blockchain/standalone" "certgen"
                   "chaincfg/chainhash" "chaincfg" "connmgr" "container/lru"
                   "crypto/blake256/internal/_asm" "crypto/rand"
                   "crypto/ripemd160" "database" "dcrec/edwards" "dcrec" "dcrjson"
                   "dcrutil" "gcs" "hdkeychain" "math/uint256" "mixing" "peer"
                   "rpc/jsonrpc/types" "rpcclient" "txscript" "wire"))))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/decred/dcrd/crypto/blake256"
      #:unpack-path "github.com/decred/dcrd"))
    (home-page "https://github.com/decred/dcrd")
    (synopsis "BLAKE-256/BLAKE-224 crypto hash functions implementation")
    (description
     "Package blake256 implements BLAKE-256 and BLAKE-224 with SSE2, SSE4.1,
and AVX acceleration and zero allocations.")
    (license license:isc)))

(define-public go-github-com-decred-dcrd-dcrec-secp256k1-v4
  (package
    (name "go-github-com-decred-dcrd-dcrec-secp256k1-v4")
    (version "4.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/decred/dcrd")
             (commit (go-version->git-ref version #:subdir "dcrec/secp256k1"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "069v37xz9wxyjj79ag462kafhzdjq7jahp20kilx4435h8vhxxyg"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packed as separated
            ;; packages.  Delete any intersecting ones to prevent "Permission
            ;; denied" when they are in use as inputs.
            (for-each delete-file-recursively (list "crypto/blake256"))))))
    (build-system go-build-system)
    (arguments
     (list
      ;; It needs to be github.com/decred/dcrd/dcrec/secp256k1/v4
      #:import-path "github.com/decred/dcrd/dcrec/secp256k1"
      #:unpack-path "github.com/decred/dcrd"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'adjust-import-path
            (lambda* (#:key import-path #:allow-other-keys)
              (let* ((origin (string-append #$output "/src/" import-path) )
                     (tmp (string-append #$output "/src/" "_tmp"))
                     (import-path (string-append origin "/v4")))
                (format #t "Adjusting paths: ~a~%~a~%~a~%" origin tmp import-path)
                (mkdir tmp)
                (copy-recursively origin tmp)
                (delete-file-recursively origin)
                (mkdir-p import-path)
                (rename-file tmp import-path)))))))
    (propagated-inputs
     (list go-github-com-decred-dcrd-crypto-blake256))
    (home-page "https://github.com/decred/dcrd")
    (synopsis "Optimized secp256k1 elliptic curve operations")
    (description
     "This package provides an optimized pure Go implementation of elliptic
curve cryptography operations over the secp256k1 curve as well as data
structures and functions for working with public and private secp256k1 keys as
cpecified in the @url{https://www.secg.org/sec2-v2.pdf} standard.

In addition, sub packages are provided to produce, verify, parse, and
serialize ECDSA signatures and EC-Schnorr-DCRv0 (a custom Schnorr-based
signature scheme specific to Decred) signatures.  See the README.md files in
the relevant sub packages for more details about those aspects.")
    (license license:isc)))

(define-public go-github-com-dgryski-dgoogauth
  (package
    (name "go-github-com-dgryski-dgoogauth")
    (version "0.0.0-20190221195224-5a805980a5f3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dgryski/dgoogauth")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ma09ghwwizxaby37jmd9xjp6560p8lp29qqi8g4xw1d35h9nhny"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dgryski/dgoogauth"))
    (home-page "https://github.com/dgryski/dgoogauth")
    (synopsis "Google Authenticator for Golang")
    (description
     "This is a Go implementation of the Google Authenticator library as
specified in @url{https://www.rfc-editor.org/rfc/rfc4226, RFC 4226} and
@url{https://www.rfc-editor.org/rfc/rfc6238, RFC 6238}.")
    (license license:asl2.0)))

(define-public go-github-com-dgryski-go-farm
  (package
    (name "go-github-com-dgryski-go-farm")
    (version "0.0.0-20200201041132-a6ae2369ad13")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dgryski/go-farm")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qbz4a4fv3853ix974x02q1129kc4xxf0c92ib5sdpsq04zjbqv8"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dgryski/go-farm"))
    (home-page "https://github.com/dgryski/go-farm")
    (synopsis "Farmhash implementation in Golang")
    (description
     "FarmHash provides hash functions for strings and other data.  The
functions mix the input bits thoroughly but are not suitable for cryptography.
It is implemented as a mechanical translation of the non-SSE4/non-AESNI hash
functions from @url{https://github.com/google/farmhash,Google's FarmHash}.")
    (license license:expat)))

(define-public go-github-com-dgryski-go-metro
  (package
    (name "go-github-com-dgryski-go-metro")
    (version "0.0.0-20250106013310-edb8663e5e33")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dgryski/go-metro")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0had4wbhhghr3rbm5v4dcj73nlq49k1mpklqn9gkmzkkxfs8hf6z"))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/dgryski/go-metro"))
    (home-page "https://github.com/dgryski/go-metro")
    (synopsis "Go translation of MetroHash")
    (description
     "This package provides a Go translation of the
@url{https://github.com/jandrewrogers/MetroHash, reference C++ code for
MetroHash}, a high quality, high performance hash algorithm.")
    (license license:expat)))

(define-public go-github-com-dgryski-go-mph
  (package
    (name "go-github-com-dgryski-go-mph")
    (version "0.0.0-20211217222804-81a8625fb7ed")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dgryski/go-mph")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10q8l4jdzqf54bnnxka2jk6qzayri3ijv51knn1n0iimfric8w9g"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dgryski/go-mph"))
    (propagated-inputs
     (list go-github-com-dgryski-go-metro))
    (home-page "https://github.com/dgryski/go-mph")
    (synopsis "Go minimal perfect hash function")
    (description
     "This package implements a hash/displace minimal perfect hash function.")
    (license license:expat)))

(define-public go-github-com-dgryski-go-rendezvous
  (package
    (name "go-github-com-dgryski-go-rendezvous")
    (version "0.0.0-20200823014737-9f7001d12a5f")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dgryski/go-rendezvous")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hhdbsm5k19kh1fyxs4aibza9jylils4p3555lr8xalhj2iz3zlz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dgryski/go-rendezvous"))
    (home-page "https://github.com/dgryski/go-rendezvous")
    (synopsis "Hashing functions for Golang")
    ;; Project provides no README.
    (description
     "This package provides a hashing function.")
    (license license:expat)))

(define-public go-github-com-digitorus-pkcs7
  (package
    (name "go-github-com-digitorus-pkcs7")
    (version "0.0.0-20250730155240-ffadbf3f398c")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/digitorus/pkcs7")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0snamp6fbg5vir0lsw5wzvyagrdd832lw6k7cnvcahcgp8l084zc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/digitorus/pkcs7"))
    (native-inputs
     (list openssl))
    (home-page "https://github.com/digitorus/pkcs7")
    (synopsis "PKCS#7 implementation for Go")
    (description
     "This package implements parsing and generation of some
PKCS#7/Cryptographic Message
Syntax (@url{https://www.rfc-editor.org/rfc/rfc2315},
@url{https://www.rfc-editor.org/rfc/rfc5652, RFC 2315}, RFC 5652) structures
for Go applications.  It's an alternative fork of deprecated
@url{https://github.com/mozilla-services/pkcs7}.")
    (license license:expat)))

(define-public go-github-com-dromara-dongle
  (package
    (name "go-github-com-dromara-dongle")
    (version "1.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dromara/dongle")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0c4kiv2xk0s6lb2svdy2y38rklx4qj95asniwv3s24h69frabb6x"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dromara/dongle"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://dongle.go-pkg.com/")
    (synopsis "Semantic and developer-friendly crypto package for Golang")
    (description
     "Package dongle is a simple, semantic and developer-friendly Golang
crypto package.")
    (license license:expat)))

(define-public go-github-com-dromara-dongle-1.0
  ;; Source only package to build rclone@1.75.1, remove when is not required.
  (hidden-package
   (package
     (inherit go-github-com-dromara-dongle)
     (name "go-github-com-dromara-dongle")
     (version "1.0.1")
     (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/dromara/dongle")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "1idxj5w0dvp4khh3zldp801whk2lhq4cfibqq7jbjp1p31wybxbz"))))
     (arguments
      (list
       #:tests? #f
       #:skip-build? #t
       #:import-path "github.com/dromara/dongle")))))

(define-public go-github-com-dvsekhvalnov-jose2go
  (package
    (name "go-github-com-dvsekhvalnov-jose2go")
    (version "1.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dvsekhvalnov/jose2go")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i43sg8anga22vv2gd40y8nmns10xzmsb3nlvb1p7ikal7h6d9fh"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/dvsekhvalnov/jose2go"))
    (native-inputs
     (list go-gopkg-in-check-v1))
    (home-page "https://github.com/dvsekhvalnov/jose2go")
    (synopsis "Go implementation of Javascript Object Signing and Encryption spec")
    (description
     "This package provides a Go library for generating, decoding,and
encrypting JSON Web Tokens (JWT).  It relies only on the standard library.")
    (license license:expat)))

(define-public go-github-com-eclipse-keypont-crypto11
  ;; It was previously known as github.com/ThalesGroup/crypto11.  Upstream
  ;; note: "This module has moved to a new home. Please use
  ;; github.com/eclipse-keypont/crypto11 instead."
  (package
    (name "go-github-com-eclipse-keypont-crypto11")
    (version "1.6.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/eclipse-keypont/crypto11")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0brl1qn4p0j3qsr5dxw9sf7qq7lzdvwrzsqhv3q87hp01iwiy2vb"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Segfaulted, which is not the best for crypto library.
      ;; failed to create module context: failed to open module
      #:tests? #f
      #:import-path "github.com/eclipse-keypont/crypto11"))
    (propagated-inputs
     (list go-github-com-miekg-pkcs11
           go-github-com-pkg-errors
           go-github-com-thales-e-security-pool))
    (home-page "https://github.com/eclipse-keypont/crypto11")
    (synopsis "Golang @code{crypto} interfaces that uses PKCS#11 as a backend")
    (description
     "This package provides an implementation of the standard Golang
@code{crypto} interfaces that uses PKCS#11 as a backend.

The supported features are:

@itemize
@item generation and retrieval of RSA, DSA and ECDSA keys
@item importing and retrieval of x509 certificates
@item PKCS#1 v1.5 signing
@item PKCS#1 PSS signing
@item PKCS#1 v1.5 decryption
@item PKCS#1 OAEP decryption
@item ECDSA signing
@item DSA signing
@item random number generation
@item AES and DES3 encryption and decryption
@item HMAC support
@end itemize")
    (license license:expat)))

(define-public go-github-com-eclipse-keypont-crypto11-v2
  (package
    (inherit go-github-com-eclipse-keypont-crypto11)
    (name "go-github-com-eclipse-keypont-crypto11-v2")
    (version "2.0.0-rc5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/eclipse-keypont/crypto11")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1zzms2fxcsvl0b0z1yj8c327lmhq8wjk7wcr3fbl00wzag69fay6"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/eclipse-keypont/crypto11/v2"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-eclipse-keypont-pkcs11-go))))

(define-public go-github-com-eclipse-keypont-pkcs11-go
  (package
    (name "go-github-com-eclipse-keypont-pkcs11-go")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/eclipse-keypont/pkcs11-go")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ydvxdi8k3v4ncaimk7vm8bgzgjz5cr6a0jpgwx6ngaz9j2d5zrk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/eclipse-keypont/pkcs11-go"))
    (home-page "https://github.com/eclipse-keypont/pkcs11-go")
    (synopsis "OASIS PKCS #11 v3.2 specification in GoLang")
    (description
     "This package provides a Go binding for the
@url{https://docs.oasis-open.org/pkcs11/pkcs11-spec/v3.2/pkcs11-spec-v3.2.html,
OASIS PKCS #11 (Cryptoki) v3.2} cryptographic token interface, including
post-quantum (ML-KEM / ML-DSA) and other v3.2 additions.")
    (license license:expat)))

(define-public go-github-com-elithrar-simple-scrypt
  (package
    (name "go-github-com-elithrar-simple-scrypt")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/elithrar/simple-scrypt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xkyw6gdy9cxj7l20cmd97axcsbf0jmcfw94c4gyy1hnd4drszzf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/elithrar/simple-scrypt"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/elithrar/simple-scrypt")
    (synopsis "Generating, comparing and inspecting password hashes library")
    (description
     "Package scrypt provides a convenience wrapper around Go's existing
@code{crypto/scrypt} package that makes it easier to securely derive strong
keys from weak inputs (i.e.  user passwords).  The package provides password
generation, constant-time comparison and parameter upgrading for scrypt
derived keys.")
    (license license:expat)))

(define-public go-github-com-emersion-go-bcrypt
  (package
    (name "go-github-com-emersion-go-bcrypt")
    (version "0.0.0-20170822072041-6e724a1baa63")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/emersion/go-bcrypt")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pchrgs05w30iqbh4d6iys4wvlyajsdwchp5mkf59amgsbyjaqgm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/emersion/go-bcrypt"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/emersion/go-bcrypt")
    (synopsis "Extract of bcrypt from golang.org/x/crypto/bcrypt")
    (description
     "This package provides an extract @code{bcrypt} from
@code{golang.org/x/crypto/bcrypt}.")
    (license license:bsd-3)))

(define-public go-github-com-emersion-go-pgpmail
  (package
    (name "go-github-com-emersion-go-pgpmail")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/emersion/go-pgpmail")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fiqpdwxnfba2cgij7j83dfqc0zz4mq95x15wicgm5f3vjr1xg5h"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/emersion/go-pgpmail"))
    (propagated-inputs
     (list go-github-com-emersion-go-message
           go-github-com-protonmail-go-crypto
           go-golang-org-x-text))
    (home-page "https://github.com/emersion/go-pgpmail")
    (synopsis "PGP mail encryption for Go")
    (description "The pgpmail package implements PGP encryption for e-mail
messages.")
    (license license:expat)))

(define-public go-github-com-emmansun-base64
  (package
    (name "go-github-com-emmansun-base64")
    (version "0.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/emmansun/base64")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mkkk9xhc55jfq1nbavb8vivv2xb8sp0l807ci0ak3aimxxjqj9c"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/emmansun/base64"))
    (propagated-inputs (list go-golang-org-x-sys))
    (home-page "https://github.com/emmansun/base64")
    (synopsis "SIMD-accelerated drop-in replacement for Go's encoding/base64")
    (description
     "Package base64 implements base64 encoding as specified by
@url{https://rfc-editor.org/rfc/rfc4648.html, RFC 4648}.  This package keeps
the same public API and behavior as Go's standard @code{encoding/base64},
while using architecture-specific SIMD implementations where available.")
    (license license:bsd-3)))

(define-public go-github-com-fernet-fernet-go
  (package
    (name "go-github-com-fernet-fernet-go")
    (version "0.0.0-20240119011108-303da6aec611")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/fernet/fernet-go")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pvc4v4r1sh7zgfps39wvdzh2j9a9fgfwrmhhad5l2sgq15kh70z"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/fernet/fernet-go"))
    (home-page "https://github.com/fernet/fernet-go")
    (synopsis "Fernet symmetric encryption for Golang")
    (description
     "This package provides a Golang implementation of the Fernet symmetric
encryption specification.  It handles key management, token creation,
encryption/decryption, and integrity verification.")
    (license license:expat)))

(define-public go-github-com-flynn-noise
  (package
    (name "go-github-com-flynn-noise")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/flynn/noise")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13rbd9x2vm9yzaws0aznjjnqgx9k9c7hp5j1d6za6k09vadrsw40"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/flynn/noise"))
    (native-inputs
     (list go-gopkg-in-check-v1))
    (propagated-inputs
     (list  go-golang-org-x-crypto))
    (home-page "https://github.com/flynn/noise")
    (synopsis "Go implementation of the Noise protocol framework")
    (description
     "@code{noise} implements the Noise protocol framework.  Noise is a
low-level framework for building crypto protocols.  Noise protocols support
mutual and optional authentication, identity hiding, forward secrecy, zero
round-trip encryption, and other advanced features.")
    (license license:bsd-3)))

(define-public go-github-com-foxboron-go-tpm-keyfiles
  (package
    (name "go-github-com-foxboron-go-tpm-keyfiles")
    (properties '((commit . "515ba073c4c178a74ba559629f51bf7052334888")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260902202739-8c9c2d1005f4")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/foxboron/go-tpm-keyfiles")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0746zj3xhlbyc6iha7xh3r90cacy5x43jj8gk5hnyx1p9y0yc789"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/foxboron/go-tpm-keyfiles"))
    (native-inputs
     ;; Tests run against the in-process TPM simulator, whose C code needs
     ;; libcrypto.
     (list go-github-com-google-go-tpm-tools openssl))
    (propagated-inputs (list go-github-com-google-go-tpm
                             go-golang-org-x-crypto))
    (home-page "https://github.com/foxboron/go-tpm-keyfiles")
    (synopsis "Go implementation of the ASN.1 TPM 2.0 key file format")
    (description
     "This library implements the @code{TPM 2.0 Key File} format used to
store TPM-wrapped private keys on disk, as consumed by ssh-tpm-agent and the
OpenSSL TPM2 provider.")
    (license license:expat)))

(define-public go-github-com-gaukas-godicttls
  (package
    (name "go-github-com-gaukas-godicttls")
    (version "0.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gaukas/godicttls")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0n9i0b9nbwq7ms36r34kfc346prrif78hhp55gmbkvlgvsc3m2af"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/gaukas/godicttls"))
    (home-page "https://github.com/gaukas/godicttls")
    (synopsis "Dictionary for TLS")
    (description "This package provides a dictionary for TLS written in Go
providing bidirectional mapping values to their names, plus enum convenience
for values.")
    (license license:bsd-3)))

(define-public go-github-com-getsops-gopgagent
  (package
    (name "go-github-com-getsops-gopgagent")
    (version "0.0.0-20241224165529-7044f28e491e")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/getsops/gopgagent")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1n1r7jkb48y06jw2dhkaqs33j6qgwf9fvbisd1zsr6v2k7wgfvf3"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            (for-each
             (lambda (f)
               ;; XXX: Without this snippet the build fails with
               ;; code in directory github.com/getsops/gopgagent
               ;; expects import "go.mozilla.org/gopgagent"
               (substitute* f
                 (("import \"go\\.mozilla\\.org/gopgagent\"") "")))
             '("gpgagent.go" "gpgagent_test.go"))
            #t))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/getsops/gopgagent"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://github.com/getsops/gopgagent")
    (synopsis "GPG Agent helpers for Go")
    (description
     "This package provides an API to interact with the local GPG Agent from
Golang.")
    (license license:asl2.0)))

(define-public go-github-com-gliderlabs-ssh
  (package
    (name "go-github-com-gliderlabs-ssh")
    (version "0.3.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gliderlabs/ssh")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01svn6n2i7gb3j4wvjh3d7xyh3n0kxm5cda2kg9vgpl1l3bbsvqm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gliderlabs/ssh"))
    (propagated-inputs
     (list go-github-com-anmitsu-go-shlex
           go-golang-org-x-crypto))
    (home-page "https://github.com/gliderlabs/ssh")
    (synopsis "SSH servers in Golang")
    (description
     "Package ssh wraps the crypto/ssh package with a higher-level API for
building SSH servers.  The goal of the API was to make it as simple as using
net/http, so the API is very similar.")
    (license license:bsd-3)))

(define-public go-github-com-go-asn1-ber-asn1-ber
  (package
    (name "go-github-com-go-asn1-ber-asn1-ber")
    (version "1.5.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/go-asn1-ber/asn1-ber")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xa1s1q2is9fr02pvrc9sq8zfq9ba6gk64yg1ncglppp30f50q52"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-asn1-ber/asn1-ber"))
    (home-page "https://github.com/go-asn1-ber/asn1-ber")
    (synopsis "ASN.1 BER encoding and decoding in Go")
    (description
     "This package provides @acronym{Abstract Syntax Notation One, ASN.1} BER
encoding and decoding in the Go language.")
    (license license:expat)))

(define-public go-github-com-go-faster-city
  (package
    (name "go-github-com-go-faster-city")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-faster/city")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0nssg8ynnsk4isrh88h4v8srzq46z8lqb867gr0dbpkasmq3d8dx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/go-faster/city"))
    (home-page "https://github.com/go-faster/city")
    (synopsis "CityHash implementation in Go")
    (description
     "Package city implements @code{CityHash}, a family of hash functions for
strings, in Go and it's a fork of
@url{https://github.com/tenfyzhong/cityhash}.")
    (license license:expat)))

(define-public go-github-com-go-piv-piv-go-v2
  ;; XXX: v2/piv/certs/gen.sh pulls certificates from
  ;; <https://developers.yubico.com/PKI> and stores them in the project's
  ;; source.
  (package
    (name "go-github-com-go-piv-piv-go-v2")
    (version "2.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/go-piv/piv-go")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "073k63x4pxp2j3xlzk8cb2lb12cwxy2n413y0qz95ivf1yxcdvlq"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/go-piv/piv-go/v2"
      #:unpack-path "github.com/go-piv/piv-go"))
    ;; pkg-config and pcsc-lite would be required in final package which uses
    ;; go-github-com-go-piv-piv-go-v2.
    (native-inputs (list pkg-config))
    (inputs (list pcsc-lite))
    (propagated-inputs (list go-golang-org-x-crypto))
    (home-page "https://github.com/go-piv/piv-go")
    (synopsis "Keys and certificates for YubiKeys in Go")
    (description
     "YubiKeys implement the PIV specification for managing smart card
certificates.  This applet is a simpler alternative to GPG for managing
asymmetric keys on a YubiKey.

This package is an alternative to Paul Tagliamonte's
@url{https://github.com/paultag/go-ykpiv, go-ykpiv}, a wrapper for YubiKey's
@code{ykpiv.h} C library." )
    (license (list license:asl2.0
                   ;; v2/third_party/rsa contains a fork of internal
                   ;; crypto/rsa logic to allow computation of PSS padding.
                   license:bsd-3))))

(define-public go-github-com-golang-jwt-jwt
  (package
    (name "go-github-com-golang-jwt-jwt")
    (version "3.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golang-jwt/jwt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hq8wz11g6kddx9ab0icl5h3k4lrivk1ixappnr5db2ng2wjks9c"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/golang-jwt/jwt"))
    (home-page "https://github.com/golang-jwt/jwt")
    (synopsis "Go implementation of JSON Web Tokens")
    (description
     "This package provides a Go implementation of
@url{https://datatracker.ietf.org/doc/html/rfc7519, JSON Web Tokens} and
supports the parsing and verification as well as the generation and signing of
JSON Web Tokens.  The currently supported signing algorithms are HMAC SHA,
RSA, RSA-PSS, and ECDSA, though hooks are present for adding your own.")
    (license license:expat)))

(define-public go-github-com-golang-jwt-jwt-v4
  (package
    (inherit go-github-com-golang-jwt-jwt)
    (name "go-github-com-golang-jwt-jwt-v4")
    (version "4.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golang-jwt/jwt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1m7c9lwlmd0lnn0hyby1rb3f4nwn4xcjgca218frj0hi0krqn8kp"))))
    (arguments
     (list
      #:import-path "github.com/golang-jwt/jwt/v4"))))

(define-public go-github-com-golang-jwt-jwt-v5
  (package
    (inherit go-github-com-golang-jwt-jwt-v4)
    (name "go-github-com-golang-jwt-jwt-v5")
    (version "5.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/golang-jwt/jwt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1h2r420031i405p1mn9z0g959fxx7lk9lgjx47vn4qdpgz62rc47"))))
    (arguments
     (list
      #:import-path "github.com/golang-jwt/jwt/v5"))))

(define-public go-github-com-google-go-tpm
  (package
    (name "go-github-com-google-go-tpm")
    (version "0.9.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/google/go-tpm")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17210acrj3kd9k9l6grlgqzq1063981mscwwws3mjdzlm3r4bn9g"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/google/go-tpm"
      ;; github.com/google/go-tpm-tools needs to be boostrapped.
      #:test-subdirs
      #~(list "legacy/tpm2"
              "legacy/tpm2/credactivation"
              "tpm"
              "tpm2/transport/linuxtpm"
              "tpm2/transport/linuxudstpm"
              "tpm2/transport/tcp"
              "tpmutil")))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list ;; go-github-com-google-go-tpm-tools
           go-golang-org-x-sys))
    (home-page "https://github.com/google/go-tpm")
    (synopsis "Go-TPM Legacy TPM 2.0 library")
    (description
     "This package provides a functionality to communicate directly with a
@acronym{Trusted Platform Module, TPM} device.  The libraries don't implement
the entire spec for neither 1.2 nor 2.0.

Included submodules:
@itemize
@item @code{tpm} - TPM 1.2 client library
@item @code{tpm2} - TPM 2.0 client library.
@item @code{direct} - the prototype \"TPMDirect\" TPM 2.0 API, which is
intended to (eventually) be 1:1 with the TPM 2.0 spec
@end itemize")
    (license license:asl2.0)))

(define-public go-github-com-google-go-tpm-tools
  (package
    (name "go-github-com-google-go-tpm-tools")
    (version "0.4.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/google/go-tpm-tools")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rdgs2w8cz0h9aik9qkg89l62xzfjd0fszzpvrpygmcbacc42iz4"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately.
            (for-each delete-file-recursively
                      (list "agent" "cmd" "keymanager" "launcher"
                            "verifier"))))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Source only for now.
      #:skip-build? #t
      #:tests? #f
      #:import-path "github.com/google/go-tpm-tools"))
    (native-inputs
     (list go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-github-com-google-go-tpm
           go-google-golang-org-protobuf

           ;; TODO: Complete packaging.
           ;; go-github-com-google-go-attestation
           ;; go-github-com-google-go-eventlog
           ;; go-github-com-google-go-sev-guest
           ;; go-github-com-google-go-tdx-guest
           ;; go-github-com-google-logger
           #;go-github-com-googlecloudplatform-confidential-space-server))
    (home-page "https://github.com/google/go-tpm-tools")
    (synopsis "High-level API for using TPMs in Go")
    (description
     "The @code{go-tpm-tools} module is a
@url{https://trustedcomputinggroup.org/resource/trusted-platform-module-2-0-a-brief-introduction/,
TPM 2.0} support library designed to complement
@url{https://github.com/google/go-tpm, Go-TPM}.")
    (license license:asl2.0)
    ;; XXX: Don't expose since it's a partial package.
    (properties '((hidden? . #t)))))

;; This repo was archived by the owner on Aug 25, 2025. It is now read-only.
(define-public go-github-com-google-go-tspi
  (package
    (name "go-github-com-google-go-tspi")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/go-tspi")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ql299zpkjrh7nffvasspf940b9gdi42acfzkwbkf0bsdciqs07r"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; Source only package, it requires trousers/tss.h.
      #:skip-build? #t
      #:tests? #f
      #:import-path "github.com/google/go-tspi"))
    (propagated-inputs
     (list go-github-com-google-certificate-transparency-go))
    (home-page "https://github.com/google/go-tspi")
    (synopsis
     "Go bindings and support code for libtspi and tpm communication")
    (description
     "This is a library providing a set of bindings for communication between
code written in Go and libtspi, the library responsible for providing a TPM
control interface.")
    (license license:asl2.0)))

(define-public go-github-com-gopasspw-gopass
  (package
    (name "go-github-com-gopasspw-gopass")
    (version "1.17.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/gopasspw/gopass")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wvzq37lx716dyqaqb2didlim5cmaq0akndkbf19fyr065ny4naj"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/gopasspw/gopass"
      ;; XXX: Remove when all inputs are packaged.
      #:test-subdirs
      #~(list "pkg/set" "pkg/debug" "pkg/pwgen" "pkg/qrcon" "tests/can"
              "pkg/fsutil" "pkg/passkey" "pkg/protect" "pkg/tempfile"
              "internal/diff" "internal/tree" "pkg/hibp/dump" "helpers/semdup"
              "internal/cache" "internal/store" "internal/hashsum"
              "helpers/changelog" "helpers/commitmsg" "internal/reminder"
              "pkg/pwgen/pwrules" "internal/recipients" "internal/cache/ghssh"
              "helpers/semdup/analyzer" "internal/pwschemes/bcrypt"
              "internal/pwschemes/argon2i" "internal/backend/crypto/gpg"
              "internal/pwschemes/argon2id"
              "internal/backend/crypto/gpg/colons"
              "internal/backend/crypto/gpg/gpgconf"
              "internal/backend/crypto/age/identityfile"
              "internal/backend/crypto/age/identityfile")))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-filippo-io-age
           go-github-com-blang-semver-v4
           go-github-com-caspr-io-yamlpath
           go-github-com-cenkalti-backoff-v4
           go-github-com-dustin-go-humanize
           go-github-com-ergochat-readline
           go-github-com-fatih-color
           go-github-com-godbus-dbus-v5
           go-github-com-google-go-github-v61
           go-github-com-gopasspw-gitconfig
           go-github-com-hashicorp-golang-lru-v2
           go-github-com-jsimonetti-pwscheme
           go-github-com-kballard-go-shellquote
           go-github-com-mattn-go-colorable
           go-github-com-mattn-go-isatty
           go-github-com-mattn-go-tty
           go-github-com-mitchellh-go-ps
           go-github-com-muesli-crunchy
           go-github-com-pquerna-otp
           go-github-com-protonmail-go-crypto
           go-github-com-schollz-closestmatch
           go-github-com-skip2-go-qrcode
           go-github-com-twpayne-go-pinentry-v4
           go-github-com-urfave-cli-v3
           go-github-com-xhit-go-str2duration-v2
           go-github-com-zalando-go-keyring
           go-github-com-zeebo-blake3
           go-go-yaml-in-yaml-v3
           go-golang-org-x-crypto
           go-golang-org-x-mod
           go-golang-org-x-net
           go-golang-org-x-oauth2
           go-golang-org-x-sys
           go-golang-org-x-term
           go-golang-org-x-tools

           ;; TODO: Complete packaging.
           ;; go-github-com-gokyle-twofactor
           ;; go-github-com-gopasspw-clipboard
           ;; go-github-com-kbinani-screenshot
           ;; go-github-com-makiuchi-d-gozxing
           ;; go-github-com-martinhoefling-goxkcdpwgen
           #;go-github-com-noborus-ov))
    (home-page "https://www.gopass.pw/")
    (synopsis "Password manager")
    (description
     "Gopass implements the gopass command line tool and Go library.")
    (license license:expat)
    ;; XXX: Don't expose since it's a partial package.
    (properties '((hidden? . #t)))))

(define-public go-github-com-gsterjov-go-libsecret
  (package
    (name "go-github-com-gsterjov-go-libsecret")
    (version "0.0.0-20161001094733-a6f4afe4910c")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gsterjov/go-libsecret")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09zaiadnll83vs22ib89agg7anj0blw5fywvmckxllsgif6ak6v7"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gsterjov/go-libsecret"))
    (propagated-inputs
     (list go-github-com-godbus-dbus))
    (home-page "https://github.com/gsterjov/go-libsecret")
    (synopsis "Manage secrets via the @code{Secret Service} DBus API")
    (description
     "This native Go library manages secrets via the freedesktop.org
@code{Secret Service} DBus interface.")
    (license license:expat)))

;; It's not public for purpose, as it contains a lot of golang modules which
;; may be inherited from the single source, but the package itself does not
;; have to be installed directly or linked to other packages..
(define go-github-com-gxed-hashland
  (package
    (name "go-github-com-gxed-hashland")
    (version "0.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gxed/hashland")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b921dh9i6zw7y8jfzwvrmdbhnwid12a5z1zjawslfq2vvsajwmm"))))
    (build-system go-build-system)
    ;; Source-only package.
    (arguments
     (list
      #:tests? #f
      #:import-path "github.com/gxed/hashland"
      #:phases
      #~(modify-phases %standard-phases (delete 'build))))
    (home-page "https://github.com/gxed/hashland")
    (synopsis "Collection of hash functions")
    (description
     "This package provides a source of Hashland - a collection of hash
functions and functionality to test them.  It aggregates various Golang
libraries.")
    (license license:expat)))

(define-public go-github-com-gxed-hashland-keccakpg
  (package
    (name "go-github-com-gxed-hashland-keccakpg")
    (version "0.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gxed/hashland")
             (commit (go-version->git-ref version
                                          #:subdir "keccakpg"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b921dh9i6zw7y8jfzwvrmdbhnwid12a5z1zjawslfq2vvsajwmm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gxed/hashland/keccakpg"
      #:unpack-path "github.com/gxed/hashland"))
    (home-page "https://github.com/gxed/hashland")
    (synopsis "Implements the Keccak (SHA-3) hash algorithm in Go")
    (description
     "Package @command{keccak} implements the Keccak (SHA-3) hash algorithm.
See http://keccak.noekeon.org.")
    (license license:expat)))

(define-public go-github-com-gxed-hashland-murmur3
  (package
    (name "go-github-com-gxed-hashland-murmur3")
    (version "0.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gxed/hashland")
             (commit (go-version->git-ref version
                                          #:subdir "murmur3"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b921dh9i6zw7y8jfzwvrmdbhnwid12a5z1zjawslfq2vvsajwmm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/gxed/hashland/murmur3"
      #:unpack-path "github.com/gxed/hashland"))
    (home-page "https://github.com/gxed/hashland")
    (synopsis "Golang implementation of MurmurHash3 algorithm")
    (description
     "This package provides a native Go implementation of
@url{https://en.wikipedia.org/wiki/MurmurHash, Austin Appleby's third
MurmurHash} revision (aka MurmurHash3).")
    (license license:bsd-3)))

(define-public go-github-com-hdevalence-ed25519consensus
  (package
    (name "go-github-com-hdevalence-ed25519consensus")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hdevalence/ed25519consensus")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dmkl3hnv0h0r4apvs34jf1cz4wcj34cksiiij4p1z4kqcldwdi9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/hdevalence/ed25519consensus"))
    (propagated-inputs
     (list go-filippo-io-edwards25519))
    (home-page "https://github.com/hdevalence/ed25519consensus")
    (synopsis "Ed25519 signature library for Golang")
    (description
     "This package provides an @url{https://en.wikipedia.org/wiki/EdDSA,
Ed25519} implementation with validation rules intended for consensus-critical
contexts.")
    (license license:bsd-3)))

(define-public go-github-com-hiddeco-sshsig
  (package
    (name "go-github-com-hiddeco-sshsig")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hiddeco/sshsig")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1raq5j1hr693lcj7nrj3wnsyfp30w96apjxyjmlvxb7ihnkhikv1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/hiddeco/sshsig"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/hiddeco/sshsig")
    (synopsis "Messages signing and verification using SSH in Golang")
    (description
     "Package sshsig provides an API to sign and verify messages using SSH
keys.  It is an implementation of the SSH Signature format as described in
@url{https://github.com/openssh/openssh-portable/blob/V_9_3_P1/PROTOCOL.sshsig}.")
    (license license:asl2.0)))

(define-public go-github-com-jcmturner-aescts-v2
  (package
    (name "go-github-com-jcmturner-aescts-v2")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jcmturner/aescts")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yrdiisdhcqfs8jpicc30dfmbqzxhkmbayn902xrgwkndky8w7l1"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/jcmturner/aescts/v2"))
    (propagated-inputs (list go-github-com-stretchr-testify))
    (home-page "https://github.com/jcmturner/aescts")
    (synopsis "Encrypt and decrypt data in Go using AES CipherText Stealing")
    (description "This package provides AES Cipher Block Chaining CipherText
Stealing encryption and decryption methods.")
    (license license:asl2.0)))

(define-public go-github-com-jedisct1-go-hpke-compact
  (package
    (name "go-github-com-jedisct1-go-hpke-compact")
    (version "0.0.0-20241212093903-5caa4621366f")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jedisct1/go-hpke-compact")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05zdmyfynv6i079d7dgavw5njlw8h01wcjq80ykpxa2yhg073p3p"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jedisct1/go-hpke-compact"))
    (propagated-inputs
     (list go-github-com-powerman-check
           go-golang-org-x-crypto))
    (home-page "https://github.com/jedisct1/go-hpke-compact")
    (synopsis "Compact HPKE implemention for Go")
    (description
     "@@code{hpkecompact} is a small implementation of the
@url{https://cfrg.github.io/draft-irtf-cfrg-hpke/draft-irtf-cfrg-hpke.html,
Hybrid Public Key Encryption} (HPKE) draft.")
    (license license:isc)))

(define-public go-github-com-jedisct1-go-minisign
  (package
    (name "go-github-com-jedisct1-go-minisign")
    (version "0.2.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jedisct1/go-minisign")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15wxg55q95kfany1zmzaazm6dzmd9k4jzigmmscwyavdbkb8ng5b"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jedisct1/go-minisign"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/jedisct1/go-minisign")
    (synopsis "Minisign verification library for Golang")
    (description
     "A Golang library to verify Minisign signatures.")
    (license license:expat)))

(define-public go-github-com-jedisct1-xsecretbox
  (package
    (name "go-github-com-jedisct1-xsecretbox")
    (version "0.0.0-20241212092125-3afc4917ac41")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jedisct1/xsecretbox")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0h6l1gpvbwbg5spq3a731snh6sv6698h5d5sy0ydh17fiqanhmjm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jedisct1/xsecretbox"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/jedisct1/xsecretbox")
    (synopsis "Go implementation of crypto_secretbox_xchacha20poly1305")
    (description
     "Go implementation of crypto_secretbox_xchacha20poly1305 algorithm.")
    (license license:expat)))

(define-public go-github-com-jphastings-jwker
  (package
    (name "go-github-com-jphastings-jwker")
    (version "0.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jphastings/jwker")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0af2xpgin2b76bx48wmsph0z8rr59qm6q9r4m2w2aj9kqdp4ydcm"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jphastings/jwker"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://github.com/jphastings/jwker")
    (synopsis "PEM -> JWK conversion tool")
    (description
     "This package implements a functionality to convert keys between the
@acronym{PEM, Privacy-Enhanced Mail} and @acronym{JWK, JSON Web Key} file
formats.")
    (license license:expat)))

(define-public go-github-com-jsimonetti-pwscheme
  (package
    (name "go-github-com-jsimonetti-pwscheme")
    (version "0.0.0-20220922140336-67a4d090f150")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jsimonetti/pwscheme")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0p28ipf4xmjn585mp9qmqkisk6w4967yci9iapb29jrpzjhywr6l"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/jsimonetti/pwscheme"))
    (home-page "https://github.com/jsimonetti/pwscheme")
    (synopsis "Golang packages defining different password schemes")
    (description
     "This package defines password schemes.

Supported schemes:
@itemize
@item {SSHA} Salted SHA1
@item {SSHA256} Salted SHA256
@item {SSHA512} Salted SHA512
@item {MD5-CRYPT} Crypt with MD5
@end itemize")
    (license license:expat)))

(define-public go-github-com-jzelinskie-whirlpool
  (package
    (name "go-github-com-jzelinskie-whirlpool")
    (version "0.0.0-20201016144138-0675e54bb004")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/jzelinskie/whirlpool")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w74h9dz8pkwal3aqymymsq2zgl7d16dw1kxa7dfkad167g3s1mz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/jzelinskie/whirlpool"))
    (home-page "https://github.com/jzelinskie/whirlpool")
    (synopsis "Cryptographic hashing library")
    (description
     "Package whirlpool implements the ISO/IEC 10118-3:2004 whirlpool
cryptographic hash as specified in
@url{http://www.larc.usp.br/~pbarreto/WhirlpoolPage.html}.")
    (license license:bsd-3)))

(define-public go-github-com-kalafut-imohash
  (package
    (name "go-github-com-kalafut-imohash")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kalafut/imohash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dzzqjzjg8d6lkic231kcl8bgd3cz1fykw48n5czw845a6fbz1cs"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/kalafut/imohash"))
    (propagated-inputs (list go-github-com-twmb-murmur3))
    (home-page "https://github.com/kalafut/imohash")
    (synopsis "Fast hashing for large files")
    (description
     "Package imohash implements a fast, constant-time hash for files.  It is
 based atop murmurhash3 and uses file size and sample data to construct the
hash.")
    (license license:expat)))

(define-public go-github-com-klauspost-crc32
  (package
    (name "go-github-com-klauspost-crc32")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/klauspost/crc32")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a3dc0aj9qd12ynhpy1hccjij306h0dc5y1fz90kamsv68qbzi26"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/klauspost/crc32"))
    (propagated-inputs
     (list go-golang-org-x-sys))
    (home-page "https://github.com/klauspost/crc32")
    (synopsis "CRC32 hash with x64 optimizations")
    (description
     "This package is a drop-in replacement for the standard library
@code{hash/crc32} package, that features AVX 512 optimizations on x64
platforms, for a 2x speedup for IEEE CRC32 checksums.  See
@url{https://en.wikipedia.org/wiki/Cyclic_redundancy_check, Cyclic redundancy
check} for information.")
    (license license:bsd-3)))

(define-public go-github-com-lestrrat-go-dsig
  (package
    (name "go-github-com-lestrrat-go-dsig")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lestrrat-go/dsig")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s709l1irsvzm7wr2fkqhl070hrvnrnb6vhwvvfkmvssf7gcsr9q"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/lestrrat-go/dsig"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://github.com/lestrrat-go/dsig")
    (synopsis "Low-level Digital Signature Tools for Go")
    (description
     "Package dsig provides digital signature operations for Go.  It contains
low-level signature generation and verification tools that can be used by
other signing libraries.")
    (license license:expat)))

(define-public go-github-com-lestrrat-go-dsig-secp256k1
  (package
    (name "go-github-com-lestrrat-go-dsig-secp256k1")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lestrrat-go/dsig-secp256k1")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06i52iwvabr2sl2nfl2574cqynj55wmj93zichjiv3q7c2n659wh"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/lestrrat-go/dsig-secp256k1"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-decred-dcrd-dcrec-secp256k1-v4
           go-github-com-lestrrat-go-dsig))
    (home-page "https://github.com/lestrrat-go/dsig-secp256k1")
    (synopsis "Implementation secp256k1 for Go")
    (description
     "This package implements @code{secp256k1} refers to the parameters of the
ECDSA curve used in Bitcoin.")
    (license license:expat)))

(define-public go-github-com-letsencrypt-pkcs11key-v4
  (package
    (name "go-github-com-letsencrypt-pkcs11key-v4")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/letsencrypt/pkcs11key")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ynmw2zhsr1m880clc2hgmc53cx6b69wdcjddw9pz0sysddnpb81"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ;they require local cert setup, see test.sh.
      #:import-path "github.com/letsencrypt/pkcs11key/v4"))
    (propagated-inputs
     (list go-github-com-miekg-pkcs11))
    (home-page "https://github.com/letsencrypt/pkcs11key")
    (synopsis "Interface to PKCS#11 devices for Golang")
    (description
     "This package implements @code{crypto.Signer} for PKCS #11 private keys.")
    (license license:bsd-2)))

(define-public go-github-com-libp2p-go-libp2p-crypto
  (let ((commit "7240b40a3ddc47c4d17c15baabcbe45e5219171b")
        (revision "0"))
    (package
      (name "go-github-com-libp2p-go-libp2p-crypto")
      (version (git-version "2.0.1" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/libp2p/go-libp2p-crypto")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0qwpy57qv5143l9dlfwfvpqsxdd2i4zwnawx1w4pmgxxim3nw1wb"))))
      (build-system go-build-system)
      (arguments
       '(#:import-path "github.com/libp2p/go-libp2p-crypto"))
      (native-inputs
       (list go-github-com-btcsuite-btcd-btcec
             go-github-com-gogo-protobuf
             go-github-com-minio-sha256-simd
             go-golang-org-x-crypto))
      (home-page
       "https://github.com/libp2p/go-libp2p-crypto")
      (synopsis "Various cryptographic utilities used by IPFS")
      (description "Various cryptographic utilities used by IPFS")
      (license license:expat))))

(define-public go-github-com-libp2p-go-libp2p-peer
  (let ((commit "993d742bc29dcf4894b7730ba610fd78900be76c")
        (revision "0"))
    (package
      (name "go-github-com-libp2p-go-libp2p-peer")
      (version (git-version "2.3.8" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/libp2p/go-libp2p-peer")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1h96qjdi0i1wbr0jliap2903mycphas3ny0zdrm77yca9plcnphh"))))
      (build-system go-build-system)
      (arguments
       '(#:import-path "github.com/libp2p/go-libp2p-peer"))
      (propagated-inputs
       (list go-github-com-btcsuite-btcd-btcec
             go-github-com-gogo-protobuf
             go-github-com-libp2p-go-libp2p-crypto
             go-github-com-multiformats-go-multihash))
      (home-page "https://github.com/libp2p/go-libp2p-peer")
      (synopsis "PKI based identities for use in go-libp2p")
      (description "PKI based identities for use in @command{go-libp2p}.")
      (license license:expat))))

(define-public go-github-com-loft-sh-ssh
  (package
    (name "go-github-com-loft-sh-ssh")
    (version "0.0.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/loft-sh/ssh")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bbc536knxipjkd6b9cfld94qy5n9pw3pc8bdjvmsiapa5356417"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/loft-sh/ssh"
      #:test-flags
      #~(list "-skip" (string-join
                       (list "TestLocalUnixForwardingRespectsCallback"
                             "TestLocalUnixForwardingWorks"
                             "TestReverseUnixForwardingWorks")
                       "|"))))
    (propagated-inputs
     (list go-github-com-anmitsu-go-shlex
           go-golang-org-x-crypto))
    (home-page "https://github.com/loft-sh/ssh")
    (synopsis "SSH servers in Golang")
    (description
     "Package ssh wraps the @code{crypto/ssh} package with a higher-level API
for building SSH servers.  The goal of the API was to make it as simple as
using net/http, so the API is very similar.  It's alternative fork of
@url{https://github.com/gliderlabs/ssh}.")
    (license license:bsd-3)))

(define-public go-github-com-marten-seemann-chacha20
  (package
    (name "go-github-com-marten-seemann-chacha20")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/marten-seemann/chacha20")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x1j4cvbap45zk962qkjalc1h3axhzzdy9cdzhcjmprmm1ql4gjm"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/marten-seemann/chacha20"))
    (home-page "https://github.com/marten-seemann/chacha20")
    (synopsis "ChaCha20 in Go")
    (description "This package is an external copy of the Go standard
library's internal ChaCha20 package.")
    (license license:bsd-3)))

(define-public go-github-com-marten-seemann-qtls
  (package
    (name "go-github-com-marten-seemann-qtls")
    (version "0.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/marten-seemann/qtls")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dz60y98nm7l70hamq0v2vrs2dspyr5yqhnrds2dfh7hchxvq76j"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/marten-seemann/qtls"
       ;; The test suite requires networking.
       #:tests? #f))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/marten-seemann/qtls")
    (synopsis "TLS 1.3 with QUIC in Go")
    (description "This package provides @code{qtls}, a QUIC-capable variant of
the Go standard library's TLS 1.3 implementation.")
    (license license:bsd-3)))

(define-public go-github-com-melbahja-goph
  (package
    (name "go-github-com-melbahja-goph")
    (version "1.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/melbahja/goph")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ncvs9pbjg7m8yp3h8wbhxvzvks1g06a5qcjrkw2k515m2yqhg8k"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/melbahja/goph"))
    (propagated-inputs
     (list go-github-com-pkg-errors
           go-github-com-pkg-sftp
           go-golang-org-x-crypto))
    (home-page "https://github.com/melbahja/goph")
    (synopsis "Native Golang SSH client")
    (description
     "This package provide pure Go implementation of SSH client.")
    (license license:expat)))

(define-public go-github-com-miekg-pkcs11
  (package
    (name "go-github-com-miekg-pkcs11")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/miekg/pkcs11")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1w403kmqxf8w25aap4901nrm7wj0wf95lrwwv1nvdjnwi8jjgapz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/miekg/pkcs11"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "SOFTHSM_LIB" (format #f "~a/lib/softhsm/libsofthsm2.so"
                                            #$(this-package-native-input "softhsm"))))))))
    (native-inputs
     (list softhsm))
    (home-page "https://github.com/miekg/pkcs11")
    (synopsis "PKCS #11 wrapper for Golang")
    (description
     "This package provides an implementation of the
@url{https://en.wikipedia.org/wiki/PKCS_11, PKCS#11} API.  It wraps the
library closely, but uses Go idiom where it makes sense.  It has been tested
with SoftHSM.")
    (license license:bsd-3)))

(define-public go-github-com-minio-blake2b-simd
  (let ((commit "3f5f724cb5b182a5c278d6d3d55b40e7f8c2efb4")
        (revision "0"))
    (package
      (name "go-github-com-minio-blake2b-simd")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/minio/blake2b-simd")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0b6jbnj62c0gmmfd4zdmh8xbg01p80f13yygir9xprqkzk6fikmd"))))
      (build-system go-build-system)
      (arguments
       '(#:import-path "github.com/minio/blake2b-simd"))
      (home-page "https://github.com/minio/blake2b-simd")
      (synopsis "Fast hashing in pure Go of BLAKE2b with SIMD instructions")
      (description "This package was initially based on the pure go BLAKE2b
implementation of Dmitry Chestnykh and merged with the (cgo dependent) AVX
optimized BLAKE2 implementation (which in turn is based on the official
implementation.  It does so by using Go's Assembler for amd64 architectures
with a golang only fallback for other architectures.

In addition to AVX there is also support for AVX2 as well as SSE.  Best
performance is obtained with AVX2 which gives roughly a 4X performance
increase approaching hashing speeds of 1GB/sec on a single core.")
      (license license:asl2.0))))

(define-public go-github-com-minio-crc64nvme
  (package
    (name "go-github-com-minio-crc64nvme")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/minio/crc64nvme")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jimqp3r658rmsvbgvvyiswkfl661aigh9vff4m4814g0pz64ma5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/minio/crc64nvme"
      #:test-flags
      ;; Upstream applies "-short" option for ARM architecture, and the build
      ;; often fails in Guix CI without it on aartch64-linux.
      #~(list #$@(if (target-aarch64?) '("-short") '()))))
    (propagated-inputs
     (list go-github-com-klauspost-cpuid-v2))
    (home-page "https://github.com/minio/crc64nvme")
    (synopsis "CRC64 checksums using carryless-multiplication")
    (description
     "This package calculates CRC64 checksums using carryless-multiplication
accelerated with SIMD instructions for both ARM and x86.  The code is based on
the @url{https://github.com/awesomized/crc64fast-nvme.git, crc64fast-nvme}
package in Rust.")
    (license license:asl2.0)))

(define-public go-github-com-minio-highwayhash
  (package
    (name "go-github-com-minio-highwayhash")
    (version "1.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/minio/highwayhash")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ypa82c75ksgl7apmkyng6jl1j8y27q6mhgaa3hslqkbz2nn4vhr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/minio/highwayhash"))
    (propagated-inputs
     (list go-golang-org-x-sys))
    (home-page "https://github.com/minio/highwayhash")
    (synopsis "HighwayHash library for Go")
    (description
     "This package implements the pseudo-random-function (PRF) HighwayHash.
HighwayHash is a fast hash function designed to defend hash-flooding attacks
or to authenticate short-lived messages.")
    (license license:asl2.0)))

(define-public go-github-com-minio-md5-simd
  (package
    (name "go-github-com-minio-md5-simd")
    (version "1.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/minio/md5-simd")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qj8ipifbdg3ppilyqj8zy68f72rmqy8flli1vch3fibrbw8vpd0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/minio/md5-simd"))
    (propagated-inputs
     (list go-github-com-klauspost-cpuid-v2))
    (home-page "https://github.com/minio/md5-simd")
    (synopsis "Accelerate MD5 computations in pure Golang")
    (description
     "This is a SIMD accelerated MD5 package, allowing up to either 8 (AVX2)
or 16 (AVX512) independent MD5 sums to be calculated on a single CPU core.

@code{md5-simd} integrates a similar mechanism as described in
@code{minio/sha256-simd} for making it easy for clients to take advantages of
the parallel nature of the MD5 calculation.  This will result in reduced
overall CPU load.")
    (license license:asl2.0)))

(define-public go-github-com-minio-sha256-simd
  (package
    (name "go-github-com-minio-sha256-simd")
    (version "0.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/minio/sha256-simd")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1j0iqsckm97g4l79vd4mc7apbmkdar23jpzqpnpdhwpfd834j8lp"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/minio/sha256-simd"))
    (home-page "https://github.com/minio/sha256-simd")
    (synopsis "Accelerate SHA256 computations in pure Go")
    (description "Accelerate SHA256 computations in pure Go using AVX512 and
AVX2 for Intel and ARM64 for ARM.  On AVX512 it provides an up to 8x
improvement (over 3 GB/s per core) in comparison to AVX2.

This package is designed as a replacement for @command{crypto/sha256}.  For
Intel CPUs it has two flavors for AVX512 and AVX2 (AVX/SSE are also
supported).  For ARM CPUs with the Cryptography Extensions, advantage is taken
of the SHA2 instructions resulting in a massive performance improvement.

This package uses Golang assembly.  The AVX512 version is based on the Intel's
\"multi-buffer crypto library for IPSec\" whereas the other Intel
implementations are described in \"Fast SHA-256 Implementations on Intel
Architecture Processors\" by J. Guilford et al.")
    (license license:asl2.0)))

;; XXX: Deprecated in upstream: This repository has been archived by the owner
;; on Jul 22, 2024. It is now read-only.
;; Consider to remove when nothing is depend on it.
(define-public go-github-com-mitchellh-hashstructure-v2
  (package
    (name "go-github-com-mitchellh-hashstructure-v2")
    (version "2.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mitchellh/hashstructure")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yyr1igvyv7dzjxs9hbwk7qhshwxys0hq59sy2g2a46hjgi311iv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/mitchellh/hashstructure/v2"))
    (home-page "https://github.com/mitchellh/hashstructure")
    (synopsis "Unique hash value for arbitrary values in Go")
    (description
     "This package is a Go library for creating a unique hash value for
arbitrary values in Go. This can be used to key values in a hash (for use in a
map, set, etc.) that are complex.  The most common use case is comparing two
values without sending data across the network, caching values
locally (de-dup), and so on.")
    (license license:expat)))

(define-public go-github-com-mr-tron-base58
  (package
    (name "go-github-com-mr-tron-base58")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mr-tron/base58")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ngxfpaa26p53lciz9vf2gn21l77kz8pcm2asxbv0l87g6xwqp7h"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/mr-tron/base58"))
    (home-page "https://github.com/mr-tron/base58")
    (synopsis "Fast implementation of base58 encoding on Golang")
    (description
     "Fast implementation of base58 encoding on Golang.  A trivial
@command{big.Int} encoding benchmark results in 6 times faster encoding and 8
times faster decoding.")
    (license license:expat)))

(define-public go-github-com-multiformats-go-multihash
  (package
    (name "go-github-com-multiformats-go-multihash")
    (version "0.2.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/multiformats/go-multihash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ydh94083888xl2r4d1grzgqf3c818mkmdpj008jkh6h7m56wc4w"))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/multiformats/go-multihash"
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'copy-multibase-specs
                 (lambda* (#:key import-path #:allow-other-keys)
                   (copy-recursively
                    (string-append #$(this-package-native-input
                                      "specification-multihash")
                                   "/share/multihash/")
                    (string-append "src/" import-path "/spec/multihash/"))
                   (copy-recursively
                    (string-append #$(this-package-native-input
                                      "specification-multicodec")
                                   "/share/multicodec/")
                    (string-append "src/" import-path "/spec/multicodec/")))))))
    (native-inputs
     (list specification-multihash
           specification-multicodec))
    (propagated-inputs
     (list go-github-com-minio-sha256-simd
           go-github-com-mr-tron-base58
           go-github-com-multiformats-go-varint
           go-github-com-spaolacci-murmur3
           go-golang-org-x-crypto
           go-lukechampine-com-blake3))
    (home-page "https://github.com/multiformats/go-multihash")
    (synopsis "Multihash implementation in Go")
    (description "Multihash implementation in Go.")
    (license license:expat)))

(define-public go-github-com-nats-io-jwt-v2
  (package
    (name "go-github-com-nats-io-jwt-v2")
    (version "2.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/nats-io/jwt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1258y5p8nyf4p285j2rq8v54l52z6ahklx9fk93fa1mf20nm1v2y"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/nats-io/jwt/v2"
      #:unpack-path "github.com/nats-io/jwt"
      #:test-flags
      #~(list "-vet=off")))  ;Go@1.24 forces vet, but tests are not ready yet.
    (propagated-inputs (list go-github-com-nats-io-nkeys))
    (home-page "https://github.com/nats-io/jwt")
    (synopsis "Go library signing JWT tokens with NKeys for the NATS ecosystem")
    (description
     "This library is a JWT implementation that uses nkeys to digitally sign
JWT tokens.  Nkeys use Ed25519 to provide authentication of JWT claims.")
    (license license:asl2.0)))

(define-public go-github-com-nats-io-nkeys
  (package
    (name "go-github-com-nats-io-nkeys")
    (version "0.4.15")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/nats-io/nkeys")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qhi2ai5g2vy8mwrdlcsrpbc2giq4b4xw58vbnm4jw6ypmy4ymc6"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/nats-io/nkeys"))
    (propagated-inputs (list go-golang-org-x-crypto))
    (home-page "https://github.com/nats-io/nkeys")
    (synopsis "Go library implementing public-key system for NATS ecosystem")
    (description
     "This package is an Ed25519 based public-key signature system that
simplifies keys and seeds and performs signing and verification.")
    (license license:asl2.0)))

(define-public go-github-com-oneofone-xxhash
  (package
    (name "go-github-com-oneofone-xxhash")
    (version "1.2.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/OneOfOne/xxhash")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f98qk83l2fhpclvrgyxsa9b8m4pipf11fah85bnjl01wy4lvybw"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/OneOfOne/xxhash"
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-benchmarks
            (lambda* (#:key import-path #:allow-other-keys)
              (delete-file-recursively
               (string-append "src/" import-path "/benchmarks")))))))
    (home-page "https://github.com/OneOfOne/xxhash")
    (synopsis "Go implementation of xxHash")
    (description
     "This is a native Go implementation of the
@url{https://github.com/Cyan4973/xxHash, xxHash} algorithm, an extremely fast
non-cryptographic hash algorithm, working at speeds close to RAM limits.")
    (license license:asl2.0)))

(define-public go-github-com-operatorfoundation-ed25519
  (let ((commit "b22b4bd3ddef042eec45f3ee135cd40281fde2b4")
        (revision "0"))
    (package
      (name "go-github-com-operatorfoundation-ed25519")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/OperatorFoundation/ed25519")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0xrzqrjlghkgd1cy5rj4khryn4f59vas2vzrxc6d8jpj5ijf3xkv"))))
      (build-system go-build-system)
      (arguments
       `(#:import-path "github.com/OperatorFoundation/ed25519"
         #:phases
         (modify-phases %standard-phases
           (add-before 'install 'remove-test-data
             (lambda* (#:key import-path #:allow-other-keys)
               (delete-file-recursively
                (string-append "src/" import-path "/testdata"))
               #t)))))
      (native-inputs
       (list go-golang-org-x-crypto))
      (home-page "https://github.com/OperatorFoundation/ed25519")
      (synopsis "Ed25519 for go")
      (description "Package ed25519 implements the Ed25519 signature
algorithm.")
      (license license:bsd-3))))

;; XXX: Deprecated in upstream: This repository has been archived by the owner
;; on May 1, 2024. It is now read-only.
;; Consider to remove when nothing is depend on it.
(define-public go-github-com-operatorfoundation-obfs4
  (package
    (name "go-github-com-operatorfoundation-obfs4")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://github.com/OperatorFoundation/obfs4")
         (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s730xagdxs66wfh65hb5v9a5h01q5ncic3pyij0a043scagizgr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/OperatorFoundation/obfs4"
      #:test-subdirs #~(list "common/..."
                             "proxy_dialers/..."
                             "transports/obfs4/...")))
    (propagated-inputs
     (list go-github-com-dchest-siphash
           go-github-com-operatorfoundation-ed25519
           go-github-com-willscott-goturn
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-torproject-org-pluggable-transports-goptlib))
    (home-page "https://github.com/OperatorFoundation/obfs4")
    (synopsis "Network obfourscator to scramble network traffic")
    (description
     "Obfs4 is a look-like nothing obfuscation protocol that incorporates
ideas and concepts from Philipp Winter's ScrambleSuit protocol.

The notable differences between ScrambleSuit and obfs4 are:
@itemize
@item The handshake always does a full key exchange (no such thing as a Session
Ticket Handshake).
@item The handshake uses the Tor Project's ntor handshake with public keys
obfuscated via the Elligator 2 mapping.
@item The link layer encryption uses NaCl secret boxes (Poly1305/XSalsa20).
@end itemize")
    (license license:bsd-2)))

(define-public go-github-com-operatorfoundation-shapeshifter-ipc
  (package
    (name "go-github-com-operatorfoundation-shapeshifter-ipc")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/OperatorFoundation/shapeshifter-ipc")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1q1fcnllg462nfca16s5mr0n2jh92x3hj946qnaqc682phjz04lg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:tests? #f ; all tests fail with error: undefined: Args.
      #:import-path "github.com/OperatorFoundation/shapeshifter-ipc"))
    (home-page "https://github.com/OperatorFoundation/shapeshifter-ipc")
    (synopsis "Go implementation of the Pluggable Transports IPC protocol")
    (description
     "Shapeshifter-IPC is a library for Go implementing the IPC
protocol from the Pluggable Transports 2.0 specification.")
    (license license:expat)))

(define-public go-github-com-operatorfoundation-shapeshifter-ipc-v3
  (package
    (inherit go-github-com-operatorfoundation-shapeshifter-ipc)
    (name "go-github-com-operatorfoundation-shapeshifter-ipc-v3")
    (version "3.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/OperatorFoundation/shapeshifter-ipc")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dvvls7v40krq26nzn2f1q55628i3zff4by1ib2wad9pyhb88rg0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:tests? #f ; all tests fail with error: undefined: Args.
      #:import-path "github.com/OperatorFoundation/shapeshifter-ipc/v3"
      #:unpack-path "github.com/OperatorFoundation/shapeshifter-ipc"))))

(define-public go-github-com-operatorfoundation-shapeshifter-transports
  (package
    (name "go-github-com-operatorfoundation-shapeshifter-transports")
    (version "3.0.12")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://github.com/OperatorFoundation/shapeshifter-transports")
         (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f1hzhk3q2fgqdg14zlg3z0s0ib1y9xwj89qnjk95b37zbgqjgsb"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; When parallel, tests fail with error: Failed to start listener:listen
      ;; tcp 127.0.0.1:1235: bind: address already in use.
      #:parallel-tests? #f
      #:skip-build? #t
      #:import-path "github.com/OperatorFoundation/shapeshifter-transports"
      #:test-flags
      #~(list "-skip" (string-join
                  (list
                   ;; Tests fail in "Optimizer" module.
                   "TestObfs4Transport_Dial"
                   "TestOptimizerObfs4Transport_Dial"
                   "TestOptimizerTransportFirstDial"
                   "TestOptimizerTransportRandomDial"
                   "TestOptimizerTransportRotateDial"
                   "TestOptimizerTransportTrackDial"
                   "TestOptimizerTransportMinimizeDialDurationDial"
                   ;; Tests fail in "Replicant" module.
                   "TestMarshalConfigs"
                   "TestMarshalConfigs"
                   "TestMarshalSilverRandomEnumeratedConfigs"
                   "TestFactoryMonotoneRandomEnumerated"
                   ;; Tests fail in "meeklite" module.
                   "TestMeeklite"
                   "TestFactoryMeeklite"
                   ;; Test fails in "meekserver/v2" module.
                   "TestMeekServerListen2"
                   ;; Test fails in "obfs4" module.
                   "TestObfs4"
                   "TestObfs4Factory"
                  ;; Tests fail in "shadow" module.
                  "TestShadow"
                  "TestShadowTransport")
                  "|"))
      #:test-subdirs
      #~(list
         ;; All tests fail with error: invalid memory address or nil pointer
         ;; dereference.
         ;; "transports/Dust/..."
         "transports/Optimizer/..."
         "transports/Replicant/..."
         "transports/meeklite/..."
         ;; All tests fail with error:  misplaced +build comment.
         ;; "transports/meekserver/v3/..."
         "transports/meekserver/v2/..."
         "transports/obfs2/..."
         "transports/obfs4/..."
         "transports/shadow/...")))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-aead-chacha20
           go-github-com-blanu-dust
           go-github-com-deckarep-golang-set
           go-github-com-kataras-golog
           go-github-com-mufti1-interconv
           go-github-com-opentracing-opentracing-go
           go-github-com-operatorfoundation-monolith-go-1.0.4
           go-github-com-operatorfoundation-obfs4
           go-github-com-operatorfoundation-shapeshifter-ipc
           go-github-com-shadowsocks-go-shadowsocks2
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-torproject-org-pluggable-transports-goptlib))
    (home-page "https://github.com/OperatorFoundation/shapeshifter-transports")
    (synopsis "Go implementation of Pluggable Transports")
    (description "Shapeshifter-Transports is a set of Pluggable Transports
implementing the Go API from the Pluggable Transports 2.0 specification.
Each transport implements a different method of shapeshifting network traffic.
The goal is for application traffic to be sent over the network in a shapeshifted
form that bypasses network filtering, allowing the application to work on
networks where it would otherwise be blocked or heavily throttled.")
    (license license:expat)))

(define-public go-github-com-pion-randutil
  (package
    (name "go-github-com-pion-randutil")
    (version "v0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pion/randutil")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "098isjyvyb8jhrrr57xi45g5m35vb1l92dm5wcy7g2q9x55lvxg5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/pion/randutil"))
    (home-page "https://github.com/pion/randutil")
    (synopsis "Helper library for cryptographic and mathematical randoms")
    (description
     "This package provides primitives for generating random values.")
    (license license:expat)))

(define-public go-github-com-pjbgf-sha1cd
  (package
    (name "go-github-com-pjbgf-sha1cd")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pjbgf/sha1cd")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g07kp07kvbsmpdrrv0r805vw4rr1mp77vx06m31nxvnp1s42zwi"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/pjbgf/sha1cd"))
    (home-page "https://github.com/pjbgf/sha1cd")
    (synopsis "sha1cd")
    (description
     "Package sha1cd implements collision detection based on the whitepaper
Counter-cryptanalysis from Marc Stevens.  The original ubc implementation was
done by Marc Stevens and Dan Shumow, and can be found at:
@@url{https://github.com/cr-marcstevens/sha1collisiondetection,https://github.com/cr-marcstevens/sha1collisiondetection}.")
    (license license:asl2.0)))

(define-public go-github-com-pkg-sftp
  (package
    (name "go-github-com-pkg-sftp")
    (version "1.13.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pkg/sftp")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hhnsl327acwlmvp8wk4x1ml2mi6gdrdwm1dh9666n2cj9d8yj24"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/pkg/sftp"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-golang-org-x-crypto
           go-github-com-kr-fs))
    (home-page "https://github.com/pkg/sftp")
    (synopsis "SFTP implementation for Go")
    (description
     "This package provides an @acronym{SFTP, SSH File Transfer Protocol}
implementation, as described in
@url{https://filezilla-project.org/specs/draft-ietf-secsh-filexfer-02.txt},
for Go.")
    (license license:bsd-2)))

(define-public go-github-com-proglottis-gpgme
  (package
    (name "go-github-com-proglottis-gpgme")
    (version "0.1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/proglottis/gpgme")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bjnwiakwvkp013q032xzyhm56hxgydjwy61dl3f34flsj7f6z7w"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/proglottis/gpgme"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; Tests require gpg-connect-agent and GPG v1.x
                       (list "TestContext_Encrypt"
                             "TestContext_Decrypt"
                             "TestContext_DecryptVerify"
                             "TestContext_Sign")
                       "|"))))
    ;; XXX: Any inputs should be propagated for Go libraries, it's a current
    ;; limitation of go-build-system, see alternative proposal:
    ;; <https://codeberg.org/guix/guix/pulls/88>.
    (propagated-inputs
     (list gpgme
           pkg-config))
    (home-page "https://github.com/proglottis/gpgme")
    (synopsis "Go bindings for GPGME")
    (description
     "This package provides Go bindings for GPGME, the GnuPG Made Easy
library.  It allows Go programs to use GPG for encryption, decryption,
signing, and verification operations.")
    (license license:bsd-3)))

(define-public go-github-com-protonmail-bcrypt
  (package
    (name "go-github-com-protonmail-bcrypt")
    (version "0.0.0-20211005172633-e235017c1baf")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ProtonMail/bcrypt")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0znxsia69c2p4vgj9qckqq3p06rg2b5qzdm7p7svs3x46bp28s3s"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/ProtonMail/bcrypt"))
    (home-page "https://github.com/ProtonMail/bcrypt")
    (synopsis "Bcrypt hash algorithm in Golang")
    (description
     "This package provides a Golang implementation of the bcrypt hash
algorithm.  It is a fork of github.com/jameskeane/bcrypt.")
    (license license:bsd-3)))

(define-public go-github-com-protonmail-go-crypto
  (package
    ;; XXX: 1.3.0 was released in 2025 which is no longer compatible with
    ;; current golang.org/x/crypto; master branch provides comparability but
    ;; it's not tagged yet, switch back to tag when released.
    ;; See: <https://github.com/ProtonMail/go-crypto/issues/180>.
    (name "go-github-com-protonmail-go-crypto")
    (properties '((commit . "a8cc4f09f6cb247ab2180b45029ddaa736674f87")
                  (revision . "0")))
    (version (git-version "1.3.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ProtonMail/go-crypto")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19g0vhg83yaa81l0qhlq4pbkid7nv57p7s5kbmysbaf60jmv7887"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/ProtonMail/go-crypto"
      #:test-flags
      #~(list "-short"                               ;tests may timeout in CI
              #$@(if (target-riscv64?)
                    ;; This test times out on riscv64-linux.
                    '(list "-skip" "TestEndToEnd")
                    '()))))
    (propagated-inputs
     (list go-github-com-cloudflare-circl
           go-golang-org-x-crypto))
    (home-page "https://github.com/ProtonMail/go-crypto")
    (synopsis "Fork of x/crypto with up-to-date OpenPGP implementation")
    (description
     "This package provides cryptography for Go.  This version of the package
is a fork that adds a more up-to-date OpenPGP implementation.  It is
completely backwards compatible with @code{golang.org/x/crypto}, the official
package.")
    (license license:bsd-3)))

(define-public go-github-com-refraction-networking-utls
  (package
    (name "go-github-com-refraction-networking-utls")
    (version "1.8.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/refraction-networking/utls")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03kgwxdm2lg28fn2w5q7ql2szsiwj2xjdf477h1g3a4a9y9j6zk0"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/refraction-networking/utls"
      #:test-flags
      #~(list "-skip" "TestVerifyHostname")))
    (propagated-inputs
     (list go-github-com-andybalholm-brotli
           go-github-com-cloudflare-circl
           go-github-com-gaukas-godicttls
           go-github-com-klauspost-compress
           go-github-com-quic-go-quic-go
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-golang-org-x-sys))
    (home-page "https://github.com/refraction-networking/utls")
    (synopsis "Fork of the Go standard TLS library")
    (description
     "uTLS is a fork of @code{crypto/tls}, which provides
@url{https://www.rfc-editor.org/rfc/rfc9849.html, ClientHello} fingerprinting
resistance, low-level access to handshake, fake session tickets and some other
features.  Handshake is still performed by @code{crypto/tls}, this library
merely changes ClientHello part of it and provides low-level access.")
    (license license:bsd-3)))

(define-public go-github-com-rfjakob-eme
  (package
    (name "go-github-com-rfjakob-eme")
    (version "1.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rfjakob/eme")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yrbhvy0337mf12fp8p4sy8ry8r3w2qfdf8val5hj07p2lri0cqk"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "github.com/rfjakob/eme"))
    (home-page "https://github.com/rfjakob/eme")
    (synopsis "EME for Go")
    (description "EME (ECB-Mix-ECB or, clearer, Encrypt-Mix-Encrypt) is a
wide-block encryption mode developed by Halevi and Rogaway.")
    (license license:expat)))

(define-public go-github-com-riobard-go-bloom
  (let ((commit "cdc8013cb5b3eb0efebec85f0e904efccac42df9")
        (revision "0"))
    (package
      (name "go-github-com-riobard-go-bloom")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/riobard/go-bloom")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "10a8ixh6zw52df2imxrzgxi82zc1j5hqnv5smjp818qwdn1a1rhj"))))
      (build-system go-build-system)
      (arguments
       `(#:import-path "github.com/riobard/go-bloom"))
      (home-page "https://github.com/riobard/go-bloom")
      (synopsis "Bloom filter in Go")
      (description "Go-Bloom implements bloom filter using double hashing.")
      (license license:asl2.0))))

(define-public go-github-com-schollz-pake-v3
  (package
    (name "go-github-com-schollz-pake-v3")
    (version "3.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/schollz/pake")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1y6g5l0c4d8yqpg7pkvlfdj4fycipwcb5fd4lw6qhdsw3y5h89cp"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/schollz/pake/v3"))
    (propagated-inputs
     (list go-filippo-io-edwards25519
           go-github-com-tscholl2-siec))
    (home-page "https://github.com/schollz/pake")
    (synopsis "Strong secret between parties over an insecure channel")
    (description
     "This package implements a functionality for two parties to generate a
 mutual secret key by using a weak key that is known to both
beforehand (e.g. via some other channel of communication).  This is a simple
API for an implementation of @acronym{Password-Authenticated Key Exchange,
PAKE}.  This protocol is derived from
@url{https://crypto.stanford.edu/~dabo/cryptobook/BonehShoup_0_4.pdf, Dan
Boneh and Victor Shoup's cryptography book} (pg 789, PAKE2 protocol).")
    (license license:expat)))

(define-public go-github-com-sean--seed
  (package
    (name "go-github-com-sean--seed")
    (version "0.0.0-20170313163322-e2103e2c3529")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sean-/seed")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0glir8jxi1w7aga2jwdb63pp1h8q4whknili7xixsqzwyy716125"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/sean-/seed"))
    (home-page "https://github.com/sean-/seed")
    (synopsis "Seed random number generator")
    (description
     "Boiler-plate to securely @url{https://en.wikipedia.org/wiki/Random_seed,
seed} Go's random number generator (if possible).")
    (license license:expat)))

(define-public go-github-com-secure-systems-lab-go-securesystemslib
  (package
    (name "go-github-com-secure-systems-lab-go-securesystemslib")
    (version "0.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/secure-systems-lab/go-securesystemslib")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x5ln3k4lvh5vpva7j9i9ncxyhxflb4ml41d9q6xipnvv5cbr3i9"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/secure-systems-lab/go-securesystemslib"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-codahale-rfc6979
           go-golang-org-x-crypto))
    (home-page "https://github.com/secure-systems-lab/go-securesystemslib")
    (synopsis "Common cryptographic routines for secure systems")
    (description
     "This package provides a Go implementation of common cryptographic
routines used in secure systems.  It includes support for various signature
schemes and key management utilities.")
    (license license:expat)))

(define-public go-github-com-serialx-hashring
  (package
    (name "go-github-com-serialx-hashring")
    (version "0.0.0-20200727003509-22c0c7ab6b1b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/serialx/hashring")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dbqc69z6hjqvvbbls97cizb3rixil67jq37fnjw2pkf0zhs9i4q"))))
    (build-system go-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-vet=off")    ;Go@1.24 forces vet, but tests are not ready yet.
      #:import-path "github.com/serialx/hashring"))
    (native-inputs
     (list go-github-com-stretchr-testify))
    (home-page "https://github.com/serialx/hashring")
    (synopsis "Consistent hashing for Golang")
    (description
     "This package implements consistent hashing that can be used when the
 number of server nodes increase or decrease (like in memcached).  The hashing
ring is built using the same algorithm as libketama.")
    (license license:expat)))

(define-public go-github-com-shadowsocks-go-shadowsocks2
  (package
    (name "go-github-com-shadowsocks-go-shadowsocks2")
    (version "0.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/shadowsocks/go-shadowsocks2")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0n24h5ffgc3735y0mmp6dbhxdfm9fk13i26fqxxw7i75qnmvjvyg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/shadowsocks/go-shadowsocks2"))
    (propagated-inputs
     (list go-github-com-riobard-go-bloom
           go-golang-org-x-crypto))
    (home-page "https://github.com/shadowsocks/go-shadowsocks2")
    (synopsis "Shadowsocks tunnel proxy")
    (description "Go-ShadowSocks is a Go implementation of the Shadowsocks
tunnel proxy protocol.")
    (license license:asl2.0)))

(define-public go-github-com-shogo82148-go-shuffle
  (package
    (name "go-github-com-shogo82148-go-shuffle")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/shogo82148/go-shuffle")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0z5n5jp57b68pq70wkrmw9z3vibjnq7b7f6i62pjhh1a83kknfg1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/shogo82148/go-shuffle"))
    (home-page "https://github.com/shogo82148/go-shuffle")
    (synopsis "Shuffling slices and user-defined collections")
    (description
     "Package shuffle provides primitives for shuffling slices and
user-defined collections.")
    (license license:expat)))

(define-public go-github-com-shopify-ejson
  (package
    (name "go-github-com-shopify-ejson")
    (version "1.5.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Shopify/ejson")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04rwm109sha6pla99zbmp1d7808w55iw2kyd6qbqsr6dm02mxxdk"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/Shopify/ejson"
      #:test-flags
      #~(list "-vet=off")))
    (native-inputs
     (list go-github-com-urfave-cli))
    (propagated-inputs
     (list go-github-com-dustin-gojson
           go-github-com-smartystreets-goconvey
           go-golang-org-x-crypto))
    (home-page "https://github.com/Shopify/ejson")
    (synopsis "Library to manage encrypted secrets using asymmetric encryption")
    (description
     "@command{ejson} is a utility (CLI and Go library) for managing a
collection of secrets in source control.

The secrets are encrypted using
@url{http://en.wikipedia.org/wiki/Public-key_cryptography, public key},
@url{http://en.wikipedia.org/wiki/Elliptic_curve_cryptography, elliptic curve}
cryptography (@url{http://nacl.cr.yp.to/, NaCl Box}:
@url{http://en.wikipedia.org/wiki/Curve25519, Curve25519} +
@url{http://en.wikipedia.org/wiki/Salsa20, Salsa20} +
@url{http://en.wikipedia.org/wiki/Poly1305-AES, Poly1305-AES}).  Secrets are
collected in a JSON file, in which all the string values are encrypted.
Public keys are embedded in the file, and the decrypter looks up the
corresponding private key from its local filesystem.")
    (license license:expat)))

(define-public go-github-com-skeema-knownhosts
  (package
    (name "go-github-com-skeema-knownhosts")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/skeema/knownhosts")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04lb198n9k9y96v7kvyrvwx2w70kb6jq47p6p19h6wd77c7r0flj"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/skeema/knownhosts"
      ;; Unexpected number of keys returned by
      ;; HostKeys("multi.example.test:2233"): expected 3, found 4
      #:test-flags #~(list "-skip" "TestHostKeys")))
    (propagated-inputs (list go-golang-org-x-crypto))
    (home-page "https://github.com/skeema/knownhosts")
    (synopsis "Go SSH known_hosts wrapper with host key lookup")
    (description
     "Package knownhosts is a thin wrapper around @code{golang.org/x/crypto/ssh/knownhosts},
adding the ability to obtain the list of host key algorithms for a known
host.")
    (license license:asl2.0)))

(define-public go-github-com-smallstep-android-attestation
  (package
    (name "go-github-com-smallstep-android-attestation")
    (version "0.0.0-20260729200017-218596f95e0d")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/smallstep/android-attestation")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1518nrxzcldj6c34q05mjmbpdhqc0ahr5akbkg7cnip9zh8a2ajf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smallstep/android-attestation"))
    (propagated-inputs (list go-golang-org-x-crypto))
    (home-page "https://github.com/smallstep/android-attestation")
    (synopsis "ASN.1 encoding/decoding of Android Key attestation extension")
    (description
     "Package attestation implements ASN.1 encoding/decoding of Android Key
attestation extension.")
    (license license:asl2.0)))

(define-public go-github-com-smallstep-certificates
  (package
    (name "go-github-com-smallstep-certificates")
    (version "0.30.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/smallstep/certificates")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09gjswrhddm9s3qp66n9j9gnz9lpw2vragqn6vjk2c3g0n6fpjz1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/smallstep/certificates"
      #:unpack-path "github.com/smallstep/certificates"        ;for the CLI
      #:build-flags
      #~(list (string-append "-ldflags=-X main.version=" #$version))
      #:embed-files
      ;; For go-github-com-go-piv-piv-go-v2
      #~(list "yubico-ca-1.pem" "yubico-intermediate.pem")
      #:test-flags
      #~(list "-short"
              "-shuffle=on"
              ;; Network access is reqruied.
              "-skip" (string-join
                       (list "Test_newHTTPClient/SystemCertPool"
                             "TestIssuesCertificateUsingRegularSCEPConfiguration")
                       "|")
              "-vet=off")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda* (#:key unpack-path #:allow-other-keys)
              (setenv "HOME" "/tmp")
              (with-directory-excursion
                  (string-append "src/" unpack-path "/ca/identity")
                ;; Test TestIdentity_Renew needs write access to refresh cert
                ;; during check phase.
                (make-file-writable "testdata/identity/identity.crt"))))
          (add-after 'check 'remove-testdata
            (lambda* (#:key unpack-path #:allow-other-keys)
              (with-directory-excursion
                  (string-append "src/" unpack-path "/ca/identity")
                (delete-file-recursively "testdata/identity/identity.crt")))))))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-github-com-smallstep-assert
           go-github-com-stretchr-testify
           go-github-com-urfave-cli
           go-go-uber-org-mock
           ;; For go-github-com-go-piv-piv-go-v2.
           pcsc-lite
           pkg-config))
    (propagated-inputs
     (list go-cloud-google-com-go-longrunning
           go-cloud-google-com-go-security
           go-github-com-ccoveille-go-safecast-v2
           go-github-com-coreos-go-oidc-v3
           go-github-com-coreos-go-systemd-v22
           go-github-com-dgraph-io-badger
           go-github-com-dgraph-io-badger-v2
           go-github-com-fxamacker-cbor-v2
           go-github-com-go-chi-chi-v5
           go-github-com-go-jose-go-jose-v3
           go-github-com-google-go-tpm
           go-github-com-google-uuid
           go-github-com-googleapis-gax-go-v2
           go-github-com-hashicorp-vault-api
           go-github-com-hashicorp-vault-api-auth-approle
           go-github-com-hashicorp-vault-api-auth-aws
           go-github-com-hashicorp-vault-api-auth-kubernetes
           go-github-com-masterminds-sprig-v3
           go-github-com-newrelic-go-agent-v3
           go-github-com-pkg-errors
           go-github-com-prometheus-client-golang
           go-github-com-rs-xid
           go-github-com-sirupsen-logrus
           go-github-com-slackhq-nebula
           go-github-com-smallstep-cli-utils
           go-github-com-smallstep-go-attestation
           go-github-com-smallstep-linkedca
           go-github-com-smallstep-nosql
           go-github-com-smallstep-pkcs7
           go-github-com-smallstep-scep
           go-go-step-sm-crypto
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-golang-org-x-sync
           go-google-golang-org-api
           go-google-golang-org-grpc
           go-google-golang-org-protobuf))
    (home-page "https://github.com/smallstep/certificates")
    (synopsis "Private certificate authority for certificate management")
    (description
     "@code{step-ca} is an online certificate authority for secure, automated
certificate management. It's the server counterpart to the
@url{https://github.com/smallstep/cli, step CLI tool}.")
    (license license:asl2.0)))

(define-public go-github-com-smallstep-go-attestation
  (package
    (name "go-github-com-smallstep-go-attestation")
    (version "0.4.4-0.20260814222900-a849f4e2cd68")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/smallstep/go-attestation")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06haiwwcay7985y83ciyfqiqwm2mgrrjplxyhxl9w5iv10p76bpr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/smallstep/go-attestation"))
    (native-inputs
     (list openssl))
    (propagated-inputs
     (list go-github-com-google-certificate-transparency-go
           go-github-com-google-go-cmp
           go-github-com-google-go-tpm
           go-github-com-google-go-tpm-tools
           go-github-com-google-go-tspi
           go-golang-org-x-sys))
    (home-page "https://github.com/smallstep/go-attestation")
    (synopsis "TPMs for the purposes of attestation in Go")
    (description
     "Go-Attestation abstracts remote attestation operations across a variety
of platforms and @acronym{Trusted Platform Module, TPM}s, enabling remote
validation of machine identity and state.  It's an alternative fork of
@url{https://github.com/google/go-attestation}.")
    (license license:asl2.0)))

(define-public go-github-com-smallstep-pkcs7
  (package
    (name "go-github-com-smallstep-pkcs7")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/smallstep/pkcs7")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0h8l7aabaxmgzixz4wn0k9f0v4hld86kzis6dpjz2zgf61czk7ri"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smallstep/pkcs7"
      #:test-flags
      ;; XXX: Two test fails in validation certificates.
      #~(list "-skip" (string-append
                       ;; sign_test.go:130: test SHA1-RSA/SHA1-RSA/SHA1-RSA:
                       ;; cannot add signer: pkcs7: certificate signature from
                       ;; parent is invalid: x509: cannot verify signature:
                       ;; insecure algorithm SHA1-RSA
                       "TestSign"
                       ;; verify_test.go:825: Verify failed with
                       ;; error: pkcs7: failed to verify
                       ;; certificate chain: x509: certificate
                       ;; signed by unknown authority (possibly
                       ;; because of "x509: cannot verify
                       ;; signature: insecure algorithm
                       ;; SHA1-RSA" while trying to verify
                       ;; candidate authority certificate "PKCS7
                       ;; Test Intermediate Cert")
                       "|TestSignWithOpenSSLAndVerify"))))
    (native-inputs
     (list openssl))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/smallstep/pkcs7")
    (synopsis
     "Subset of PKCS #7 / Cryptographic Message Syntax implemented in Golang")
    (description
     "This package implements a subset of PKCS #7 / Cryptographic Message
Syntax (@url{https://www.rfc-editor.org/rfc/rfc2315, RFC 2315},
@url{https://www.rfc-editor.org/rfc/rfc5652, RFC 5652}).")
    (license license:expat)))

(define-public go-github-com-smallstep-scep
  (package
    (name "go-github-com-smallstep-scep")
    (version "0.0.0-20260331191114-261f960a40d1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/smallstep/scep")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "137qdg5frnf9zcrrccvwfnwgyslhdjl6fbpx3l3wrg8y1m9r5jyb"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/smallstep/scep"
      ;; scep_test.go:247: pkcs7: signing time "2026-09-26T08:59:16Z" is
      ;; outside of certificate validity "2016-05-29T13:47:05Z" to
      ;; "2026-05-29T13:47:08Z"
      #:test-flags #~(list "-skip" "TestSignCSR")))
    (propagated-inputs (list go-github-com-smallstep-pkcs7))
    (home-page "https://github.com/smallstep/scep")
    (synopsis "Go Simple Certificate Enrollment Protocol (SCEP) server")
    (description
     "Package scep provides common functionality for encoding and decoding
@acronym{Simple Certificate Enrolment Protocol, SCEP} PKI messages as defined
by @url{https://tools.ietf.org/html/draft-gutmann-scep-02}.")
    (license license:expat)))

(define-public go-github-com-spaolacci-murmur3
  (package
    (name "go-github-com-spaolacci-murmur3")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/spaolacci/murmur3")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lv3zyz3jy2d76bhvvs8svygx66606iygdvwy5cwc0p5z8yghq25"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/spaolacci/murmur3"))
    (home-page "https://github.com/spaolacci/murmur3")
    (synopsis "Native MurmurHash3 Go implementation")
    (description
     "Native Go implementation of Austin Appleby's third MurmurHash
revision (aka MurmurHash3).  Reference algorithm has been slightly hacked as
to support the streaming mode required by Go's standard Hash interface.")
    (license license:bsd-3)))

(define-public go-github-com-stefanberger-go-pkcs11uri
  (package
    (name "go-github-com-stefanberger-go-pkcs11uri")
    (version "0.0.0-20230803200340-78284954bff6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/stefanberger/go-pkcs11uri")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05gdfpb2h69fypp91dz1m8mff7mzg5x0kg1vsqh4wwd9cxwdhj10"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/stefanberger/go-pkcs11uri"))
    (home-page "https://github.com/stefanberger/go-pkcs11uri")
    (synopsis "Golang pkcs11 URI library")
    (description
     "This package implements @url{https://tools.ietf.org/html/rfc7512,
 RFC 7512} - the PKCS #11 URI Scheme; and
@url{https://www.rfc-editor.org/errata/rfc7512, errata} specifications.")
    (license license:asl2.0)))

(define-public go-github-com-tailscale-golang-x-crypto
  (package
    (name "go-github-com-tailscale-golang-x-crypto")
    (version "0.91.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tailscale/golang-x-crypto")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0m9qkk48mihrkmfh1fzfhc39l8957qkpfx8qbw4xdjws7dy4vzbz"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:tests? #f ;Tests have broken package imports (expected as per readme)
      #:import-path "github.com/tailscale/golang-x-crypto"))
    (propagated-inputs
     (list go-golang-org-x-crypto
           go-golang-org-x-term
           go-golang-org-x-sys
           go-golang-org-x-net))
    (home-page "https://github.com/tailscale/golang-x-crypto")
    (synopsis "Supplementary Go crypto libraries")
    (description
     "This package holds supplementary Go cryptography libraries, it's a fork
of @code{golang.org/x/crypto} maintained by Tailscale.")
    (license license:bsd-3)))

(define-public go-github-com-templexxx-xhex
  (package
    (name "go-github-com-templexxx-xhex")
    (version "0.0.0-20200614015412-aed53437177b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/templexxx/xhex")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "144x7c51cw2ybjf0ksxs1kigdxjb2f6ggwyn5nj2y3wi61slz9wp"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/templexxx/xhex"))
    (propagated-inputs
     (list go-github-com-templexxx-cpu))
    (home-page "https://github.com/templexxx/xhex")
    (synopsis "Fast hexadecimal encoding and decoding for Go")
    (description
     "This package implements high-performance hexadecimal encoding and
decoding.  On AVX2-capable x86_64 CPUs, xhex enables SIMD acceleration at
runtime.")
    (license license:expat)))

;; To cover go-go-step-sm-crypto@0.91.0; remove when no longer required.
(define-public go-github-com-thalesgroup-crypto11
  ;; Upstream note: "This module has moved to a new home. Please use
  ;; github.com/eclipse-keypont/crypto11 instead."
  (hidden-package
   (package
     (inherit go-github-com-eclipse-keypont-crypto11)
     (name "go-github-com-thalesgroup-crypto11")
     (arguments
      (substitute-keyword-arguments arguments
        ((#:import-path _) "github.com/ThalesGroup/crypto11"))))))

(define-public go-github-com-tink-crypto-tink-go-v2
  (package
    (name "go-github-com-tink-crypto-tink-go-v2")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tink-crypto/tink-go")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0b6l1cl61h35m7rm41697070l4sid2j2d8qf3k7qdjj2isg73flv"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/tink-crypto/tink-go/v2"
      #:embed-files #~(list ".*\\.json")
      #:test-flags
      #~(list "-short" "-vet=off"
               ;; Test group panics: runtime error: cannot convert slice with
               ;; length 0 to array or pointer to array with length 32
               ;; [recovered, repanicked].
              "-skip" "TestWycheproofSign")))
    (native-inputs
     (list go-github-com-c2sp-wycheproof
           go-github-com-google-go-cmp))
    (propagated-inputs
     (list go-golang-org-x-crypto
           go-google-golang-org-protobuf))
    (home-page "https://github.com/tink-crypto/tink-go")
    (synopsis "Go implementation of Tink")
    (description
     "This package provides a Go implementation of
@url{https://github.com/tink-crypto, Tink} cryptographic library.")
    (license license:asl2.0)))

(define-public go-github-com-titanous-rocacheck
  (package
    (name "go-github-com-titanous-rocacheck")
    (version "0.0.0-20171023193734-afe73141d399")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/titanous/rocacheck")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xb0hii3dffi88hczd81jb5p1hi7yk1davlsfz6q2xiza03x95dg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/titanous/rocacheck"))
    (home-page "https://github.com/titanous/rocacheck")
    (synopsis "Check RSA keys for ROCA vulnerability")
    (description
     "Rocacheck is a Go library for checking RSA public keys for the ROCA
vulnerability (CVE-2017-15361) that affected certain Infineon cryptographic
libraries and smart cards.")
    (license license:bsd-3)))

(define-public go-github-com-tjfoc-gmsm
  (package
    (name "go-github-com-tjfoc-gmsm")
    (version "1.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tjfoc/gmsm")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18x1g555a3i86rkjrlxa6h6j3j87vhx480dqnv9hdij6cy3zph7i"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "github.com/tjfoc/gmsm"
      #:test-subdirs
      #~(list ;; "gmtls/..." ; requires go-google-golang-org-grpc
              "pkcs12/..."
              "sm2/..."
              "sm3/..."
              "sm4/..."
              "x509/...")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda* (#:key import-path #:allow-other-keys)
              ;; Tests need to write to that files.
              (with-directory-excursion (string-append "src/" import-path)
                (make-file-writable "sm3/ifile"))))
          (add-after 'check 'post-check
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                ;; Remove modified testdata just in case.
                (delete-file-recursively "sm3/ifile")))))))
    (propagated-inputs
     (list go-github-com-golang-protobuf
           go-golang-org-x-crypto
           go-golang-org-x-net
           #;go-google-golang-org-grpc)) ; not packed yet
    (home-page "https://github.com/tjfoc/gmsm")
    ;; Project's README is in Chinese Mandarin, translated with
    ;; auto translator and corrected manually.
    (synopsis "ShangMi (SM) cipher suites for Golang")
    (description
     "This package provides @url{https://en.wikipedia.org/wiki/SM4_(cipher),
ShāngMì 4} cipher suites implementation (GM SM2/3/4).

Main functions:
@itemize
@item @code{SM2} national secret elliptic curve algorithm library
@item @code{SM3} national secret hash algorithm library
@item @code{SM4} national secret block cipher algorithm library
@end itemize")
    (license license:asl2.0)))

(define-public go-github-com-tobischo-argon2
  (package
    (name "go-github-com-tobischo-argon2")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tobischo/argon2")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0a7cxy9za6ibs2rz618qhvi8mm8y9fsaqjnsj5q5cbndisg0ia18"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tobischo/argon2"))
    (propagated-inputs (list go-golang-org-x-crypto go-golang-org-x-sys))
    (home-page "https://github.com/tobischo/argon2")
    (synopsis "Fork of golang.org/x/crypto/argon2 to expose argon2d variant")
    (description
     "Package argon2 implements the key derivation function Argon2.  Argon2
was selected as the winner of the Password Hashing Competition and can be used
to derive cryptographic keys from passwords.")
    (license license:bsd-3)))

(define-public go-github-com-tobischo-gokeepasslib-v3
  (package
    (name "go-github-com-tobischo-gokeepasslib-v3")
    (version "3.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/tobischo/gokeepasslib")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1408safy0ngbvzkliiw0hsmwf91zsbx6hwsa799gwn03izmxgdcn"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tobischo/gokeepasslib/v3"))
    (native-inputs
     (list go-github-com-google-go-cmp
           go-github-com-stretchr-testify))
    (propagated-inputs
     (list go-github-com-tobischo-argon2
           go-golang-org-x-crypto))
    (home-page "https://github.com/tobischo/gokeepasslib")
    (synopsis "Keepass 2 reader/writer for Go")
    (description "This package allows reading Keepass 2 files (kdbx) in Go.")
    (license license:expat)))

(define-public go-github-com-tscholl2-siec
  (package
    (name "go-github-com-tscholl2-siec")
    (version "0.0.0-20240310163802-c2c6f6198406")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tscholl2/siec")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cwigl3z375b63k85l6mrym4xjh74qfhmb62sc1f8rqldxr2gnvp"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/tscholl2/siec"))
    (home-page "https://github.com/tscholl2/siec")
    (synopsis "Isolated Elliptic Curve Implementation in Golang")
    (description
     "This package exports a super-isolated elliptic curve.  Over the base
field 𝔽ₚ, the curve E does not admit any isogenies to other curves.")
    (license license:expat)))

(define-public go-github-com-twmb-murmur3
  (package
    (name "go-github-com-twmb-murmur3")
    (version "1.1.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/twmb/murmur3")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "064bbgbgc45i3m9b3rqyw09g0nlrjs7dq1k716i5f06zjjpr56wg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/twmb/murmur3"))
    (home-page "https://github.com/twmb/murmur3")
    (synopsis "Native MurmurHash3 Go implementation")
    (description
     "Native Go implementation of Austin Appleby's third MurmurHash
revision (aka MurmurHash3). Reference algorithm has been slightly hacked as to
support the streaming mode required by Go's standard Hash interface.")
    (license license:bsd-3)))

(define-public go-github-com-twpayne-go-pinentry
  (package
    (name "go-github-com-twpayne-go-pinentry")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/twpayne/go-pinentry")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ixvvfd7ywsgj0jk1plb4h2g5bpmw86qc89m02c184jh5ndawhip"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/twpayne/go-pinentry"))
    (native-inputs
     (list go-github-com-alecthomas-assert-v2
           go-github-com-golang-mock))
    (propagated-inputs
     (list go-github-com-rs-zerolog))
    (home-page "https://github.com/twpayne/go-pinentry")
    (synopsis "Golang client to GnuPG's pinentry")
    (description
     "Package pinentry provides a client to @code{GnuPG's} pinentry.")
    (license license:expat)))

(define-public go-github-com-twpayne-go-pinentry-v4
  (package
    (inherit go-github-com-twpayne-go-pinentry)
    (name "go-github-com-twpayne-go-pinentry-v4")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/twpayne/go-pinentry")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z9h2lg5xd3g6dd9avcfx0nnwdybr2yibmsw7akl6pz0cls3sf63"))))
    (arguments
     (list
      #:import-path "github.com/twpayne/go-pinentry/v4"))))

(define-public go-github-com-veraison-go-cose
  ;; XXX: The latest commits provides test fixtures, see:
  ;; <https://github.com/veraison/go-cose/pull/214/>. Revert back to git tag
  ;; when a fresh release is available.
  (let ((commit "dea543bf9b89b0cef461c0d194747c9ed5e6666c")
        (revision "1"))
    (package
      (name "go-github-com-veraison-go-cose")
      (version (git-version "1.3.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/veraison/go-cose")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0q6h68533xb83c8dvbc6sc4i12x0gnshg827i3k035dj1h3sl563"))))
      (build-system go-build-system)
      (arguments
       (list
        #:import-path "github.com/veraison/go-cose"
        ;; verifier_test.go:148: NewVerifier() error = ES256: invalid public
        ;; key: P256 point not on curve, wantErr ES256: invalid public key.
        #:test-flags #~(list "-skip" "TestNewVerifier")))
      (propagated-inputs
       (list go-github-com-fxamacker-cbor-v2))
      (home-page "https://github.com/veraison/go-cose")
      (synopsis "COSE specification for Go")
      (description
       "This package provides a Go library for the Concise Binary Object
Representation (CBOR) Object Signing and Encryption
@url{https://datatracker.ietf.org/doc/rfc9052/, (COSE) specification}.")
      (license license:mpl2.0))))

(define-public go-github-com-xanzy-ssh-agent
  (package
    (name "go-github-com-xanzy-ssh-agent")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/xanzy/ssh-agent")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1chjlnv5d6svpymxgsr62d992m2xi6jb5lybjc5zn1h3hv1m01av"))))
    (build-system go-build-system)
    (arguments
     `(#:import-path "github.com/xanzy/ssh-agent"))
    (native-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/xanzy/ssh-agent/")
    (synopsis "Control ssh-agent from Go")
    (description "Package agent implements the ssh-agent protocol, and
provides both a client and a server.  The client can talk to a standard
ssh-agent that uses UNIX sockets, and one could implement an alternative
ssh-agent process using the sample server.")
    (license license:asl2.0)))

(define-public go-github-com-xdg-go-pbkdf2
  (package
    (name "go-github-com-xdg-go-pbkdf2")
    (version "1.0.0")
    (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/xdg-go/pbkdf2")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "1nipijy5xkdnfyhkp5ryrjzm14si1i2v2xyfmblf84binwkbr8jh"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/xdg-go/pbkdf2"))
    (home-page "https://github.com/xdg-go/pbkdf2")
    (synopsis "Go implementation of PBKDF2")
    (description
     "Package pbkdf2 implements password-based key derivation using the PBKDF2
algorithm described in @url{https://rfc-editor.org/rfc/rfc2898.html,RFC 2898}
and @url{https://rfc-editor.org/rfc/rfc8018.html,RFC 8018}.")
    (license license:asl2.0)))

(define-public go-github-com-xtls-reality
  (package
    (name "go-github-com-xtls-reality")
    (version "0.0.0-20260322125925-9234c772ba8f")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/xtls/reality")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wncy5aph6nmq4814xjhj6b5p1wm2fyrqn83dw0xlyxvq2z6iqfs"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/xtls/reality"))
    (propagated-inputs
     (list go-github-com-cloudflare-circl
           go-github-com-juju-ratelimit
           go-github-com-pires-go-proxyproto
           go-github-com-refraction-networking-utls
           go-golang-org-x-crypto
           go-golang-org-x-sys))
    (home-page "https://github.com/xtls/reality")
    (synopsis "Implementation of REALITY protocol")
    (description
     "This package provides an implementation of REALITY protocol, which is
intented to eliminate the detectable TLS fingerprint on the server side, while
still maintain the secrecy.  It achieves full real TLS that is
undistingwishable with the specified SNI to the middleman.")
    (license (list license:bsd-3 license:mpl2.0))))

(define-public go-github-com-youmark-pkcs8
  (package
    (name "go-github-com-youmark-pkcs8")
    (version "1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/youmark/pkcs8")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "17pnl7b0ml4595cmxhramnc7ry6df6f4zisvaafxj4r7ravx8i7c"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/youmark/pkcs8"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/youmark/pkcs8")
    (synopsis "Functions to parse and convert private keys in PKCS#8 format")
    (description
     "@code{pkcs8} implements functions to process private keys in PKCS#8
format, as defined in RFC 5208 and RFC 5958.  It can handle both unencrypted
PKCS#8 PrivateKeyInfo format and EncryptedPrivateKeyInfo format with
PKCS#5 (v2.0) algorithms.")
    (license license:expat)))

(define-public go-github-com-zeebo-blake3
  (package
    (name "go-github-com-zeebo-blake3")
    (version "0.2.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zeebo/blake3")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "117p973ccgalaqg7byj0qcd1xapysplql9np1sr9jkca500khcgf"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - github.com/zeebo/blake3/avo
            (delete-file-recursively "avo")))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zeebo/blake3"))
    (native-inputs (list go-github-com-zeebo-assert))
    (propagated-inputs
     (list go-github-com-klauspost-cpuid-v2
           go-github-com-zeebo-pcg))
    (home-page "https://github.com/zeebo/blake3")
    (synopsis "Pure Go implementation of BLAKE3")
    (description
     "@code{blake3} is an implementation of
@url{https://en.wikipedia.org/wiki/BLAKE_(hash_function)#BLAKE3, BLAKE3} with AVX2
and SSE4.1 acceleration.")
    (license license:cc0)))

(define-public go-github-com-zeebo-blake3-avo
  (package
    (name "go-github-com-zeebo-blake3-avo")
    (version "0.0.0-20240814144702-1a8215cf69be")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zeebo/blake3")
             (commit (go-version->git-ref version
                                          #:subdir "avo"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "117p973ccgalaqg7byj0qcd1xapysplql9np1sr9jkca500khcgf"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zeebo/blake3/avo"
      #:unpack-path "github.com/zeebo/blake3"))
    (propagated-inputs (list go-github-com-mmcloughlin-avo))
    (home-page "https://github.com/zeebo/blake3")
    (synopsis "BLAKE3 Avo integration")
    (description
     "This package provides a @url{https://github.com/mmcloughlin/avo, avo}
vectorized version of BLAKE3 implementation in Golang.")
    (license license:cc0)))

(define-public go-github-com-zeebo-pcg
  (package
    (name "go-github-com-zeebo-pcg")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zeebo/pcg")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02vyy2zc4jdcyf22dxw8dxcp1gwzy8j5qd6yxw324qyh2w557nh5"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zeebo/pcg"))
    (native-inputs (list go-github-com-zeebo-assert))
    (home-page "https://github.com/zeebo/pcg")
    (synopsis "PCG random number generator")
    (description
     "@code{pcg} is a random number generator that uses
@url{https://en.wikipedia.org/wiki/Permuted_congruential_generator, Permuted
Congruential Generator} (PCG) algorithm.")
    (license license:cc0)))

(define-public go-github-com-zeebo-xxh3
  (package
    (name "go-github-com-zeebo-xxh3")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/zeebo/xxh3")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fx1id14jk3lrrr5pnmdhbnfdg5r047g2nc4hgq9b61z5adbn17m"))
       (modules '((guix build utils)))
       (snippet
        #~(begin
            ;; Submodules with their own go.mod files and packaged separately:
            ;;
            ;; - github.com/zeebo/xxh3/avo
            ;; - github.com/zeebo/xxh3/internal/compare
            (delete-file-recursively "avo")
            (delete-file-recursively "internal/compare")))))
    (build-system go-build-system)
    (arguments
     (list #:import-path "github.com/zeebo/xxh3"))
    (native-inputs
     (list go-github-com-zeebo-assert))
    (propagated-inputs
     (list go-github-com-klauspost-cpuid-v2))
    (home-page "https://github.com/zeebo/xxh3")
    (synopsis "XXH3 hash algorithm in Golang")
    (description
     "This package provides a port of the XXH3 hash algorithm to Golang.  XXH3
is an extremely fast non-cryptographic hash algorithm.")
    (license license:bsd-2)))

(define-public go-github-com-zmap-rc2
  (package
    (name "go-github-com-zmap-rc2")
    (version "0.0.0-20190804163417-abaa70531248")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/zmap/rc2")
              (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ghg9k628a32iivpb5bd8xx5cjbxsbbm3rnmi3qjjbywb1y9kk68"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zmap/rc2"))
    (home-page "https://github.com/zmap/rc2")
    (synopsis "RC2 in Go")
    (description "This package implements
@url{https://en.wikipedia.org/wiki/RC2, RC2} Cipher in Golang.")
    (license license:asl2.0)))

(define-public go-github-com-zmap-zcertificate
  (package
    (name "go-github-com-zmap-zcertificate")
    (version "0.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/zmap/zcertificate")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lxayyxb0gvls1l05jglqdf8b7zxz3gw94kwbgxvshs7lc0s6hnw"))))
    (build-system go-build-system)
    (arguments
     (list
      ;; XXX: Source only, to break cycle with
      ;; go-github-com-zmap-zcrypto. Addintional inputs requaired only to
      ;; build CLI:
      ;;
      ;; -  github.com/sirupsen/logrus
      ;; -  github.com/zmap/zcrypto
      ;; -  github.com/zmap/zlint/v3
      #:skip-build? #t
      #:tests? #f
      #:import-path "github.com/zmap/zcertificate"))
    (home-page "https://github.com/zmap/zcertificate")
    (synopsis "ZCertificate")
    (description "ZCertificate parses X.509 certificates and runs
@@url{https://github.com/zmap/zlint,ZLint}.")
    (license license:asl2.0)))

(define-public go-github-com-zmap-zcrypto
  (package
    (name "go-github-com-zmap-zcrypto")
    (properties '((commit . "0452b53f6c1b1fb5516ff7e3e22055931966ab9a")
                  (revision . "0")
                  (go-pseudo-version . "0.0.0-20260831034402-0452b53f6c1b")))
    (version (git-version "0.0.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/zmap/zcrypto")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0n7lx4f1iivyhw5350bmsy1v1shmlcmpyhy0jvg7px82k33mz2r8"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zmap/zcrypto"
      #:test-flags
      ;; Network access is required.
      #~(list "-skip" (string-join
                       (list "TestFetchRemote"
                             "TestVerifyHostname"
                             "TestTLSVersions"
                             "TestCipherSuitesBadSSL")
                       "|"))))
    (native-inputs
     (list go-github-com-stretchr-testify
           go-gopkg-in-check-v1))
    (propagated-inputs
     (list go-github-com-mreiferson-go-httpclient
           go-github-com-op-go-logging
           go-github-com-sirupsen-logrus
           go-github-com-weppos-publicsuffix-go
           go-github-com-zmap-zcertificate
           go-golang-org-x-crypto
           go-golang-org-x-net))
    (home-page "https://github.com/zmap/zcrypto")
    (synopsis "Liberal Go TLS + X.509 Library for Research")
    (description
     "ZCrypto is a research and data collection cryptography library, designed
to be used for measuring and analyzing cryptographic deployments on the
Internet.  It is largely centered around the @code{WebPKI}.")
    ;; See LICENSE file for more details.
    (license (list license:asl2.0 license:expat license:isc))))

(define-public go-github-com-zmap-zlint-v3
  (package
    (name "go-github-com-zmap-zlint-v3")
    (version "3.7.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/zmap/zlint")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i138gz3yxi9xr08qidiwlps9nz08k0sqfipgy3a80f2ammls2hy"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "github.com/zmap/zlint/v3"
      #:unpack-path "github.com/zmap/zlint"
      #:build-flags
      #~(list (string-append "-ldflags=-X main.version=" #$version))
      #:test-flags
      ;; gen_test.go:236: exec: "git": executable file not found in $PATH
      #~(list "-skip" "TestGetTestData|TestSaveCert")))
    (propagated-inputs
     (list go-github-com-pelletier-go-toml
           go-github-com-sirupsen-logrus
           go-github-com-zmap-zcrypto
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-golang-org-x-text))
    (home-page "https://github.com/zmap/zlint")
    (synopsis "X.509 Certificate Linter")
    (description
     "ZLint is a X.509 certificate linter that checks for consistency with
standards (e.g. @url{https://www.ietf.org/rfc/rfc5280.txt, RFC 5280}) and
other relevant PKI requirements (e.g.
@url{https://cabforum.org/wp-content/uploads/CA-Browser-Forum-BR-1.4.8.pdf,
CA/Browser Forum Baseline Requirements}).")
    (license license:asl2.0)))

(define-public go-gitlab-com-nyarla-go-crypt
  (package
    (name "go-gitlab-com-nyarla-go-crypt")
    (version "0.0.0-20160106005555-d9a5dc2b789b")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/nyarla/go-crypt.git")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0249hbwvhy0xywi9b5k8964km27pvfkr3jvliy3azri6vnyvkkx1"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "gitlab.com/nyarla/go-crypt"))
    (home-page "https://gitlab.com/nyarla/go-crypt")
    (synopsis "Implementation of @code{crypt(3)} in Golang")
    (description
     "Package crypt is a implementation of crypt(3) by golang, originated from
https://code.google.com/p/go-crypt.")
    (license license:bsd-3)))

(define-public go-gitlab-com-yawning-bsaes-git
  (package
    (name "go-gitlab-com-yawning-bsaes-git")
    (version "0.0.0-20190805113838-0a714cd429ec")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/yawning/bsaes.git")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1w4g9phpb2f02dpkyd0ixp8jw9v42lnjljj4ysfz8im15abskwdn"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "gitlab.com/yawning/bsaes.git"))
    (propagated-inputs
     (list go-golang-org-x-sys))
    (home-page "https://gitlab.com/yawning/bsaes")
    (synopsis "AES implementation in Golang")
    (description
     "The @code{bsaes} is a portable pure-Go constant time AES implementation
based on the code from @url{https://bearssl.org/,BearSSL}.  On appropriate
systems, with a sufficiently recent Go runtime, it will transparently call
crypto/aes when NewCipher is invoked.")
    (license license:expat)))

(define-public go-gitlab-com-yawning-edwards25519-extra
  (let ((commit "2149dcafc266f66d2487f45b156f6397f9c4760b")
        (revision "0"))
    (package
      (name "go-gitlab-com-yawning-edwards25519-extra")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://gitlab.com/yawning/edwards25519-extra")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "08mz1qyi8ig515hh5blnzxhiwsav564ah7mzyhvmr6i48ndhhv98"))))
      (build-system go-build-system)
      (arguments
       '(#:unpack-path "gitlab.com/yawning/edwards25519-extra"
         #:phases
         (modify-phases %standard-phases
           (replace 'build
             (lambda arguments
               (for-each
                (lambda (directory)
                  (apply (assoc-ref %standard-phases 'build)
                         `(,@arguments #:import-path ,directory)))
                (list
                 "gitlab.com/yawning/edwards25519-extra/elligator2"
                 "gitlab.com/yawning/edwards25519-extra/h2c"
                 "gitlab.com/yawning/edwards25519-extra/internal/montgomery"
                 "gitlab.com/yawning/edwards25519-extra/vrf"))))
           (replace 'check
             (lambda arguments
               (for-each
                (lambda (directory)
                  (apply (assoc-ref %standard-phases 'check)
                         `(,@arguments #:import-path ,directory)))
                (list
                 "gitlab.com/yawning/edwards25519-extra/elligator2"
                 "gitlab.com/yawning/edwards25519-extra/h2c"
                 "gitlab.com/yawning/edwards25519-extra/internal/montgomery"
                 "gitlab.com/yawning/edwards25519-extra/vrf"))))
           (replace 'install
             (lambda arguments
               (for-each
                (lambda (directory)
                  (apply (assoc-ref %standard-phases 'install)
                         `(,@arguments #:import-path ,directory)))
                (list
                 "gitlab.com/yawning/edwards25519-extra/elligator2"
                 "gitlab.com/yawning/edwards25519-extra/h2c"
                 "gitlab.com/yawning/edwards25519-extra/internal/montgomery"
                 "gitlab.com/yawning/edwards25519-extra/vrf")))))))
      (propagated-inputs (list go-golang-org-x-crypto
                               go-filippo-io-edwards25519))
      (home-page "https://gitlab.com/yawning/edwards25519-extra")
      (synopsis "Extensions to Go standard library' Ed25519 and curve25519 implementation")
      (description "This package provides extensions to the Go standard
library's Ed25519 and curve25519 implementations, primarily extracted from
@@url{https://github.com/oasisprotocol/curve25519-voi,curve25519-voi}.  This
package is intended for interoperability with the standard library and the
@@url{https://filippo.io/edwards25519,edwards25519} package as much as
possible.")
      (license license:bsd-3))))

(define-public go-gitlab-com-yawning-obfs4-git
  (package
    (name "go-gitlab-com-yawning-obfs4-git")
    (version "0.0.0-20231012084234-c3e2d44b1033")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/yawning/obfs4.git")
             (commit (go-version->git-ref version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kv62161jf28v1d31avlc0f5iyk5ar06zlk3zdw99hyyfqjiasdr"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "gitlab.com/yawning/obfs4.git"
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)))) ; no go files in project's root
    (propagated-inputs
     (list go-filippo-io-edwards25519
           go-github-com-dchest-siphash
           go-gitlab-com-yawning-edwards25519-extra
           go-gitlab-torproject-org-tpo-anti-censorship-pluggable-transports-goptlib
           go-golang-org-x-crypto
           go-golang-org-x-net))
    (home-page "https://gitlab.com/yawning/obfs4")
    (synopsis "Network traffic obfourscator library")
    (description
     "This package implements functionality based on ideas and concepts from
Philipp Winter's
@url{https://www.cs.kau.se/philwint/scramblesuit/,ScrambleSuit} protocol.
The notable differences between ScrambleSuit and obfs4:
@itemize
@item the handshake always does a full key exchange (no such thing as a
Session Ticket Handshake)
@item the handshake uses the Tor Project's ntor handshake with public keys
obfuscated via the Elligator 2 mapping
@item the link layer encryption uses NaCl secret boxes (Poly1305/XSalsa20)
@end itemize")
    (license license:gpl3+)))

(define-public go-gitlab-com-yawning-utls-git
  (package
    (name "go-gitlab-com-yawning-utls-git")
    (version "0.0.12-1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/yawning/utls.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f4m5g6yc0kn2s457gy98id4rr4m4z56y1nsxzx3xl04n408aimx"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "gitlab.com/yawning/utls.git"
      #:test-flags
      #~(list "-skip" (string-join
                       ;; Test requiring network setup.
                       (list "TestHandshakeClientCertECDSA"
                             "TestHandshakeServerECDHEECDSAAES"
                             "TestVerifyHostname"
                             ;; Fails with error: misamtch on read.
                             "TestCipherSuiteCertPreferenceECDSA/TLSv12"
                             "TestUTLSHandshakeClientParrotGolang"
                             ;; Fails with error: expected "key size too small
                             ;; for PSS signature".
                             "TestKeyTooSmallForRSAPSS"
                             ;; Time bomb tests, certs are not valid after
                             ;; certain date.
                             "TestResumption/TLSv12"
                             "TestResumption/TLSv13")
                       "|"))))
    (propagated-inputs
     (list go-github-com-dsnet-compress
           go-gitlab-com-yawning-bsaes-git
           go-golang-org-x-crypto
           go-golang-org-x-net))
    (home-page "https://gitlab.com/yawning/utls")
    (synopsis "Alternative fork of @code{github.com/refraction-networking/utls}")
    (description
     "This provides a fork of
@url{https://github.com/refraction-networking/utls,uTLS} for the specific
purpose of improving obfs4proxy's meek_lite transport.")
    (license license:bsd-3)))

(define-public go-go-mau-fi-libsignal
  (package
    (name "go-go-mau-fi-libsignal")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             ;; Original project:
             ;;   <https://github.com/RadicalApp/libsignal-protocol-go>
             ;; The first fork:
             ;;   <https://github.com/crossle/libsignal-protocol-go>
             ;;
             ;; It is the second fork as seen in
             ;; <https://pkg.go.dev/go.mau.fi/libsignal>.
             (url "https://github.com/tulir/libsignal-protocol-go")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jwqhaaqjf5fb322karppisbg5s1la459a0cwvhbii899nzyd59k"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "go.mau.fi/libsignal"))
    (propagated-inputs
     (list go-filippo-io-edwards25519
           go-golang-org-x-crypto
           go-google-golang-org-protobuf))
    (home-page "https://go.mau.fi/libsignal")
    (synopsis "Go implementation of the Signal protocol for WhatsApp")
    (description
     "Libsignal-protocol-go is a Go implementation of the Signal Client
Protocol.")
    (license license:gpl3)))

(define-public go-go-step-sm-crypto
  (package
    (name "go-go-step-sm-crypto")
    (version "0.91.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/smallstep/crypto")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12fq0zqhkp5wlmj762mq1afq6q9d6bp5v0j1rs32n0ywcda16fpd"))))
    (build-system go-build-system)
    (arguments
     (list
      #:skip-build? #t
      #:import-path "go.step.sm/crypto"
      #:embed-files
      ;; For go-github-com-go-piv-piv-go-v2.
      #~(list "yubico-ca-1.pem" "yubico-intermediate.pem")
      #:test-flags
      #~(list "-skip" (string-join
                       ;; Test tries to access <https://www.marvell.com>.
                       (list "TestValidateCaviumRoot"
                             ;; XXX: Generated JOSE files are not equal.
                             "TestGenerateDefaultKeyPair/ok")
                       "|"))))
    (native-inputs
     (list go-github-com-stretchr-testify
           go-go-uber-org-mock
           ;; For go-github-com-go-piv-piv-go-v2.
           pkg-config
           pcsc-lite))
    (propagated-inputs
     (list go-cloud-google-com-go-kms
           go-filippo-io-edwards25519
           go-github-com-aws-aws-sdk-go-v2-config
           go-github-com-aws-aws-sdk-go-v2-service-kms
           go-github-com-azure-azure-sdk-for-go-sdk-azcore
           go-github-com-azure-azure-sdk-for-go-sdk-azidentity
           go-github-com-azure-azure-sdk-for-go-sdk-security-keyvault-azkeys
           go-github-com-go-jose-go-jose-v3
           go-github-com-go-piv-piv-go-v2
           go-github-com-google-go-tpm
           go-github-com-google-go-tpm-tools
           go-github-com-googleapis-gax-go-v2
           go-github-com-masterminds-sprig-v3
           go-github-com-peterbourgon-diskv-v3
           go-github-com-pkg-errors
           go-github-com-schollz-jsonstore
           go-github-com-smallstep-go-attestation
           go-github-com-thalesgroup-crypto11
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-golang-org-x-sys
           go-golang-org-x-term
           go-google-golang-org-api
           go-google-golang-org-grpc
           go-google-golang-org-protobuf
           go-modernc-org-sqlite))
    (home-page "https://github.com/smallstep/crypto")
    (synopsis "Collection of miscellaneous Go crypto packages")
    (description
     "This package provides various cryptography Go packages.
@itemize
@item @code{x509util} - utilities to build X.509 certificates based on JSON
templates
@item @code{sshutil} - utilities to build SSH certificates based on JSON
templates
@item @code{keyutil} - utilities to generate cryptographic keys
@item @code{pemutil} - utilities to parse keys and certificates
@item @code{randutil} - methods to generate random strings and salts
@item @code{tlsutil} - utilities to configure tls client and servers
@item @code{jose} - is a wrapper for @code{github.com/go-jose/go-jose/v3} and
implements utilities to parse and generate JWT, JWK and JWKSets
@item @code{x25519} - adds support for X25519 keys and the XEdDSA signature
scheme
@item @code{minica} - implements a simple certificate authority
@item @code{kms} - implements interfaces to perform cryptographic operations
like signing certificates using cloud-based key management systems, PKCS #11
modules, or just a YubiKey or an ssh-agent
@item @code{fingerprint} - provides methods for creating and encoding X.509
certificate, SSH certificate and SSH key fingerprints
@item @code{tpm} - provides an abstraction over and utilities for interacting
with TPMs
@item @code{fipsutil} - reports whether the cryptography libraries are
operating in FIPS 140-3 mode
@end itemize")
    (license license:asl2.0)))

(define-public go-lukechampine-com-blake3
  (package
    (name "go-lukechampine-com-blake3")
    (version "1.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lukechampine/blake3")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yxdwp8dpnnq2wbwsxlkbq570i99sc6781y39czjxi9jh9z5nw55"))))
    (build-system go-build-system)
    (arguments
     '(#:import-path "lukechampine.com/blake3"))
    (propagated-inputs
     (list go-github-com-klauspost-cpuid))
    (home-page "https://pkg.go.dev/lukechampine.com/blake3")
    (synopsis "Implementation of the BLAKE3 cryptographic hash function")
    (description "@code{blake3} implements the BLAKE3 cryptographic hash
function.  In addition to the pure-Go implementation, this package also
contains AVX-512 and AVX2 routines (generated by avo) that greatly increase
performance for large inputs and outputs.")
    (license license:expat)))

(define-public go-software-sslmate-com-src-go-pkcs12
  (package
    (name "go-software-sslmate-com-src-go-pkcs12")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/SSLMate/go-pkcs12")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bmkv9nxflgr5sbizpm737rbarmi8iyxny6pwdmqk0jzrg5ppd85"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "software.sslmate.com/src/go-pkcs12"))
    (propagated-inputs
     (list go-golang-org-x-crypto))
    (home-page "https://github.com/SSLMate/go-pkcs12")
    (synopsis "Encoding and decoding PKCS#12 files")
    (description
     "Package pkcs12 implements some of PKCS#12 (also known as P12 or PFX).
It is intended for decoding DER-encoded P12/PFX files for use with the
@code{crypto/tls} package, and for encoding P12/PFX files for use by legacy
applications which do not support newer formats.  Since PKCS#12 uses weak
encryption primitives, it SHOULD NOT be used for new applications.")
    (license license:bsd-3)))

(define-public go-torproject-org-pluggable-transports-goptlib
  (package
    (name "go-torproject-org-pluggable-transports-goptlib")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
         (url "https://git.torproject.org/pluggable-transports/goptlib")
         (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lh938194hvkf8pqgnxwf6hvjv9rv0j3kasi07r2ckrj8sxzk4jc"))))
    (build-system go-build-system)
    (arguments
     (list
      #:import-path "git.torproject.org/pluggable-transports/goptlib.git"
      #:test-flags #~(list "-vet=off")))
    (home-page "https://gitweb.torproject.org/pluggable-transports/goptlib.git/")
    (synopsis "Go pluggable transports library")
    (description "GoPtLib is a library for writing Tor pluggable transports in
Go.")
    (license license:cc0)))

;;;
;;; Executables:
;;;

(define-public age
  (package/inherit go-filippo-io-age
    (name "age")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _) "filippo.io/age/cmd/...")
       ((#:install-source? _ #t) #f)
       ((#:tests? _ #t) #f)
       ((#:unpack-path _ "") "filippo.io/age")
       ((#:phases phases '%standard-phases)
        #~(modify-phases #$phases
            (add-after 'install 'install-man-pages
              (lambda _
                (let ((man (string-append #$output "/man/man1/")))
                  (install-file "src/filippo.io/age/doc/age.1" man)
                  (install-file "src/filippo.io/age/doc/age-keygen.1" man))))))))
    (native-inputs (package-propagated-inputs go-filippo-io-age))
    (propagated-inputs '())
    (inputs '())
    (description
     (string-append (package-description go-filippo-io-age)
                    "\nThis package provides a command line interface (CLI)
tools."))))

(define-public go-ejson
  (package/inherit go-github-com-shopify-ejson
    (name "go-ejson")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-github-com-shopify-ejson)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/Shopify/ejson/cmd/ejson")
       ((#:unpack-path _ "") "github.com/Shopify/ejson")))
    (native-inputs
     (append
      (package-native-inputs go-github-com-shopify-ejson)
      (package-propagated-inputs go-github-com-shopify-ejson)))
    (propagated-inputs '())))

(define-public go-imohash
  (package/inherit go-github-com-kalafut-imohash
    (name "go-imohash")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-github-com-kalafut-imohash)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/kalafut/imohash/cmd/imosum")
       ((#:unpack-path _ "") "github.com/kalafut/imohash")))
    (native-inputs
     (package-propagated-inputs go-github-com-kalafut-imohash))
    (propagated-inputs '())))

(define-public go-jwker
  (package/inherit go-github-com-jphastings-jwker
    (name "go-jwker")
    (arguments
     (list
      #:tests? #f
      #:install-source? #f
      #:build-flags
      #~(list (string-append "-ldflags=-X main.version="
                             #$(package-version this-package)))
      #:unpack-path "github.com/jphastings/jwker"
      #:import-path "github.com/jphastings/jwker/cmd/jwker"))))

(define-public go-keyring
  (package
    (inherit go-github-com-99designs-keyring)
    (name "go-keyring")
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/99designs/keyring/cmd/keyring"
      #:unpack-path "github.com/99designs/keyring"))
    (description
     (string-append (package-description go-github-com-99designs-keyring)
                    "  This package provides an command line interface (CLI)
tool."))))

(define-public go-obfs4proxy
  (package/inherit go-github-com-operatorfoundation-obfs4
    (name "go-obfs4proxy")
    (arguments
     (substitute-keyword-arguments
         (package-arguments go-github-com-operatorfoundation-obfs4)
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/OperatorFoundation/obfs4/obfs4proxy")
       ((#:unpack-path _ "") "github.com/OperatorFoundation/obfs4")
       ((#:phases phases '%standard-phases)
        #~(modify-phases #$phases
            (add-after 'install 'install-man-pages
              (lambda* (#:key unpack-path #:allow-other-keys)
                (let ((man-out (string-append #$output "/man/man1/"))
                      (man-src (string-append "src/" unpack-path "/doc/obfs4proxy.1")))
                  (install-file man-src man-out))))))))
    (native-inputs (package-propagated-inputs go-github-com-operatorfoundation-obfs4))
    (propagated-inputs '())
    (inputs '())
    (synopsis "Pluggable transport proxy for Tor, implementing obfs4")
    (description
     "obfs4proxy is a tool that attempts to circumvent censorship by
transforming the Tor traffic between the client and the bridge.  This way
censors, who usually monitor traffic between the client and the bridge, will
see innocent-looking transformed traffic instead of the actual Tor
traffic.")))

(define-public ssh-to-pgp
  (package
    (name "ssh-to-pgp")
    (version "1.1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Mic92/ssh-to-pgp")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10n4xggambw3b9nw0qsz36v7xzyvg31s8xqj66j179f78rdclpw7"))))
    (build-system go-build-system)
    (arguments
     (list
      #:install-source? #f
      #:import-path "github.com/Mic92/ssh-to-pgp"
      ;; failed: No secret key
      #:test-flags #~(list "-skip" "TestCli")))
    (native-inputs
     (list gnupg
           go-github-com-protonmail-go-crypto
           go-golang-org-x-crypto))
    (home-page "https://github.com/Mic92/ssh-to-pgp")
    (synopsis "Convert SSH RSA keys to GPG keys")
    (description "This package provides @code{ssh-to-pgp}: a Go command line
+utility to convert SSH RSA keys to GPG keys.")
    (license license:expat)))

(define-public step-ca
  (package/inherit go-github-com-smallstep-certificates
    (name "step-ca")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:import-path _ ) "github.com/smallstep/certificates/cmd/...")
       ((#:install-source? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:tests? _ #t) #f)))
    (native-inputs
     (append
     (package-native-inputs go-github-com-smallstep-certificates)
     (package-propagated-inputs go-github-com-smallstep-certificates)))
    (propagated-inputs '())
    (inputs '())
    (description
     "This package provides a command line tool to set up a local
@acronym{Certificate Authority, CA} service.

Features:

@itemize
@item HTTPS server and client certificates that work in browsers (RFC5280 and
CA/Browser Forum compliance)

@item TLS certificates for DevOps: VMs, containers, APIs, database
connections, Kubernetes pods, etc.

@item SSH certificates for people, in exchange for single sign-on identity
tokens and for hosts, in exchange for cloud instance identity documents

@item ACME server that supports all popular ACME challenge types
@end itemize")))

(define-public zlint
  (package/inherit go-github-com-zmap-zlint-v3
    (name "zlint")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)
       ((#:skip-build? _ #t) #f)
       ((#:install-source? _ #t) #f)
       ((#:import-path _) "github.com/zmap/zlint/v3/cmd/zlint")))
    (native-inputs (package-propagated-inputs go-github-com-zmap-zlint-v3))
    (propagated-inputs '())
    (inputs '())))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above by existing packages with similar
;;; functionality or similar names.
;;;
