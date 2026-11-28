;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2015 Eric Dvorsak <eric@dvorsak.fr>
;;; Copyright © 2015-2025 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2017 Christopher Baines <mail@cbaines.net>
;;; Copyright © 2017 Muriithi Frederick Muriuki <fredmanglis@gmail.com>
;;; Copyright © 2016, 2017 Danny Milosavljevic <dannym+a@scratchpost.org>
;;; Copyright © 2013, 2014, 2015, 2016, 2020, 2023 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2016-2023 Marius Bakke <marius@gnu.org>
;;; Copyright © 2015-2025 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2017, 2021 Roel Janssen <roel@gnu.org>
;;; Copyright © 2016, 2017, 2020 Julien Lepiller <julien@lepiller.eu>
;;; Copyright © 2016, 2017 Nikita <nikita@n0.is>
;;; Copyright © 2014, 2017, 2021 Eric Bavier <bavier@posteo.net>
;;; Copyright © 2014, 2015 Mark H Weaver <mhw@netris.org>
;;; Copyright © 2015 Cyril Roelandt <tipecaml@gmail.com>
;;; Copyright © 2015, 2016, 2017, 2019 Leo Famulari <leo@famulari.name>
;;; Copyright © 2016, 2019, 2022, 2025 Hartmut Goebel <h.goebel@crazy-compilers.com>
;;; Copyright © 2016–2021 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2015, 2017 Ben Woodcroft <donttrustben@gmail.com>
;;; Copyright © 2015, 2016 Christine Lemmer-Webber <cwebber@dustycloud.org>
;;; Copyright © 2017 Adriano Peluso <catonano@gmail.com>
;;; Copyright © 2016 Dylan Jeffers <sapientech@sapientech@openmailbox.org>
;;; Copyright © 2016 David Craven <david@craven.ch>
;;; Copyright © 2017 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2015, 2016 David Thompson <davet@gnu.org>
;;; Copyright © 2017 Mark Meyer <mark@ofosos.org>
;;; Copyright © 2018 Clément Lassieur <clement@lassieur.org>
;;; Copyright © 2018 Tomáš Čech <sleep_walker@gnu.org>
;;; Copyright © 2018, 2019, 2021, 2024 Nicolas Goaziou <mail@nicolasgoaziou.fr>
;;; Copyright © 2018 Mathieu Othacehe <m.othacehe@gmail.com>
;;; Copyright © 2018, 2020, 2021, 2022, 2023 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2018 swedebugia <swedebugia@riseup.net>
;;; Copyright © 2019 Vagrant Cascadian <vagrant@debian.org>
;;; Copyright © 2019, 2023 Brendan Tildesley <mail@brendan.scot>
;;; Copyright © 2019 Pierre Langlois <pierre.langlois@gmx.com>
;;; Copyright © 2019, 2020 Tanguy Le Carrour <tanguy@bioneland.org>
;;; Copyright © 2020 Jakub Kądziołka <kuba@kadziolka.net>
;;; Copyright © 2020 Josh Marshall <josh.marshall@jax.org>
;;; Copyright © 2020 Evan Straw <evan.straw99@gmail.com>
;;; Copyright © 2020 Alexandros Theodotou <alex@zrythm.org>
;;; Copyright © 2020 Holger Peters <holger.peters@posteo.de>
;;; Copyright © 2020 Noisytoot <noisytoot@gmail.com>
;;; Copyright © 2020 Edouard Klein <edk@beaver-labs.com>
;;; Copyright © 2020, 2021, 2022, 2023, 2025 Vinicius Monego <monego@posteo.net>
;;; Copyright © 2020 Konrad Hinsen <konrad.hinsen@fastmail.net>
;;; Copyright © 2020, 2022, 2024 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;; Copyright © 2020 Raghav Gururajan <raghavgururajan@disroot.org>
;;; Copyright © 2021 Ekaitz Zarraga <ekaitz@elenq.tech>
;;; Copyright © 2021 Greg Hogan <code@greghogan.com>
;;; Copyright © 2021 Maxime Devos <maximedevos@telenet.be>
;;; Copyright © 2021 Pradana Aumars <paumars@courrier.dev>
;;; Copyright © 2021, 2022, 2024, 2026 Arun Isaac <arunisaac@systemreboot.net>
;;; Copyright © 2021-2022, 2024-2025 jgart <jgart@dismail.de>
;;; Copyright © 2021 Alice Brenon <alice.brenon@ens-lyon.fr>
;;; Copyright © 2021 Mekeor Melire <mekeor.melire@gmail.com>
;;; Copyright © 2022 John Kehayias <john.kehayias@protonmail.com>
;;; Copyright © 2022 Denis 'GNUtoo' Carikli <GNUtoo@cyberdimension.org>
;;; Copyright © 2022, 2023, 2025 Felix Gruber <felgru@posteo.net>
;;; Copyright © 2022 Peter Polidoro <peter@polidoro.io>
;;; Copyright © 2022 Antero Mejr <antero@mailbox.org>
;;; Copyright © 2022 Luis Henrique Gomes Higino <luishenriquegh2701@gmail.com>
;;; Copyright © 2022, 2025 Nicolas Graves <ngraves@ngraves.fr>
;;; Copyright © 2022 Tomasz Jeneralczyk <tj@schwi.pl>
;;; Copyright © 2022 msimonin <matthieu.simonin@inria.fr>
;;; Copyright © 2022 Michael Rohleder <mike@rohleder.de>
;;; Copyright © 2022 Baptiste Strazzulla <bstrazzull@hotmail.fr>
;;; Copyright © 2023 dan <i@dan.games>
;;; Copyright © 2023 John Kehayias <john.kehayias@protonmail.com>
;;; Copyright © 2023 Juliana Sims <juli@incana.org>
;;; Copyright © 2023 Ivan Vilata-i-Balaguer <ivan@selidor.net>
;;; Copyright © 2024 Fabio Natali <me@fabionatali.com>
;;; Copyright © 2024 Steve George <steve@futurile.net>
;;; Copyright © 2024 Troy Figiel <troy@troyfigiel.com>
;;; Copyright © 2024, 2025 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2024 normally_js <normally_js@posteo.net>
;;; Copyright © 2024 Markku Korkeala <markku.korkeala@iki.fi>
;;; Copyright © 2024 Nguyễn Gia Phong <cnx@loang.net>
;;; Copyright © 2024 Zheng Junjie <873216071@qq.com>
;;; Copyright © 2024 Spencer King <spencer.king@geneoscopy.com>
;;; Copyright © 2024 Attila Lendvai <attila@lendvai.name>
;;; Copyright © 2025 Daniel Ziltener <dziltener@lyrion.ch>
;;; Copyright © 2025 gemmaro <gemmaro.dev@gmail.com>
;;; Copyright © 2025 Sergio Pastor Pérez <sergio.pastorperez@gmail.com>
;;; Copyright © 2025 Jake Forster <jakecameron.forster@gmail.com>
;;; Copyright © 2025 Janneke Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2025 Hugo Buddelmeijer <hugo@buddelmeijer.nl>
;;; Copyright © 2025-2026 Artur Wroblewski <wrobell@riseup.net>
;;; Copyright © 2025, 2026 Allan Adair <allan@adair.no>
;;; Copyright © 2025 Aaron Covrig <aaron.covrig.us@ieee.org>
;;; Copyright © 2026 Daniel Khodabakhsh <d@niel.khodabakh.sh>
;;; Copyright © 2026 mst <mstenek@disroot.org>
;;; Copyright © 2026 Goran Vukoman <g@odyss3us.net>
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

(define-module (gnu packages python-web)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages check)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages django)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages groff)
  #:use-module (gnu packages iso-codes)
  #:use-module (gnu packages libevent)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages libidn)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages lsof)
  #:use-module (gnu packages machine-learning)
  #:use-module (gnu packages node)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages openstack)
  #:use-module (gnu packages pcre)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages protobuf)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-science)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages rdf)
  #:use-module (gnu packages rpc)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sphinx)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages time)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system pyproject)
  #:use-module (guix deprecation)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (srfi srfi-1))

(define-public awscli
  (package
    ;; Note: updating awscli typically requires updating botocore as well.
    (name "awscli")
    (version "1.43.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aws/aws-cli")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1idvcnc6jw7xr1jqpza472ksj3i2kyk0bv8wr7acz3xnba1v8xmi"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 2715 passed, 32 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Complete test suite is huge and compute hungry, run just unit
              ;; tests.
              "--ignore=tests/dependencies"
              "--ignore=tests/functional"
              "--ignore=tests/integration"
              ;; TypeError: 'Mock' object is not subscriptable.
              "-k" "not test_no_groff_or_mandoc_exists")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-reference-to-groff
            (lambda _
              ;; XXX: Consider to use wrap-program instead, it tries to parse
              ;; the PATH.
              (substitute* "awscli/help.py"
                (("if self._exists_on_path\\('groff'\\):") "if 'groff':")
                (("raise ExecutableNotFoundError\\('groff'\\)") "")
                (("cmdline = \\['groff'")
                 (format #f "cmdline = ['~a/bin/groff'"
                         #$(this-package-input "groff-minimal"))))))
          (add-before 'check 'set-environment
            (lambda _
              ;; PermissionError: [Errno 13] Permission denied:
              ;; '/homeless-shelter'
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-pytest
           python-pytest-xdist
           python-setuptools
           python-wheel))
    (inputs
     (list groff-minimal
           python-botocore
           python-colorama
           python-docutils-0.19
           python-pyyaml
           python-rsa-for-awscli-1
           python-s3transfer))
    (home-page "https://aws.amazon.com/cli/")
    (synopsis "Command line client for AWS")
    (description
     "AWS CLI provides a unified command line interface to the Amazon Web
Services (AWS) API.")
    (license license:asl2.0)))

(define-public awscli-2
  (package
    (inherit awscli)
    ;; Note: updating awscli-2 typically requires updating python-awscrt.
    (name "awscli")
    ;; Upstream practices a very rapid (1h-1d) release cycles try to select
    ;; any fresh one compatible with current state of dependencies in Guix.
    (version "2.36.20")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aws/aws-cli")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1hv2zs5pm86b5bd66j2kfb9r8gz13cqnf8x5hmfv0ddszf9vnfgp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; When updating and checking locally be very patient as build phase may
      ;; hang for 6-8 minutes but eventually passes through.
      ;;
      ;; tests: 4189 passed, 1 skipped, 2 warnings
      #:test-flags
      '(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
             ;; Full test suite contains more than 70k tests; ignore network
             ;; dependent, slow and compute intense tests, keep just unit
             ;; tests.
             "--ignore=tests/backends"
             "--ignore=tests/dependencies"
             "--ignore=tests/functional"
             "--ignore=tests/integration"
             "--ignore=tests/unit/botocore"
             ;; Flaky, something to do with PATH disappearing from os.environ?
             ;; Passes when run on its own, so maybe something else is
             ;; modifying this during the test run.
             "--ignore=tests/unit/customizations/emr/test_emr_utils.py"
             ;; TypeError: 'Mock' object is not subscriptable
             "-k" "not test_no_groff_or_mandoc_exists")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'ignore-deprecations
            (lambda _
              (substitute* "pyproject.toml"
                (("\"error::") "\"ignore::"))))
          (add-after 'unpack 'fix-reference-to-groff
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "awscli/help.py"
                (("if self._exists_on_path\\('groff'\\):") "if True:")
                (("cmdline = \\['groff'")
                 (string-append "cmdline = ['"
                                (search-input-file inputs "bin/groff")
                                "'")))))
          (add-before 'check 'pre-check
            (lambda _ (setenv "HOME" "/tmp"))))))
    (inputs
     (list groff
           ;; less
           nss-certs-for-test
           python-awscrt
           python-colorama
           python-dateutil
           python-distro
           python-docutils
           python-jmespath
           python-prompt-toolkit
           python-ruamel.yaml
           python-ruamel.yaml.clib
           python-urllib3
           python-wcwidth))
    (native-inputs
     (list python-flit-core
           python-pytest
           python-pytest-xdist))))

;; XXX: This project missed maintainer upstream, see
;; <https://github.com/joeyespo/grip/issues/387>.
;; Consider to remove if it keeps failing to build.
(define-public grip
  (package
    (name "grip")
    (version "4.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/joeyespo/grip")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vhimd99zw7s1fihwr6yfij6ywahv9gdrfcf5qljvzh75mvzcwh8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; All tests fail requiring network access, ignore the whole file.
      #~(list "--ignore=tests/test_github.py")
      #:phases
      #~(modify-phases %standard-phases
          ;; This fixes the removal of `charset` attribute of requests from
          ;; Werkzeug 2.3.0.
          ;; Fixed in grip's commit <2784eb2c1515f1cdb1554d049d48b3bff0f42085>.
         (add-after 'unpack 'fix-response-encoding
           (lambda _
             (substitute* "grip/app.py"
               (("response.charset")
                "getattr(response, 'charset', 'utf-8')")))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-responses
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-docopt
           python-flask
           python-markdown
           python-path-and-address
           python-pygments
           python-requests))
    (home-page "https://github.com/joeyespo/grip")
    (synopsis "Preview Markdown files using the GitHub API")
    (description
     "Grip is a command-line server application written in Python that uses
the GitHub Markdown API to render a local Markdown file.  The styles and
rendering come directly from GitHub, so you'll know exactly how it will
appear.  Changes you make to the file will be instantly reflected in the
browser without requiring a page refresh.")
    (license license:expat)))

(define-public gunicorn
  (package
    (name "gunicorn")
    (version "26.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gunicorn" version))
       (sha256
        (base32
         "0iw4crlhfvcikh686h35b4hk3j8ix17s0yw6z6rg1gwybn4n9f32"))))
    (outputs '("out" "doc"))
    (build-system pyproject-build-system)
    (arguments
     `(#:test-flags
       ;; Disable the geventlet tests because eventlet uses dnspython, which
       ;; does not work in the build container due to lack of /etc/resolv.conf
       '("--ignore=tests/workers/test_geventlet.py"
         ;; XXX: Probably a bad move but these tests started failing recently,
         ;; and fail on the 26.2.0 (2026-08-24) version.
         "--ignore=tests/dirty/test_multi_app_routing.py"
         "--ignore=tests/dirty/test_per_app_worker_allocation.py"
         "--ignore=tests/test_dirty_app.py"
         "--ignore=tests/test_dirty_integration.py"
         "--ignore=tests/test_dirty_worker.py")
       #:phases (modify-phases %standard-phases
                  ;; XXX: The wrap phase includes native inputs on PYTHONPATH, (see
                  ;; <https://bugs.gnu.org/25235>), leading to an inflated closure
                  ;; size.  Override it to only add the essential entries.
                  (replace 'wrap
                    (lambda* (#:key native-inputs inputs outputs
                              #:allow-other-keys)
                      (let* ((out (assoc-ref outputs "out"))
                             (python (assoc-ref (or native-inputs inputs)
                                                "python"))
                             (sitedir (string-append "/lib/python"
                                                     (python-version python)
                                                     "/site-packages")))
                        (wrap-program (string-append out "/bin/gunicorn")
                          `("PYTHONPATH" ":" prefix
                            ,(map (lambda (output)
                                    (string-append output sitedir))
                                  (list python out))))))))))
    (inputs (list bash-minimal))
    (native-inputs
     (list binutils ;for ctypes.util.find_library()
           python-eventlet
           python-gevent
           python-h2
           python-httpx
           python-packaging
           python-pytest
           python-pytest-asyncio
           python-setuptools
           python-uvloop))
    (home-page "https://gunicorn.org/")
    (synopsis "Python WSGI HTTP Server for UNIX")
    (description
     "Gunicorn ‘Green Unicorn’ is a Python WSGI HTTP
Server for UNIX.  It’s a pre-fork worker model ported from Ruby’s
Unicorn project.  The Gunicorn server is broadly compatible with
various web frameworks, simply implemented, light on server resources,
and fairly speedy.")
    (license license:expat)))

;; break cyclic dependency for python-aiohttp, which depends on gunicorn for
;; its tests
(define-public gunicorn-bootstrap
  (package
    (inherit gunicorn)
    (name "gunicorn")
    (arguments `(#:tests? #f))
    (properties '((hidden? . #t)))
    (native-inputs (list python-setuptools))))

(define-public oauth2ms
  (let ((commit "a1ef0cabfdea57e9309095954b90134604e21c08")
        (revision "0"))
    (package
      (name "oauth2ms")
      (version (git-version "0.0.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/harishkrupo/oauth2ms")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "0dqi6n4npdrvb42r672n4sl1jl8z5lsk554fwiiihpj0faa9dx64"))))
      (build-system copy-build-system)
      (arguments
       (list #:install-plan #~`(("oauth2ms" "bin/oauth2ms")
                                ("." #$(string-append "share/doc/" name "-"
                                                      version "/")
                                 #:include-regexp ("\\.org$")))
             #:phases #~(modify-phases %standard-phases
                          (add-after 'install 'wrap-pythonpath
                            (lambda* (#:key inputs outputs #:allow-other-keys)
                              (let ((path (getenv "GUIX_PYTHONPATH")))
                                (wrap-program (string-append #$output
                                                             "/bin/oauth2ms")
                                              `("GUIX_PYTHONPATH" ":" prefix
                                                (,path)))))))))
      (inputs (list bash-minimal python python-gnupg python-msal python-pyxdg))
      (home-page "https://github.com/harishkrupo/oauth2ms")
      (synopsis "XOAUTH2 compatible Microsoft Office 365 token fetcher")
      (description
       "Oauth2ms can be used to fetch OAuth 2.0 tokens from the Microsoft Identity
endpoint.  Additionally, it can encode the token in the XOAUTH2 format to be
used as authentication in IMAP mail servers.")
      (license license:asl2.0))))

(define-public python-a2wsgi
  (package
    (name "python-a2wsgi")
    (version "1.10.7")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "a2wsgi" version))
              (sha256
               (base32
                "13ikyfmkx7hlrbg5rpcdm6kw4wcsy00giil3f72hpb6sw7vjyinf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-join
                    (list "not test_starlette_stream_response"
                          "test_starlette_base_http_middleware"
                          "test_baize_stream_response"
                          ;; Fails because of harmless whitespace differences.
                          "test_wsgi_post")
                    " and not "))
      #:build-backend "pdm.backend"))
    (native-inputs
     (list python-pdm-backend
           python-pytest
           ;; python-baize ; not packed yet
           python-httpx-bootstrap
           ;; Cycle: python-a2wsgi->python-uvicorn->
           ;; python-httpx->python-starlette->python-a2wsgi
           ;; python-starlette
           python-pytest-asyncio))
    (home-page "https://github.com/abersheeran/a2wsgi")
    (synopsis "Convert WSGI to ASGI or vice versa")
    (description
     "This program converts a WSGI program to an ASGI program or the other
way around.  It depends only on the Python standard library.")
    (license license:asl2.0)))

(define-public python-aioboto3
  (package
    (name "python-aioboto3")
    (version "15.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/terricain/aioboto3")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05644x17f9sl8mv9bp8l0rjcmw5x2ssyd5z1v3xmgcspk5qs6qn8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;XXX: all tests faild
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("aiobotocore\\[boto3\\]==2.25.1")
                 "aiobotocore >= 2.25.1")))))))
    (native-inputs
     (list python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-aiobotocore
           python-aiofiles
           ;; [optional]
           python-boto3
           python-cryptography))
    (home-page "https://github.com/terricain/aioboto3")
    (synopsis "Async boto3 wrapper")
    (description
     "This package is mostly just a wrapper combining the great work of boto3
and aiobotocore.")
    (license license:asl2.0)))

(define-public python-aiobotocore
  (package
    (name "python-aiobotocore")
    (version "3.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "aiobotocore" version))
       (sha256
        (base32 "0bcmnbm30hwaks8l895j8xy08cil0dpjcfpidg2qjawbs4a9s0ra"))))
    (build-system pyproject-build-system)
    (arguments
     ;; TODO: Tests need some setupt, see Makefile.
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-aiohttp
           python-aioitertools
           python-botocore
           python-dateutil
           python-jmespath
           python-multidict
           python-typing-extensions
           python-wrapt))
    (home-page "https://github.com/aio-libs/aiobotocore")
    (synopsis "Async client for AWS services using botocore and aiohttp")
    (description "This package provides an async client for Amazon services
using botocore and aiohttp/asyncio.  This library is a mostly full featured
asynchronous version of botocore.")
    (license license:asl2.0)))

(define-public python-aiocoap
  (package
    (name "python-aiocoap")
    (version "0.4.14")
    (source
     (origin
       (method git-fetch) ; tests miss data and module files in PyPI release
       (uri (git-reference
             (url "https://github.com/chrysn/aiocoap")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yxvcg5llgmccv0a9hfm4nr7zxv9al4wh257m95a06g5c52v6hxz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; OSError: [Errno 98] error while attempting to bind on address ('::1',
      ;; 8683, 0, 0): address already in use
      #~(list "--ignore=tests/test_server.py"
              "-k" (string-join
                    ;; TypeError: can only concatenate str (not "NoneType") to
                    ;; str
                    (list "not test_options"
                          "test_uri_parser"
                          "test_help"    ; returned non-zero exit status 1.
                          "test_routing" ; address already in use
                          "test_tls")
                    " and not "))))
    (native-inputs
     (list openssl ;for tests/test_tls.py
           python-pytest
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list ;; python-cbor-diag
           python-cbor2
           python-cryptography
           ;; python-dtlssocket
           python-filelock
           ;; python-ge25519
           python-pygments
           python-termcolor
           python-websockets))
    (home-page "https://github.com/chrysn/aiocoap")
    (synopsis "Python CoAP library")
    (description
     "The aiocoap package is an implementation of @url{@acronym{CoAP, the
Constrained Application Protocol}, http://coap.space/}.  It facilitates
writing applications that talk to network enabled embedded
@acronym{IoT,Internet of Things} devices.")
    (license license:expat)))

(define-public python-aiodns
  (package
    (name "python-aiodns")
    (version "3.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/saghul/aiodns")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1as7l48962dpk3r4zdsifj761dks5nyr35hxs7m8crvkyb1dg9m9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))                     ;tests require internet access
    (native-inputs
     (list python-pytest python-pytest-asyncio python-setuptools))
    (propagated-inputs (list python-pycares))
    (home-page "https://github.com/saghul/aiodns")
    (synopsis "Simple DNS resolver for asyncio")
    (description
     "@code{aiodns} provides a simple way for doing asynchronous DNS
resolutions with a synchronous looking interface by using
@url{https://github.com/saghul/pycares,pycares}.")
    (license license:expat)))

(define-public python-aioftp
  (package
    (name "python-aioftp")
    (version "0.27.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aio-libs/aioftp")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lshyac5zk1w4x7ygkim3726f8gbkvpvlyiqkn9cs6qjxhxn5bxc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'use-default-asyncio
            ;; async_timeout is deprecated, upstream recommends to use
            ;; asyncio, available since Python 3.11.
            (lambda _
              (substitute* "tests/conftest.py"
                (("async_timeout") "asyncio")))))))
    (native-inputs
     (list python-pytest
           python-pytest-mock
           python-pytest-asyncio
           python-setuptools
           python-siosocks
           python-trustme))
    (home-page "https://aioftp.readthedocs.io/")
    (synopsis "FTP client/server for asyncio in Python")
    (description
     "FTP client and server for asyncio (Python 3) Library implementing FTP
protocol, both client and server for Python asyncio module.

 Supported commands as client: USER, PASS, ACCT, PWD, CWD, CDUP, MKD, RMD,
 MLSD, MLST, RNFR, RNTO, DELE, STOR, APPE, RETR, TYPE, PASV, ABOR, QUIT,
 REST, LIST (as fallback).

 Supported commands as server: USER, PASS, QUIT, PWD, CWD, CDUP, MKD, RMD,
 MLSD, LIST (non-standard), MLST, RNFR, RNTO, DELE, STOR, RETR,
 TYPE (\"I\" and \"A\"), PASV, ABOR, APPE, REST.")
    (license license:asl2.0)))

(define-public python-aiohappyeyeballs
  (package
    (name "python-aiohappyeyeballs")
    (properties '((commit . "cc53cf8a1d31f7b460a0114214aac66956f0e2ed")
                  (revision . "0")))
    (version (git-version "2.6.1"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aio-libs/aiohappyeyeballs")
             (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0nc723f4sxryg5h9z8paysmy9dnqw2jy4srxp9axrxkv9qrawa7n"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-poetry-core
           python-pytest
           python-pytest-asyncio))
    (home-page "https://github.com/aio-libs/aiohappyeyeballs")
    (synopsis "Happy Eyeballs for asyncio")
    (description "This library exists to allow connecting with Happy
Eyeballs (RFC 8305) when you already have a list of @code{addrinfo} and not a
DNS name.")
    (license license:psfl)))

(define-public python-aiohttp
  (package
    (name "python-aiohttp")
    (version "3.14.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aio-libs/aiohttp/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1s5ph4wg7hs2g9lfh4dds8ki63y5jj2kvxf3n27rwq00pxlnlb41"))
       (snippet
        #~(begin
            (use-modules ((guix build utils)))
            (delete-file-recursively "vendor")))))   ;llhttp
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 4260 passed, 91 skipped, 28 xfailed, 2780 warnings, 4 subtests passed
      #:test-flags
      #~(list "-m" "not dev_mode and not autobahn and not internal"
              "--numprocesses" (number->string (parallel-job-count))
              ;; This tests requires the 'proxy.py' module, which is not
              ;; maintained.
              "--ignore=tests/test_proxy_functional.py"
              ;; No benchamrks.
              "--ignore-glob=tests/test_benchmarks_*"
              ;; Failed <class 'aiohttp.http_exceptions.BadHttpMessage'>
              "--ignore=tests/test_http_parser.py"
              ;; ValueError: '~/..' does not exist
              (string-append "--deselect=tests/test_urldispatch.py"
                             "::test_add_static_path_resolution"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-libllhtp-pkgconfig
            (lambda _
              ;; pkg-config can't find the libllhttp library.
              (if (getenv "PKG_CONFIG_PATH")
                  (setenv "PKG_CONFIG_PATH"
                          (string-append
                           #$(this-package-input "llhttp") "/lib/pkgconfig"
                           (getenv "PKG_CONFIG_PATH")))
                  (setenv "PKG_CONFIG_PATH"
                          (string-append
                           #$(this-package-input "llhttp") "/lib/pkgconfig")))))
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (delete-file "pytest.ini")))
          (add-after 'unpack 'fix-tests
            (lambda _
              ;; Make sure the timestamp of this file is > 1990, because a few
              ;; tests like test_static_file_if_modified_since_past_date
              ;; depend on it.
              (let ((late-90s (* 60 60 24 365 30)))
                (utime "tests/data.unknown_mime_type" late-90s late-90s))))
          (add-before 'build 'pre-build
            (lambda _
              (setenv "USE_SYSTEM_DEPS" "true")
              ;; Help setup.py to determine project's root.
              (with-output-to-file ".git"
                (lambda () (display "")))
              (substitute* "Makefile"
                  (("cythonize: .install-cython") "cythonize:"))
              (invoke "make" "cythonize")))
          (add-before 'check 'remove-local-source
            (lambda _
              (delete-file-recursively "aiohttp"))))))
    (native-inputs
     (list gunicorn-bootstrap
           python-freezegun
           python-cython
           python-pkgconfig
           python-pytest
           python-pytest-mock
           python-pytest-xdist
           python-re-assert
           python-setuptools
           python-zlib-ng))
    (inputs
     (list llhttp))
    (propagated-inputs
     (list python-aiohappyeyeballs
           python-aiosignal
           python-attrs
           python-frozenlist
           python-multidict
           python-propcache
           python-yarl
           ;; [optional]
           python-aiodns
           python-backports-zstd        ;Python version < 3.14
           python-brotli))
    (home-page "https://github.com/aio-libs/aiohttp/")
    (synopsis "Async HTTP client/server framework (asyncio)")
    (description "@code{aiohttp} is an asynchronous HTTP client/server
framework.

Its main features are:
@itemize
@item Supports both client and server side of HTTP protocol.
@item Supports both client and server Web-Sockets out-of-the-box without the
Callback Hell.
@item Web-server has middlewares and pluggable routing.
@end itemize")
    (license license:asl2.0)))

(define-public python-aiohttp-client-cache
  (package
    (name "python-aiohttp-client-cache")
    (version "0.14.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/requests-cache/aiohttp-client-cache")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "13xbmjjvcbzh3yh5z92mc0gwicwfjfq2av5jbqv09sbfzhggs92y"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--ignore=test/integration/")))
    (native-inputs
     (list python-brotli
           python-faker
           python-hatchling
           python-pytest
           python-pytest-aiohttp
           python-pytest-asyncio
           python-types-aiofiles))
    (propagated-inputs
     (list python-aiohttp
           python-attrs
           python-itsdangerous
           python-url-normalize
           ;; [optional]
           python-aioboto3
           python-aiobotocore
           python-aiofiles
           python-aiosqlite
           python-pymongo
           python-redis))
    (home-page "https://github.com/requests-cache/aiohttp-client-cache")
    (synopsis "Persistent cache for aiohttp requests")
    (description
     "This package is an asynchronous persistent caching library specifically
designed for @samp{aiohttp} requests in Python.  With support for various
storage backends, it offers flexibility in how and where the cache is stored.
Please note that MongoDB and DynamoDB backends are not currently supported due
to the absence of the @samp{motor} and @samp{aioboto3} package dependencies.")
    (license license:expat)))

(define-public python-aiohttp-cors
  (package
    (name "python-aiohttp-cors")
    (version "0.8.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "aiohttp_cors" version))
       (sha256
        (base32 "00qlzc2y65bkl1a5f5v83mmjlrhzmx3a2ngq2pm3jjdnhk5zkb6c"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f)) ; network access is required to run tests
    (native-inputs
     (list python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-aiohttp))
    (home-page "https://github.com/aio-libs/aiohttp-cors")
    (synopsis "CORS support for aiohttp")
    (description
     "This library implements @acronym{CORS, Cross Origin Resource Sharing}
support for aiohttp asyncio-powered asynchronous HTTP server.")
    (license license:asl2.0)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-aiohttp-minimal
  (package/inherit python-aiohttp
    (name "python-aiohttp-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-cython
           python-pkgconfig
           python-setuptools
           python-zlib-ng))
    (inputs
     (list llhttp))
    (propagated-inputs
     (list python-aiohappyeyeballs
           python-aiosignal
           python-attrs
           python-frozenlist
           python-multidict
           python-propcache
           python-yarl))))

(define-public python-aiohttp-oauthlib
  (package
    (name "python-aiohttp-oauthlib")
    (version "0.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "aiohttp-oauthlib" version))
       (sha256
        (base32 "1dwk0gby27xm7384qyz2p7zw9dqhjx7m8fhfk172w36xknjx2g49"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ; none included
    (propagated-inputs (list python-aiohttp python-oauthlib))
    (native-inputs (list python-setuptools python-setuptools-scm))
    (home-page "https://git.sr.ht/~whynothugo/aiohttp-oauthlib")
    (synopsis "OAuthlib authentication support for aiohttp")
    (description "Aiohttp-oauthlib uses the Python aiohttp and OAuthlib libraries to
provide an easy-to-use Python interface for building OAuth1 and OAuth2 clients.")
    (license license:isc)))

(define-public python-aiohttp-retry
  (package
    (name "python-aiohttp-retry")
    (version "2.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/inyutin/aiohttp_retry")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0r5lxnxc4s8js7l86pfmdxl455v9lg3m41nz6m1xg4kwwf6j0bpi"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-aiohttp
           python-setuptools))
    (propagated-inputs
     (list python-aiohttp))
    (home-page "https://github.com/inyutin/aiohttp_retry")
    (synopsis "Simple retry client for aiohttp")
    (description
     "This package implements @code{RetryClient} for @code{aiohttp} to retry
connection to provided endpoint with timeouts logic or use:

@itemize
@item @code{ExponentialRetry} with exponential backoff
@item @code{RandomRetry} for random backoff
@item @code{ListRetry} with backoff you predefine by list
@item @code{FibonacciRetry} with backoff that looks like fibonacci sequence
@item @code{JitterRetry} exponential retry with a bit of randomness
@end itemize")
    (license license:expat)))

(define-public python-aiohttp-socks
  (package
    (name "python-aiohttp-socks")
    (version "0.10.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "aiohttp_socks" version))
       (sha256
        (base32
         "0s70jpcr9wc8ld2v1w309cz7r8mm2bipf6zbkdqqaa0z0pwf3wj9"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #false)) ;none included
    (propagated-inputs
     (list python-aiohttp python-socks))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/romis2012/aiohttp-socks")
    (synopsis "SOCKS proxy connector for aiohttp")
    (description "This package provides a SOCKS proxy connector for
aiohttp.  It supports SOCKS4(a) and SOCKS5.")
    (license license:asl2.0)))

(define-public python-aioitertools
  (package
    (name "python-aioitertools")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "aioitertools" version))
       (sha256
        (base32 "0syxv2r90d6410hc68jxhk610pdgx19n1n5rc7shaxxv9xdhbaf2"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'custom
           #:test-flags #~(list "-m" "aioitertools.tests")))
    (native-inputs
     (list python-flit-core))
    (home-page "https://pypi.org/project/aioitertools/")
    (synopsis "Itertools and builtins for AsyncIO and mixed iterables")
    (description
     "This package provides an implementation of itertools, builtins, and more
for AsyncIO and mixed-type iterables.")
    (license license:expat)))

(define-public python-aioquic
  (package
    (name "python-aioquic")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aiortc/aioquic")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dyzh8xipxbd7fcykfz8g5bgri38prwg050szqawq2p0pg538dgb"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-setuptools))
    (inputs
     (list openssl))
    (propagated-inputs
     (list python-certifi
           python-cryptography
           python-pylsqpack
           python-pyopenssl
           python-service-identity))
    (home-page "https://github.com/aiortc/aioquic")
    (synopsis "QUIC and HTTP3 implementation in Python")
    (description
     "@code{aioquic} is a library for the QUIC network protocol in Python.
It features a minimal TLS 1.3 implementation, a QUIC stack and an HTTP/3 stack.")
    (license license:bsd-3)))

(define-public python-aiorpcx
  (package
    (name "python-aiorpcx")
    (version "0.25.0")
    (source
     (origin
       (method git-fetch)
       ;; PyPI misses the util.py file used for tests.
       (uri (git-reference
              (url "https://github.com/kyuupichan/aiorpcX")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0sn4xxlpy0kb5b25bqrjzh2m6bskdyydc6cq8bigb7g5dacksn4q"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; This test opens a remote connection.
      #~(list "-k" "not test_create_connection_resolve_good")))
    (native-inputs (list python-pytest
                         python-pytest-asyncio-0.26
                         python-setuptools))
    (propagated-inputs
     (list python-attrs python-websockets))
    (home-page "https://github.com/kyuupichan/aiorpcX")
    (synopsis "Generic asyncio RPC implementation")
    (description
     "The aiorpcX library is a generic asyncio implementation of RPC suitable
for an application that is a client, server or both.

The package includes a module with full coverage of JSON RPC versions 1.0 and
2.0, JSON RPC protocol auto-detection, and arbitrary message framing.  It also
comes with a SOCKS proxy client.")
    (license (list license:expat license:bsd-2))))

(define-public python-aiosignal
  (package
    (name "python-aiosignal")
    (version "1.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "aiosignal" version))
       (sha256
        (base32 "1isin9bp256scp59lbr35h48nw5p5i84b6f9kh1c50w08vcyqzpl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'avoid-pytest-cov-preload
            (lambda _
              (substitute* "pytest.ini"
                (("-p pytest_cov") "")))))))
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-setuptools))
    (propagated-inputs
     (list python-frozenlist))
    (home-page "https://github.com/aio-libs/aiosignal")
    (synopsis "Callback manager for Python @code{asyncio} projects")
    (description "This Python module provides @code{Signal}, an abstraction to
register asynchronous callbacks.  The @code{Signal} abstraction can be used
for adding, removing and dropping callbacks.")
    (license license:asl2.0)))

(define-public python-aiostream
  (package
    (name "python-aiostream")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)        ;no tests in PyPI archive
       (uri (git-reference
              (url "https://github.com/vxgmichel/aiostream")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wf89l9f0ivlv796pklpgykx6j6ksfqrmvzikd8w5j6ldln7bv50"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-pytest-asyncio python-setuptools))
    (propagated-inputs
     (list python-typing-extensions))
    (home-page "https://github.com/vxgmichel/aiostream")
    (synopsis "Generator-based operators for asynchronous iteration")
    (description "@code{aiostream} provides a collection of stream operators that can
be combined to create asynchronous pipelines of operations.  It can be seen as an
asynchronous version of @code{itertools}, although some aspects are slightly
different. All the provided operators return a unified interface called a stream.  A
stream is an enhanced asynchronous iterable.")
    (license license:gpl3)))

(define-public python-ajsonrpc
  (package
    (name "python-ajsonrpc")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pavlov99/ajsonrpc")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0c7jxfkv5q2m95j54dn650gcvdbpag2qcki7phvmrwsgb36w09kd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-version
            (lambda _
              (substitute* "ajsonrpc/__init__.py"
               (("^__version__ = .*")
                (string-append "__version__ = \"" #$version "\"\n"))))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-quart
           python-sanic
           python-tornado))
    (home-page "https://github.com/pavlov99/ajsonrpc")
    (synopsis "Async JSON-RPC 2.0 protocol and server")
    (description
     "This package provides a Python JSON-RPC 2.0 protocol and server powered
by asyncio.")
    (license license:expat)))

(define-public python-alpaca-py
  (package
    (name "python-alpaca-py")
    (version "0.43.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/alpacahq/alpaca-py")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kiq8b1v58yj7fypmnfn4mij1n96ym1i9lxsd4gmbv0cgpn10nqv"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-poetry-core
           python-poetry-dynamic-versioning
           python-pytest
           python-pytest-asyncio
           python-requests-mock))
    (propagated-inputs
     (list python-msgpack
           python-pandas
           python-pydantic
           python-pytz
           python-requests
           python-sseclient-py
           python-websockets))
    (home-page "https://alpaca.markets/sdks/python/")
    (synopsis "Alpaca API official Python SDK")
    (description
     "Alpaca-py provides an interface to REST, WebSocket and SSE endpoints
that allow interaction with the @url{https://alpaca.markets/, Alpaca} API.")
    (license license:asl2.0)))

(define-public python-anaconda-client
  (package
    (name "python-anaconda-client")
    (version "1.13.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Anaconda-Platform/anaconda-client")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06nn3cwhrrajsbn9pils2539lzplfnyhn9java3xrpm3ksxq9g72"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--deselect=tests/utils/test_conda.py::test_find_conda"
              "--deselect=tests/utils/test_conda.py::test_conda_vars")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (substitute* "setup.cfg"
                (("addopts=.*") "addopts=\n")))))))
    (native-inputs
     (list python-freezegun
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-anaconda-cli-base
           python-conda-package-handling
           python-conda-package-streaming
           python-dateutil
           python-defusedxml
           python-nbformat
           python-pillow
           python-platformdirs
           python-pytz
           python-pyyaml
           python-requests
           python-requests-toolbelt
           python-setuptools
           python-tqdm
           python-urllib3))
    (home-page "https://github.com/Anaconda-Platform/anaconda-client")
    (synopsis "Anaconda Cloud command line client library")
    (description
     "Anaconda Cloud command line client library provides an interface to
Anaconda Cloud.  Anaconda Cloud is useful for sharing packages, notebooks and
environments.")
    (license license:bsd-3)))

(define-public python-apiron
  (package
    (name "python-apiron")
    (version "5.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "apiron" version))
       (sha256
        (base32 "1qwbqn47sf0aqznj1snbv37v8ijx476qqkjf5l9pac7xjkxsr8qk"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags '(list "-k" "not test_call")))
    (propagated-inputs
     (list python-requests))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (home-page "https://github.com/ithaka/apiron")
    (synopsis "Python wrapper for interacting with RESTful APIs")
    (description
     "@code{apiron} provides a declarative, structured configuration of
services and endpoints with a unified interface for interacting with RESTful
APIs.")
    (license license:expat)))

(define-public python-apprise
  (package
    (name "python-apprise")
    (version "1.9.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "apprise" version))
       (sha256
        (base32 "126951n9lnlqrw5lbsvs9xs7jzg33bqqxm7cfnqag2csw6p24ca8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; These tests used to be ran with --numprocesses, but that seems to have
      ;; made them non-deterministic.
      #:test-flags
      #~(list "--ignore=tests/test_plugin_macosx.py"
              "-k" "not test_plugin_glib_send_raises_generic")))
    (native-inputs
     (list python-babel
           python-pytest
           python-pytest-mock
           python-setuptools))
    (propagated-inputs
     (list python-certifi
           python-click
           python-markdown
           python-pygobject
           python-pyyaml
           python-requests
           python-requests-oauthlib))
    (home-page "https://github.com/caronc/apprise")
    (synopsis "Push notification library")
    (description
     "Apprise is a Python library that allows sending push notifications to a
broad range of notification services, such as Telegram, Discord, Slack, Amazon
SNS, Gotify, etc.")
    (license license:bsd-2)))

(define-public python-arxiv
  (package
    (name "python-arxiv")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lukasschwab/arxiv.py")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13363igvv3q5aj04jcrrc0cfliinlk8js84h2a9xhpwizsq96l4j"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags
           #~(list "-k" ;to skip intenet connection tests
                   (string-append "not (TestAPIBugs "
                                  "or TestClient "
                                  "or TestResult "
                                  "or TestDownload)"))
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'relax-dependencies
                 (lambda _
                   (substitute* "pyproject.toml"
                     ;; pyproject.toml wants 6.10, guix has 6.02, seems fine
                     (("\"lxml.*\"") "\"lxml\"")
                     ;; artificial capped at <2.34 by dependabot
                     (("\"requests.*\"") "\"requests\"")))))))
    (native-inputs
     (list python-pytest
           python-hatch-vcs
           python-hatchling))
    (propagated-inputs
     (list python-feedparser
           python-lxml
           python-requests))
    (home-page "https://github.com/lukasschwab/arxiv.py")
    (synopsis "Python wrapper for the arXiv API")
    (description "Python wrapper for the @code{arXiv} API.")
    (license license:expat)))

(define-public python-asgi-csrf
  (package
    (name "python-asgi-csrf")
    (version "0.11")
    (source (origin
              (method git-fetch)        ;for tests
              (uri (git-reference
                    (url "https://github.com/simonw/asgi-csrf")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1dn9v47z2b599cnwahxvzsll2w28940ycgh5skxgq04vcqqssf29"))
              (patches
               (search-patches "python-asgi-csrf-fix-formparser.patch"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-itsdangerous python-multipart))
    (native-inputs (list python-asgi-lifespan
                         python-httpx
                         python-pytest
                         python-pytest-asyncio
                         python-starlette
                         python-setuptools
                         python-wheel))
    (home-page "https://github.com/simonw/asgi-csrf")
    (synopsis "ASGI middleware for protecting against CSRF attacks")
    (description "This Asynchronous Server Gateway Interface (ASGI)
middleware protects against Cross-site request forgery (CSRF) attacks.
It implements the Double Submit Cookie pattern, where a cookie is set
that is then compared to a @code{csrftoken} hidden form field or a
@code{x-csrftoken} HTTP header.")
    (license license:asl2.0)))

(define-public python-asgi-lifespan
  (package
    (name "python-asgi-lifespan")
    ;; 2.1.0 (2023-03-28); to get fix for httpx.
    (properties '((commit . "8591cb106849c73e3080e6c689e8c22b70fd863f")
                  (revision . "0")))
    (version (git-version "2.1.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/florimondmanca/asgi-lifespan")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jhd9zg96vplnw3l11m00gkf19mmawjdn957bzh2bzv58h9jqrsx"))))
    (build-system pyproject-build-system)
    (arguments
     ;; Projects has no updates for 3y, 22 tests failed 9 passed.
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs (list python-sniffio))
    (home-page "https://github.com/florimondmanca/asgi-lifespan")
    (synopsis "Programmatic startup/shutdown of ASGI apps")
    (description "Programmatically send startup/shutdown lifespan events
into Asynchronous Server Gateway Interface (ASGI) applications.  When
used in combination with an ASGI-capable HTTP client such as HTTPX, this
allows mocking or testing ASGI applications without having to spin up an
ASGI server.")
    (license license:expat)))

(define-public python-asgiref
  (package
    (name "python-asgiref")
    (version "3.11.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/django/asgiref/")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19l03mx81dqhnnqa98073x1q243ndlknax0kva7azr9g12ixl69j"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-setuptools))
    (home-page "https://github.com/django/asgiref/")
    (synopsis "ASGI specs, helper code, and adapters")
    (description
     "ASGI is a standard for Python asynchronous web apps and servers to
communicate with each other, and positioned as an asynchronous successor to
WSGI.  This package includes libraries for implementing ASGI servers.")
    (license license:bsd-3)))

(define-public python-asyncer
  (package
    (name "python-asyncer")
    (version "0.0.17")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fastapi/asyncer")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1f4ids6sxwmz89yj98z0qc4qvfkklh0psbxv5px39k807g9aq7p2"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pdm-backend
           python-pytest))
    (propagated-inputs
     (list python-anyio
           python-sniffio
           python-typing-extensions))
    (home-page "https://asyncer.tiangolo.com/")
    (synopsis "Asyncer, async and await, focused on developer experience")
    (description
     "Asyncer is a small library built on top of
@url{https://anyio.readthedocs.io/en/stable/, AnyIO}.

The main goal of Asyncer is to improve developer experience by providing
better support for autocompletion and inline errors in the editor, and more
certainty that the code is bug-free by providing better support for type
checking tools like mypy.")
    (license license:expat)))

(define-public python-asyncudp
  (package
    (name "python-asyncudp")
    (version "0.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/eerimoq/asyncudp")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i2s8mmmggzq6vk5aldz3g85jnqfbgxfqi60wl58jpn2lbr8fqlr"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page (git-reference-url (origin-uri source)))
    (synopsis "High level UDP sockets for asyncio")
    (description
     "This package provides a Python library offering high level UDP sockets
for asyncio.  Import it alongside asyncio and use its API to send and receive
UDP packets.")
    (license license:expat)))

(define-public python-authlib
  (package
    (name "python-authlib")
    (version "1.6.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/authlib/authlib")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vh1kvmipxa8xp3x5jwqg1gzy4zac2skfj1mv5698jsmfzs2zd8w"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; httpx2 has succeed httpx in authlib 1.8.0 (2026-08-30) which requires
      ;; cryptography >= 45.0.1; leave it for the next python-team cycle and
      ;; ignore httpx tests for now.
      #~(list "--ignore=tests/clients/test_httpx/")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "DJANGO_SETTINGS_MODULE" "tests.django_settings"))))))
    (propagated-inputs
     (list python-cryptography
           ;; [optional]
           python-anyio
           python-asgiref
           python-cachelib
           python-django
           python-flask
           python-flask-sqlalchemy
           python-httpx
           python-requests
           python-starlette))
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-pytest-django
           python-setuptools))
    (home-page "https://authlib.org/")
    (synopsis "Build OAuth and OpenID Connect servers and clients")
    (description
     "This is a Python library for building OAuth and OpenID Connect servers
and clients.")
    (license license:bsd-3)))

(define-public python-autobahn
  (package
    (name "python-autobahn")
    (version "25.11.1")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "autobahn" version))
        (sha256
         (base32
          "1w9wyyqzg1dil8jsjm08n2pnk6jws87scli932drhghcr2f2prjj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; The tests fail to run:
      ;; https://github.com/crossbario/autobahn-python/issues/1117
      #:tests? #f
      #:phases #~(modify-phases %standard-phases
                   (add-after 'unpack 'relax-zope-interface
                     (lambda _
                       ;; python-zope-interface is a world rebuild package
                       ;; and our one-digit lower minor version seems to be
                       ;; fine.
                       (substitute* "setup.py"
                         (("zope.interface>=5.2.0")
                          "zope.interface>=5.1.0"))))
                   (add-after 'unpack 'strip-xbr
                     (lambda _
                       ;; Strip new XBR feature which isn't available in Guix.
                       (setenv "AUTOBAHN_STRIP_XBR" "1"))))))
    (native-inputs (list python-setuptools python-wheel))
    (propagated-inputs (list python-cbor2
                             python-cryptography
                             python-hyperlink
                             python-msgpack
                             python-py-ubjson
                             python-twisted
                             python-txaio
                             python-ujson))
    (home-page "https://github.com/crossbario/autobahn-python/")
    (synopsis "Web Application Messaging Protocol implementation")
    (description "This package provides an implementation of the @dfn{Web Application
Messaging Protocol} (WAMP).  WAMP connects components in distributed
applications using Publish and Subscribe (PubSub) and routed Remote Procedure
Calls (rRPC).  It is ideal for distributed, multi-client and server applications
such as IoT applications or multi-user database-driven business applications.")
    (license license:expat)))

(define-public python-aws-sam-translator
  (package
    (name "python-aws-sam-translator")
    (version "1.107.0")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
             (url "https://github.com/aws/serverless-application-model")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bx9ha9k6zx6gl1hsgm6cpq4xrfn604v2g1d5dh2d5zq0463gwfq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              "--ignore=tests/bin/test_public_interface.py"
              "tests")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "AWS_DEFAULT_REGION" "eu-west-3"))))))
    (native-inputs
     (list python-pytest
           python-pytest-rerunfailures
           python-pytest-xdist
           python-parameterized
           python-pyyaml
           python-setuptools))
    (propagated-inputs
     (list python-boto3
           python-jsonschema
           python-pydantic
           python-typing-extensions))
    (home-page "https://github.com/aws/serverless-application-model")
    (synopsis "Transform AWS SAM templates into AWS CloudFormation templates")
    (description
     "AWS SAM Translator is a library that transform @dfn{Serverless Application
Model} (SAM) templates into AWS CloudFormation templates.")
    (license license:asl2.0)))

(define-public python-aws-xray-sdk
  (package
    (name "python-aws-xray-sdk")
    (version "2.14.0")
    (home-page "https://github.com/aws/aws-xray-sdk-python")
    (source (origin
              (method git-fetch)
              (uri (git-reference (url home-page) (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0khm86218rfjmgfw0azk7gnq6y9gkj95i0i30wa5v2li1z4z8qxd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      '(list ;; Tries to connect to external network resources
             "--ignore=tests/ext/aiohttp/test_client.py"
             "--ignore=tests/ext/httplib/test_httplib.py"
             "--ignore=tests/ext/httpx"
             "--ignore=tests/ext/requests/test_requests.py"
             ;; TODO: How to configure Django for these tests?
             "--ignore=tests/ext/django"
             ;; These tests require packages not yet in Guix.
             "--ignore=tests/ext/aiobotocore/test_aiobotocore.py"
             "--ignore=tests/ext/aiohttp/test_middleware.py"
             "--ignore=tests/ext/pg8000/test_pg8000.py"
             "--ignore=tests/ext/psycopg2/test_psycopg2.py"
             "--ignore=tests/ext/pymysql/test_pymysql.py"
             "--ignore=tests/ext/pynamodb/test_pynamodb.py"
             "--ignore=tests/ext/sqlalchemy_core/test_postgres.py"
             "--ignore=tests/ext/sqlalchemy_core/test_dburl.py"
             "--ignore=tests/test_async_recorder.py"
             ;; FIXME: module 'sqlalchemy.orm' has no attribute 'DeclarativeBase'.
             "--ignore-glob=tests/ext/sqlalchemy*"
             "--ignore=tests/ext/flask_sqlalchemy/test_query.py"
             ;; FIXME: Why is this failing?
             "--ignore=tests/test_patcher.py"
             "--ignore=tests/test_lambda_context.py")
      #:phases
      '(modify-phases %standard-phases
         (add-before 'check 'pre-check
           (lambda _
             ;; Allow "import tests.utils" to work as expected.
             (setenv "PYTHONPATH" (getcwd)))))))
    (native-inputs
     (list ;; These are required for the test suite.
           python-aiohttp
           python-bottle
           python-flask
           python-flask-sqlalchemy
           python-httpx
           python-mock
           python-pymysql
           python-pytest
           python-pytest-asyncio-0.26
           python-pytest-benchmark
           python-setuptools
           python-sqlalchemy
           python-webtest))
    (propagated-inputs
     (list python-botocore
           python-jsonpickle
           python-requests
           python-wrapt))
    (synopsis "Profile applications on AWS X-Ray")
    (description
     "The AWS X-Ray SDK for Python enables Python developers to record and
emit information from within their applications to the AWS X-Ray service.")
    (license license:asl2.0)))

(define-public python-awscrt
  (package
    (name "python-awscrt")
    (version "0.36.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "awscrt" version))
       (sha256
        (base32 "0jh6niq9kgv0canm11ad8zibywwirdfxg4bqyd8jhaiv3x39h8dd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'unittest
      #:test-flags #~(list "discover" "--verbose")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-broken-tests
            (lambda _
              ;; Disable broken tests. These tests fail because they depend on
              ;; specific DNS configuration and/or AWS credentials, which isn't
              ;; available in this context.
              (substitute* "test/test_auth.py"
                (("def test_default_provider")
                 "def _test_default_provider"))
              (substitute* "test/test_aiohttp_client.py"
                (("def test_h2_remote_end_stream_ordering")
                 "def _test_h2_remote_end_stream_ordering")
                (("def test_cross_thread_http2_client")
                 "def _test_cross_thread_http2_client")
                (("def test_h2_client")
                 "def _test_h2_client")
                (("def test_h2_manual_write_exception")
                 "def _test_h2_manual_write_exception"))
              (substitute* "test/test_http_client.py"
                (("def test_h2_client")
                 "def _test_h2_client")
                (("def test_h2_remote_end_stream_ordering")
                 "def _test_h2_remote_end_stream_ordering")
                (("def test_h2_manual_write_exception")
                 "def _test_h2_manual_write_exception"))
              (substitute* "test/test_s3.py"
                (("def test_sanity")
                 "def _test_sanity")
                (("def test_sanity_secure")
                 "def _test_sanity_secure")
                (("def test_wait_shutdown")
                 "def _test_wait_shutdown"))
              (substitute* "test/test_io.py"
                ;; This test seems specifically broken. It waits for a shutdown event
                ;; from a group of singletons that will never occur because several of
                ;; the singleton references are held beyond the lifetime of this test.
                (("def test_shutdown_complete_singleton")
                 "def _test_shutdown_complete_singleton"))))
          (add-after 'unpack 'override-cert-bundle-location
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((bundle (search-input-file inputs
                                               "/etc/ssl/certs/ca-certificates.crt")))
                (setenv "SSL_CERT_FILE" bundle)
                (substitute* "awscrt/io.py"
                  (("( +)opt = TlsContextOptions\\(\\)" m indent)
                   (string-append m "\n"
                                  indent "import os\n"
                                  indent "\
opt.override_default_trust_store_from_path(None, os.getenv('SSL_CERT_FILE')) if os.getenv('SSL_CERT_FILE') else None\n"))
                  (("^( +)self\\.no_certificate_revocation = False" all indent)
                   (string-append all "\n"
                                  indent "import os as _os\n"
                                  indent "_ca_file = _os.environ.get('SSL_CERT_FILE')\n"
                                  indent "if _ca_file:\n"
                                  indent "    self.override_default_trust_store(_read_binary_file(_ca_file))\n")))
                (substitute* "test/appexit_http.py"
                  (("( +)tls_ctx_opt = awscrt.io.TlsContextOptions.*" m indent)
                   (string-append m indent
                                  "tls_ctx_opt.override_default_trust_store_from_path(None, '"
                                  bundle "')\n")))
                (substitute* "test/test_io.py"
                  (("( +)opt = TlsContextOptions\\(\\).*" m indent)
                   (string-append m indent
                                  "opt.override_default_trust_store_from_path(None, '"
                                  bundle "')\n"))))))
          (add-after 'unpack 'use-system-libraries
            (lambda _
              (setenv "AWS_CRT_BUILD_USE_SYSTEM_LIBCRYPTO" "1"))))))
    (inputs (list openssl))
    (native-inputs (list cmake-minimal
                         nss-certs-for-test
                         python-boto3
                         python-setuptools
                         python-websockets
                         python-h2))
    (home-page "https://github.com/awslabs/aws-crt-python")
    (synopsis "Common runtime for AWS Python projects")
    (description
     "This package provides a common runtime for AWS Python projects.")
    (license license:asl2.0)))

(define-public python-azure-common
  (package
    (name "python-azure-common")
    (version "1.1.28")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "azure-common" version ".zip"))
       (sha256
        (base32 "18q4cy1xl2zly3rk7a1sc14w932x59r8c9j4d8dnlsz32hrcvh2a"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))         ;no tests in PyPI archive
    (propagated-inputs (list python-azure-nspkg))
    (native-inputs (list python-setuptools unzip))
    (home-page "https://github.com/Azure/azure-sdk-for-python")
    (synopsis "Microsoft Azure Client library for Python")
    (description "This package provides the Microsoft Azure Client library for
Python.")
    (license license:expat)))

(define-public python-azure-core
  (package
    (name "python-azure-core")
    (version "1.32.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "azure_core" version))
       (sha256
        (base32 "1r9hqyqr5fxiiai0irr0n98gwgzj5f8y46vc1yci9bidddfw7cr2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      `(list ;; This fails because devtools_testutils doesn't exist.
        "--ignore=tests/test_connection_string_parsing.py"
        ;; These all need network access.
        "--ignore=samples"
        "--ignore=tests/async_tests/test_streaming_async.py"
        "--ignore=tests/test_streaming.py"
        "-m" "not asyncio and not live_test_only"
        "-k" ,(string-append
               "not test_decompress_plain_no_header"
               " and not test_compress_plain_no_header"
               " and not test_decompress_compressed_no_header"
               " and not test_requests_socket_timeout"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'add-test-pythonpath
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "PYTHONPATH"
                        (string-append
                         (getcwd) "/tests/testserver_tests/coretestserver:"
                         (getenv "GUIX_PYTHONPATH")))))))))
    (propagated-inputs
     (list python-aiohttp
           python-requests
           python-six
           python-typing-extensions))
    (native-inputs
     (list python-flask
           python-pytest-8
           python-pytest-aiohttp
           python-pytest-asyncio
           python-pytest-trio
           python-setuptools
           python-wheel))
    (home-page "https://github.com/Azure/azure-sdk-for-python")
    (synopsis "Microsoft Azure Core library for Python")
    (description "This package provides the Microsoft Azure Core library for
Python.")
    (license license:expat)))

(define-public python-azure-nspkg
  (package
    (name "python-azure-nspkg")
    (version "3.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "azure-nspkg" version ".zip"))
       (sha256
        (base32
         "1l4xwdh0fcnvrv0mzig4g2kgqkfbsy64zjm1ggc6grk3mykcxlz7"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ;no tests in package
    (native-inputs (list unzip python-setuptools))
    (home-page "https://github.com/Azure/azure-sdk-for-python")
    (synopsis "Azure namespace internals")
    (description
     "This package is an internal Azure namespace package.")
    (license license:expat)))

(define-public python-azure-storage-blob
  (package
    (name "python-azure-storage-blob")
    (version "12.27.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "azure_storage_blob" version))
       (sha256
        (base32 "16nb17f6bi0k53qlxybwqxdld3nj742hmsk4qcq3jwka5b6y5s4r"))))
    (build-system pyproject-build-system)
    (arguments
    ;; XXX: devtools_testutils is not provided as a proper package on PyPI,
    ;; Git does not contains setup.py, setup.cfg or pyproject.toml which makes
    ;; it hard to package in Guix.
    ;; <https://raw.githubusercontent.com/Azure/azure-sdk-for-python/refs/
    ;; heads/main/tools/azure-sdk-tools/devtools_testutils/README.md>.
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-azure-core
           python-cryptography
           python-isodate
           python-typing-extensions))
    (home-page "https://github.com/Azure/azure-sdk-for-python/")
    (synopsis "Microsoft Azure Blob Storage client library for Python")
    (description "This package provides the Microsoft Azure Blob Storage
Client Library for Python.")
    (license license:expat)))

(define-public python-azure-storage-file-datalake
  (package
    (name "python-azure-storage-file-datalake")
    (version "12.22.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "azure_storage_file_datalake" version))
       (sha256
        (base32 "0xxg94684b630p8jrz38sg7mdcwp1wa0p5di27mswyrjycshvvcs"))))
    (build-system pyproject-build-system)
    (arguments
    ;; XXX: devtools_testutils is not provided as a proper package on PyPI,
    ;; Git does not contains setup.py, setup.cfg or pyproject.toml which makes
    ;; it hard to package in Guix.
    ;; <https://raw.githubusercontent.com/Azure/azure-sdk-for-python/refs/
    ;; heads/main/tools/azure-sdk-tools/devtools_testutils/README.md>.
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-azure-core
           python-azure-storage-blob
           python-isodate
           python-typing-extensions))
    (home-page "https://github.com/Azure/azure-sdk-for-python")
    (synopsis "Microsoft Azure File DataLake Storage Client Library for Python")
    (description
     "This package provides the Microsoft Azure File @code{DataLake} Storage
Client Library for Python.")
    (license license:expat)))

(define-public python-azure-storage-nspkg
  (package
    (name "python-azure-storage-nspkg")
    (version "3.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "azure-storage-nspkg" version))
       (sha256
        (base32 "049qcmgshz7dj9yaqma0fwcgbxwddgwyfcw4gmv45xfmaa3bwfvg"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))         ;no tests in PyPI archive
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-azure-nspkg))
    (home-page "https://github.com/Azure/azure-storage-python")
    (synopsis "Microsoft Azure Storage Namespace package")
    (description
     "This project provides a client library in Python that makes it easy to
communicate with Microsoft Azure Storage services.")
    (license license:expat)))

(define-public python-baize
  (package
    (name "python-baize")
    (version "0.23.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/abersheeran/baize")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0785ysbwpnbqj5ms27kzrby665c659mq558flr9bzyl9p9675jad"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pdm-backend
           python-pytest
           python-pytest-asyncio
           python-setuptools
           ;; Test with minimal variants of Web frameworks.
           python-httpx-minimal
           python-starlette-minimal))
    (home-page "https://baize.aber.sh/")
    (synopsis "Powerful and exquisite WSGI/ASGI framework/toolkit")
    (description
     "This package provides a minimalistic WSGI/ASGI framework/toolkit.

Features:
@itemize
@item Support range file response, server-sent event response
@item Support WebSocket (only ASGI)
@item WSGI, ASGI routing to combine any application like
Django(wsgi)/Pyramid/Bottle/Flask or
Django(asgi)/Index.py/Starlette/FastAPI/Sanic/Quart
@end itemize")
    (license license:asl2.0)))

(define-public python-behave-web-api
  (package
    (name "python-behave-web-api")
    (version "2.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jefersondaniel/behave-web-api")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1r8yx8gb5m599cpdqfvk6z9ax3qj26fpvczdr84z8jya0dxfch4p"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list behave
           python-requests))
    (home-page "https://github.com/jefersondaniel/behave-web-api")
    (synopsis "Provides testing for JSON APIs with Behave for Python")
    (description "This package provides testing utility modules for testing
JSON APIs with Behave.")
    (license license:expat)))

(define-public python-beren
  (package
    (name "python-beren")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/teffalump/beren")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19nnvbjx2wypslqklqi0j9fiwypk1a5qwfw1jcabjw03awm1yyrx"))))
    (build-system pyproject-build-system)
    (arguments
     ;; The test tries to open a connection to a remote server.
     `(#:tests? #f))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-apiron))
    (home-page "https://github.com/teffalump/beren")
    (synopsis "REST client for Orthanc DICOM servers")
    (description
     "@code{beren} provides a REST client for Orthanc, a DICOM server.")
    (license license:gpl3+)))

(define-public python-betamax
  (package
    (name "python-betamax")
    (version "0.9.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "betamax" version))
       (sha256
        (base32
         "152zil1j4gl1whnldi08zwjr4z2bnlbd061kr3ipjs5wg4b6wcc2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-join
                    ;; Tests require network access to http://httpbin.org/get.
                    (list "not test_creates_new_cassettes"
                          "test_placeholders_work"
                          "test_post_start_hook"
                          "test_pre_stop_hook"
                          "test_preplayback_hook"
                          "test_prerecord_hook"
                          "test_prerecord_ignoring_hook"
                          "test_records_new_events_with_existing_cassette"
                          "test_records_new_interaction"
                          "test_records_new_interactions"
                          "test_replaces_old_interactions"
                          "test_replays_response_from_cassette"
                          "test_requests_with_json_body"
                          "test_saves_content_as_gzip"
                          "test_unicode_is_saved_properly")
                    " and not "))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-requests))
    (home-page "https://github.com/sigmavirus24/betamax")
    (synopsis "Record HTTP interactions with python-requests")
    (description
     "Betamax will record your test suite's HTTP interactions and replay them
during future tests.  It is designed to work with python-requests.")
    (license license:expat)))

(define-public python-betamax-matchers
  (package
    (name "python-betamax-matchers")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sigmavirus24/betamax_matchers")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lyg3r91hwfvavyi5k6sddcla37igigycfv1mx40c32byqwl6pq5"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (propagated-inputs (list python-betamax python-requests-toolbelt))
    (home-page "https://github.com/sigmavirus24/betamax_matchers")
    (synopsis "VCR imitation for python-requests")
    (description "@code{betamax-matchers} provides a set of Matchers for
Betamax.")
    (license license:asl2.0)))

(define-public python-betamax-serializers
  (package
    (name "python-betamax-serializers")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/betamax/serializers")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p2l5w3vwvjacs2ndahgcjq55qb53i37p8mz1zh85pjxyszdyw2l"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))  ; No tests.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-betamax python-pyyaml))
    (synopsis "Set of third-party serializers for Betamax")
    (description
     "Betamax-Serializers are an experimental set of Serializers for Betamax
that may possibly end up in the main package.")
    (home-page "https://gitlab.com/betamax/serializers")
    (license license:asl2.0)))

(define-public python-blacksheep
  (package
    (name "python-blacksheep")
    (version "2.6.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Neoteroi/BlackSheep")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k6yqsqnh6nnhi8z5v2yqpxs7qsk35zwd7gcr7cdh825f2vrl7js"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1821 passed
      ;;
      ;; Run all unit tests, but do not run integration tests from `itests`
      ;; directory.
      #:test-flags
      #~(list "tests")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'cythonize
            (lambda _
              (with-directory-excursion "blacksheep"
                (for-each (lambda (file)
                            (invoke "cython" "-3" file "-I" "."))
                          (find-files "." ".*\\.pyx$"))))))))
    (native-inputs
     (list nss-certs-for-test
           python-cython
           python-defusedxml
           python-flask
           python-jinja2
           python-pydantic
           python-pyjwt
           python-pytest
           python-pytest-asyncio
           python-setuptools
           python-starlette))
    (propagated-inputs
     (list python-certifi
           python-essentials
           python-essentials-openapi
           python-guardpost
           python-httptools
           python-rodi
           python-itsdangerous))
    (home-page "https://github.com/Neoteroi/BlackSheep")
    (synopsis "Asynchronous framework to build event based web applications")
    (description
     "BlackSheep is a lightweight, asynchronous, event driven Web framework.

The framework offers
@itemize
@item A rich code API, based on dependency injection and inspired by Flask and
ASP.NET Core.
@item A typing-friendly codebase, which enables a comfortable development
experience thanks to hints when coding with IDEs.
@item Built-in generation of OpenAPI Documentation, supporting version 3, YAML,
and JSON.
@item A cross-platform framework, using the most modern versions of Python.
@item Good performance.
@end itemize")
    (license license:expat)))

(define-public python-bleach
  (package
    (name "python-bleach")
    (version "6.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mozilla/bleach")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02abk9ixn010sqpbdsd7nxms0gv4prwv6d3nplb8giq85lpn1kkb"))
       (snippet
        #~(begin
            (use-modules (guix build utils))
            (substitute* (find-files "." "\\.py$")
              (("bleach\\._vendor\\.html5lib") "html5lib"))
            (delete-file-recursively "bleach/_vendor/html5lib")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 448 passed, 1 deselected, 3 xfailed
      #:test-flags
      #~(list (string-append "--deselect=tests/test_clean.py::"
                             "test_self_closing_tags_self_close[wbr]"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              ;; "tinycss2>=1.1.0,<1.5"
              ;; The 'sanity-check of python-nbclassic fails without this.
              (substitute* "setup.py"
                (("\"tinycss2.*") "")))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-html5lib
           python-tinycss2
           python-webencodings))
    (home-page "https://github.com/mozilla/bleach")
    (synopsis "Whitelist-based HTML-sanitizing tool")
    (description "Bleach is an easy whitelist-based HTML-sanitizing tool.")
    (license license:asl2.0)))

(define-public python-bottle
  (package
    (name "python-bottle")
    (version "0.13.4")
    (source
     (origin
      (method url-fetch)
      (uri (pypi-uri "bottle" version))
      (sha256
        (base32 "0irz5i3h73pqz0ssgp3yk12zx33q7lrlh8p0in9jgchjgqr7hzkq"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://bottlepy.org/")
    (synopsis "WSGI framework for small web-applications")
    (description "@code{python-bottle} is a WSGI framework for small web-applications.")
    (license license:expat)))

(define-public python-branca
  (package
    (name "python-branca")
    (version "0.7.2")
    (source
     (origin
       (method git-fetch) ; no tests in PyPI
       (uri (git-reference
             (url "https://github.com/python-visualization/branca")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vs94nqa7r6iwm8mj3m29hg090gmgz4ywnayxh8qiz9ij8jv96wa"))))
    (build-system pyproject-build-system)
    (arguments
     ;; This file requires Selenium.
     (list #:test-flags #~(list "--ignore" "tests/test_iframe.py"
                                ;; This test passes but is very slow.
                                "-k" "not test_color_brewer_extendability")))
    (propagated-inputs (list python-jinja2))
    (native-inputs
     (list python-numpy
           python-pytest
           python-setuptools
           python-setuptools-scm
           python-wheel))
    (home-page "https://github.com/python-visualization/branca")
    (synopsis "Generate complex HTML+JS pages with Python")
    (description "This library is a spinoff from @code{folium} that would host
the non-map-specific features.  It can be used to generate HTML + JS.")
    (license license:expat)))

(define-public python-btrees
  (package
    (name "python-btrees")
    (version "6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/BTrees")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vcibmd725ddgsl5yzmi8d403day3796h82xlq84w91xbdrbd5d5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (propagated-inputs (list python-persistent python-zope-interface))
    (native-inputs (list python-persistent python-transaction
                         python-zope-testrunner python-setuptools))
    (home-page "https://github.com/zopefoundation/BTrees")
    (synopsis "Scalable persistent object containers")
    (description
     "This package contains a set of persistent object containers built around a
modified BTree data structure.  The trees are optimized for use inside ZODB's
\"optimistic concurrency\" paradigm, and include explicit resolution of
conflicts detected by that mechanism.")
    (license license:zpl2.1)))

(define-public python-cachecontrol
  (package
    (name "python-cachecontrol")
    (version "0.14.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ionrock/cachecontrol")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "07ifs4dhahhsgj4vxgfl5ymnmb4my5l2wb8jiinn6fncszcfmr59"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-filelock python-msgpack python-requests))
    (native-inputs
     (list python-cherrypy python-flit-core python-pytest))
    (home-page "https://github.com/ionrock/cachecontrol")
    (synopsis "The httplib2 caching algorithms for use with requests")
    (description "CacheControl is a port of the caching algorithms in
@code{httplib2} for use with @code{requests} session objects.")
    (license license:asl2.0)))

(define-public python-canvasapi
  (package
    (name "python-canvasapi")
    (version "3.4.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/ucfopen/canvasapi")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "017gashyd4avxzlz3imwn18vmfd0cjyhbm063isra3d2wk3ivrkx"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-arrow python-pytz python-requests))
    (native-inputs (list python-pytest
                         python-requests-mock
                         python-setuptools
                         python-urllib3))
    (home-page "https://github.com/ucfopen/canvasapi")
    (synopsis "API wrapper for the Canvas LMS")
    (description
     "CanvasAPI is a Python library for accessing Instructure’s Canvas LMS API.
The library enables developers to programmatically manage Canvas courses,
users, gradebooks, and more.")
    (license license:expat)))

(define-public python-cbor2
  (package
    (name "python-cbor2")
    (version "5.4.2.post1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "cbor2" version))
       (sha256
        (base32 "15y78xcc3zkmvj1mdzz8gyhf3apbl91073kwhzbjk5abc1civwlw"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools python-setuptools-scm))
    (home-page "https://github.com/agronholm/cbor2")
    (synopsis "Concise Binary Object Representation (CBOR) (de)serializer")
    (description "This Python library provides encoding and decoding for the
Concise Binary Object
Representation (CBOR) (@url{https://www.rfc-editor.org/rfc/rfc8949.html, RFC
8949}) serialization format.  The specification is fully compatible with the
original RFC 7049.  Among its features are:
@itemize
@item Simple API like the @code{json} or @code{pickle} modules.
@item Support many CBOR tags with stdlib objects.
@item Generic tag decoding.
@item Shared value references including cyclic references.
@item String references compact encoding with repeated strings replaced with
indices.
@item Optional C module backend tested on big- and little-endian architectures.
@item Extensible tagged value handling using tag_hook and object_hook on
decode and default on encode.
@end itemize")
    (license license:expat)))

(define-public python-cfn-lint
  (package
    (name "python-cfn-lint")
    (version "1.38.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aws-cloudformation/cfn-lint")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1crwx0cp50h83xz8lc4ny504mx4dadpk80ln539syd4jd78qplgy"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 2136 passed, 11 deselected, 1 warning
      #:test-flags
      #~(list "--ignore=test/integration/"
              "-k" (string-join
                    ;; Tests failing on doctest or comparing diff.
                    (list "not test_build_graph"
                          "test_good_template"
                          "test_success_run"
                          "test_update_docs"
                          ;; ImportError: Missing optional dependencies sarif
                          "test_sarif_formatter")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-deprecated
            (lambda _
              (substitute* "src/cfnlint/data/AdditionalSpecs/LmbdRuntimeLifecycle.json"
                (("deprecated\": \"2025")
                 "deprecated\": \"2125")))))))
    (native-inputs
     (list python-defusedxml
           python-pydot
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-aws-sam-translator
           python-jsonpatch
           python-networkx
           python-pyyaml
           python-regex
           python-sympy
           python-typing-extensions
           ;; [optional]
           python-junit-xml))
    (home-page "https://github.com/aws-cloudformation/cfn-lint")
    (synopsis "Validate CloudFormation templates")
    (description
     "This package lets you validate CloudFormation YAML/JSON templates against
the CloudFormation spec and additional checks.  Includes checking valid values
for resource properties and best practices.")
    (license license:expat)))

(define-public python-chalice
  (package
    (name "python-chalice")
    (version "1.33.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aws/chalice")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06vmwjhksb3nck1wpf7dj9hfnvl45fzzrpy9h1pij5aipj17773k"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1387 passed, 16 skipped, 1 deselected, 29 warnings
      #:test-flags
      #~(list "--ignore=chalice/templates"
              "--ignore=docs/source/samples/todo-app/code/tests/test_db.py"
              ;; Network access and extra credentials are required.
              "--ignore=tests/aws/test_features.py"
              "--ignore=tests/aws/test_websockets.py"
              "--ignore=tests/integration/test_package.py"
              (string-append "--deselect=tests/functional/test_awsclient.py"
                             "::TestUpdateDomainName"
                             "::test_update_domain_name_failed"))))
    (native-inputs
     (list python-boto3
           python-pytest
           python-requests
           python-setuptools
           python-websocket-client))
    (propagated-inputs
     (list python-botocore
           python-click
           python-inquirer         ;XXX: move to (gnu packages python-xyz)
           python-jmespath
           python-pip              ;hard dependency
           python-pyyaml
           python-six))            ;hard dependency
    (home-page "https://github.com/aws/chalice")
    (synopsis "Python Serverless Microframework")
    (description
     "Chalice is a Python framework for building serverless applications with
AWS Lambda service, enabling quick prototyping and deployment.")
    (license license:asl2.0)))

(define-public python-cheroot
  (package
    (name "python-cheroot")
    (version "11.1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cherrypy/cheroot")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02rhci01m5fcn8mqpvq3c35rs4n28gxlfvfw2if2f85rgwrji8y8"))
       ;; TODO: Remove this patch on next release.
       (patches (search-patches "python-cheroot-openssl-test.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 150 passed, 3 xfailed, 7 warnings
      #:test-flags
      ;; To prevent dependency on python-pypytools which depends on python-py
      ;; both marked as deprecated by maintainers, see:
      ;; <https://codeberg.org/guix/guix/issues/7475>.
      #~(list "--ignore=cheroot/test/test_server.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              ;; See: <https://codeberg.org/guix/guix/issues/7476>.
              (delete-file "pytest.ini"))))))
    (native-inputs
     (list python-portend
           python-pyopenssl
           python-pytest
           python-pytest-mock
           python-requests
           python-requests-toolbelt
           python-setuptools
           python-setuptools-scm
           python-trustme))
    (propagated-inputs
     (list python-jaraco-functools
           python-more-itertools))
    (home-page "https://cheroot.cherrypy.dev")
    (synopsis "Highly-optimized, pure-python HTTP server")
    (description
     "Cheroot is a high-performance, pure-Python HTTP server.")
    (license license:bsd-3)))

(define-public python-cherrypy
  (package
    (name "python-cherrypy")
    (properties '((commit . "1f75bc9eed8e0e385f64f368bd69f58d96fb8c2b")
                  (revision . "0")))
    (version (git-version "18.10.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/cherrypy/cherrypy")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1l01a4sbfm42s5xp6ngphgqf0yb65ksqbsb27kznvybblyaxfa9p"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 288 passed, 9 skipped, 1 xfailed, 2 xpassed, 15 warnings
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              ;; See: <https://codeberg.org/guix/guix/issues/7476>.
              (delete-file "pytest.ini")))
          (add-after 'unpack 'patch-pyproject
            (lambda _
              (substitute* "pyproject.toml"
                (("\"cherrypy.scaffold\",")
                 (string-join
                  (list "\"cherrypy.scaffold\""
                        "\"cherrypy._private_api\""
                        "\"cherrypy._private_api.compat\",")
                  ",\n  "))))))))
    (propagated-inputs
     (list python-cheroot
           python-filelock
           python-jaraco-collections
           python-more-itertools
           python-portend))
    (native-inputs
     (list python-path
           python-pytest
           python-pytest-services
           python-requests
           python-requests-toolbelt
           python-setuptools
           python-setuptools-scm))
    (home-page "https://www.cherrypy.dev")
    (synopsis "Object-Oriented HTTP framework")
    (description
     "CherryPy is a pythonic, object-oriented web framework.  It helps in
building web applications in the same way any other object-oriented Python
program would be built.")
    (license license:bsd-3)))

(define-public python-cloud-init
  (package
    (name "python-cloud-init")
    (version "24.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/canonical/cloud-init")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18872z2y9wkh558y1bx5r0rksb4i584jbc8z4g8marwawhwxq506"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      '(list
        ;; This requires usermod
        "--ignore=tests/unittests/distros/test_create_users.py"
        ;; This writes to /var
        "--ignore=tests/unittests/net/test_dhcp.py"
        "-k"
        (string-append
         ;; This test messes with PATH, so it cannot find mkdir
         "not test_path_env_gets_set_from_main"
         " and not test_apt_configure_sources_list_"
         ;; These all fail because /bin/sh doesn't exist.  We cannot patch
         ;; this because the generated scripts must use /bin/sh as they are
         ;; supposed to be run on minimal systems.
         " and not test_handler_creates_and_runs_bootcmd_script_with_instance_id"
         " and not test_handler_runs_bootcmd_script_with_error"
         " and not test_subp_combined_stderr_stdout"
         " and not test_handle_part"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-references
            (lambda _
              (substitute* "tests/unittests/cmd/test_clean.py"
                (("#!/bin/sh") (string-append "#!" (which "sh"))))))
          (add-after 'install 'move-files
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (for-each (lambda (dir)
                          (let ((source (string-append (site-packages inputs outputs) "/" dir))
                                (target (string-append #$output "/" (basename dir))))
                            (copy-recursively source target)
                            (delete-file-recursively source)))
                        (list "etc" "lib" "usr/lib" "usr/share")))))))
    (propagated-inputs
     (list python-configobj
           python-jinja2
           python-jsonpatch
           python-jsonschema
           python-netifaces
           python-oauthlib
           python-pyserial
           python-pyyaml
           python-responses))
    (native-inputs
     (list procps ;for ps when running tests
           python-pytest
           python-pytest-mock
           python-passlib
           python-setuptools
           python-wheel))
    (home-page "https://github.com/canonical/cloud-init")
    (synopsis "Cloud instance initialization tools")
    (description
     "Cloud-init is the multi-distribution method for cross-platform cloud
instance initialization.  It is supported across all major public cloud
providers, provisioning systems for private cloud infrastructure, and
bare-metal installations.")
    ;; Either license can be chosen
    (license (list license:asl2.0 license:gpl3))))

(define-public python-cloudpathlib
  (package
    (name "python-cloudpathlib")
    (version "0.23.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/drivendataorg/cloudpathlib")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dqwml269lpz51drgg3s27sqmvwa1vldw2rj34ssnqppcmc5h5lm"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 977 passed, 15 skipped, 8642 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; TODO: Package azure-identity (required for this file)
              "--ignore=tests/test_azure_specific.py"
              ;; TypeError: Retry.__init__() got an unexpected keyword
              ;; argument 'timeout'
              "--deselect=tests/test_gs_specific.py::test_timeout_and_retry")))
    (native-inputs
     (list ;; python-azure-identity
           python-dotenv
           python-flit-core
           python-psutil
           python-pydantic
           python-pytest
           python-pytest-cases
           python-pytest-reportlog
           python-pytest-xdist
           python-shortuuid
           python-tenacity))
    (propagated-inputs
     (list python-azure-storage-blob
           python-azure-storage-file-datalake
           python-boto3
           python-google-cloud-storage
           python-typing-extensions))
    (home-page "https://github.com/drivendataorg/cloudpathlib")
    (synopsis "Pathlib-style classes for cloud storage services")
    (description
     "This package provides a Python library with classes that mimic
@code{pathlib.Path}'s interface for URIs from different cloud storage
services.")
    (license license:expat)))

(define-public python-cloudscraper
  (package
    (name "python-cloudscraper")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/VeNoMouS/cloudscraper")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13w0ywz2y8x0zwpwzrnn46wyq307hfpdcz49zy33yyf46rq9n10n"))
       (modules '((guix build utils)))
       (snippet
        '(with-directory-excursion "cloudscraper"
           (for-each delete-file
                     '("captcha/9kw.py" "captcha/anticaptcha.py"))
           (substitute* "__init__.py"
             ;; Perhaps it's a joke, but don't promote proprietary software.
             (("([Th]is feature is not available) in the .*'" _ prefix)
              (string-append prefix ".'")))))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" "not test_403_handling")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              ;; XXX: Relax brotli dependency.
              (substitute* "pyproject.toml"
                (("\"brotli>=.*\"")
                 "\"brotli\""))
              ;; XXX: Dependencies, that have not yet been packaged
              ;; and cause an import error when included.
              (delete-file "cloudscraper/interpreters/v8.py")))
          (add-after 'unpack 'fix-references
            (lambda _
              (substitute* "cloudscraper/interpreters/nodejs.py"
                (("'node'")
                 (string-append "'" (which "node") "'"))))))))
    (inputs (list node-lts))
    (propagated-inputs
     (list python-pycryptodome
           python-brotli
           python-js2py
           python-polling2
           python-requests
           python-requests-toolbelt
           python-responses
           python-pyparsing
           python-websocket-client))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/venomous/cloudscraper")
    (synopsis "Cloudflare anti-bot bypass")
    (description
     "This module acts as a webbrowser solving Cloudflare's Javascript
challenges.")
    (license license:expat)))

(define-public python-conda-package-handling
  (package
    (name "python-conda-package-handling")
    (version "2.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/conda/conda-package-handling/")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1l2zbbwlxp9azpshixvxnb9354xajxkn88934grpwl70blgb3yq2"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-bottle
           python-mock
           python-pytest-8
           python-pytest-mock
           python-setuptools))
    (propagated-inputs
     (list python-conda-package-streaming))
    (home-page "https://conda.io")
    (synopsis "Create and extract conda packages of various formats")
    (description
     "This library is an abstraction of Conda package handling and a tool for
extracting, creating, and converting between formats.")
    (license license:bsd-3)))

(define-public python-conda-package-streaming
  (package
    (name "python-conda-package-streaming")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "conda_package_streaming" version))
       (sha256
        (base32 "1fcyx83swx1wfndrl0vdk8c2pixshn54gkjy7xchkra13kw2yas2"))))
    (build-system pyproject-build-system)
    (arguments
     ;; TODO: Cycles with python-conda-package-handling, implement bootstrap.
     (list #:tests? #f))
    (native-inputs
     (list python-flit-core))
    (propagated-inputs
     (list python-requests
           python-zstandard))
    (home-page "https://conda.github.io/conda-package-streaming/")
    (synopsis "Conda formats (@code{.conda}, @code{.tar.bz2}) reader library")
    (description
     "This package provides an efficient library to read from new and old format
@code{.conda} and @code{.tar.bz2} conda packages.")
    (license license:bsd-3)))

(define-public python-cross-web
  (package
    (name "python-cross-web")
    (version "0.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/usecross/cross-web")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yx0ii08cjnp311dq7336v02g501ap39kbfh2h62933v9m6k6717"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 114 passed, 1 skipped, 2 deselected
      #:test-flags
      ;; Tests fail with deprecation on Litestar side.
      #~(list (string-append
               "--deselect=tests/testing/"
               "clients/test_http_clients.py"
               "::test_request_adapter_json[http_client_config6]")
              (string-append
               "--deselect=tests/testing/clients/"
               "test_http_clients.py"
               "::test_request_adapter_form_data[http_client_config6]"))))
    (native-inputs
     (list python-django
           python-hatchling
           python-pytest
           python-pytest-asyncio
           python-pytest-django
           python-sanic-testing))
    (propagated-inputs
     (list python-typing-extensions
           ;; [optional]
           python-aiohttp
           python-chalice
           python-fastapi
           python-flask
           python-httpx
           python-litestar
           python-multipart        ;PyPI python-mulipart
           python-quart
           python-sanic
           python-starlette
           python-werkzeug
           python-yarl))
    (home-page "https://github.com/usecross/cross-web")
    (synopsis "Library for working with web frameworks")
    (description
     "Cross provides a unified interface for common Python web framework
operations,allowing you to write framework-agnostic code that can be easily
adapted to work with FastAPI, Flask, Django, and other popular Python web
frameworks.")
    (license license:expat)))

;; A bare minimal package to prevent pulling all bulky Web frameworks at once.
(define-public python-cross-web-minimal
  (package/inherit python-cross-web
    (name "python-cross-web-minimal")
    (arguments (list #:tests? #f))
    (native-inputs (list python-hatchling))
    (propagated-inputs (list python-typing-extensions))))

(define-public python-css-html-js-minify
  (let ((commit "8f72452960e41bc5476e50d96481f633eff72750")
        (revision "0"))
    (package
      (name "python-css-html-js-minify")
      (version (git-version "2.5.5" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/juancarlospaco/css-html-js-minify")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1lkx03720zk6q16w3d9r3l5kryikd1cmzwrcjzsjxwrq4zfh6vdf"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'relax-requirements
              (lambda _
                (substitute* "setup.cfg"
                  (("^tests_require.*") "")))))))
      (native-inputs (list python-pytest python-setuptools))
      (home-page "https://github.com/juancarlospaco/css-html-js-minify")
      (synopsis "CSS/HTML/JS minifier")
      (description
       "This package provides a single-file minifier for CSS, HTML, and JavaScript.")
      ;; XXX: The README just says "GNU GPL and GNU LGPL and MIT".  From
      ;; <https://github.com/juancarlospaco/css-html-js-minify/issues/9> it
      ;; looks like the user can choose a license.
      (license (list license:gpl3+ license:lgpl3+ license:expat)))))

(define-public python-css-parser
  (package
    (name "python-css-parser")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ebook-utils/css-parser")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0514g5a0r972lm883b3aja3b8jsxywmhxn4xpx7ksjpqmx38wga4"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://github.com/ebook-utils/css-parser")
    (synopsis "CSS related utilities for Python")
    (description
     "Css-parser is a Python package for parsing and building CSS
Cascading Style Sheets.  Currently it provides a DOM only and no rendering
options.

It's a fork of cssutils 1.0.2, updated and modified for parsing ebooks, due to
cssutils not receiving updates as of 1.0.2.")
    (license license:lgpl3+)))

(define-public python-cssmin
  (package
    (name "python-cssmin")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zacharyvoase/cssmin")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04bzpal6j26pjjjf3p7iq6g2wcr61j4g0ygqz6h847h4hsyah9qg"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f)) ; No tests.
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/zacharyvoase/cssmin")
    (synopsis "Python port of the YUI CSS Compressor")
    (description "Python port of the YUI CSS Compressor.")
    (license (list license:expat license:bsd-3))))

(define-public python-cssselect
  (package
    (name "python-cssselect")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/scrapy/cssselect")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "110l98x1mz1mxcal89xscsg28vg624sc0y6b5x1n2clwa19q5g4y"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatchling python-lxml python-pytest))
    (home-page "https://github.com/scrapy/cssselect")
    (synopsis "CSS3 selector parser and translator to XPath 1.0")
    (description
     "Cssselect ia a Python module that parses CSS3 Selectors and translates
them to XPath 1.0 expressions.  Such expressions can be used in lxml or
another XPath engine to find the matching elements in an XML or HTML document.")
    (license license:bsd-3)))

(define-public python-cssselect2
  (package
    (name "python-cssselect2")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Kozea/cssselect2")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1drvb83siq9s6dygyhab6kzk2v2ib6cv51ls42p4jrxs9q8cdiw0"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-tinycss2))
    (native-inputs
     (list python-flit-core
           python-pytest))
    (home-page "https://doc.courtbouillon.org/cssselect2/stable/")
    (synopsis "CSS selectors for Python ElementTree")
    (description "@code{cssselect2} is a straightforward implementation of
CSS3 Selectors for markup documents (HTML, XML, etc.) that can be read by
ElementTree-like parsers (including cElementTree, lxml, html5lib, etc.).

Unlike the Python package @code{cssselect}, it does not translate selectors to
XPath and therefore does not have all the correctness corner cases that are
hard or impossible to fix in cssselect.")
    (license license:bsd-3)))

(define-public python-cssutils
  (package
    (name "python-cssutils")
    (version "2.15.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "cssutils" version))
       (sha256
        (base32 "08fhyw7x88xzhphm6jc6v72kw3i8iysw91x7rgd3fl4iycvr4wz9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 399 passed, 2 skipped, 43 xfailed
      #:test-flags
      ;; Examples try to access http://cthedot.de/not-present.css.
      #~(list "--ignore=examples/")))
    (native-inputs
     (list python-cssselect
           python-jaraco-test
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-encutils python-more-itertools))
    (home-page "https://github.com/jaraco/cssutils")
    (synopsis "CSS Cascading Style Sheets library for Python")
    (description
     "Cssutils is a Python package for parsing and building CSS Cascading
Style Sheets.  Currently it provides a DOM only and no rendering options.")
    (license license:lgpl3+)))

(define-public python-dependency-groups
  (package
    (name "python-dependency-groups")
    (version "1.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "dependency_groups" version))
       (sha256
        (base32 "1zgymnk6k984h2wfdpp0vws2ihwqrr9lmxhrij9zs5q5140q61vq"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-packaging python-tomli))
    (native-inputs (list python-flit-core python-pytest))
    (home-page "https://dependency-groups.readthedocs.io/")
    (synopsis "Tools and library for resolving PEP 735 Dependency Group data")
    (description
     "This package provides a library which is able to parse dependency groups (PEP
735), following includes, and provide that data as output.")
    (license license:expat)))

(define-public python-devpi-client
  (package
    (name "python-devpi-client")
    (version "7.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "devpi-client" version))
       (sha256
        (base32 "0ywx4ql8lsypb17n2miq39bmkrp232sdk8g6pskqp1y3b223chy1"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; This wants to use pip install
      '(list "--ignore=testing/test_upload.py"
             ;; These complain about finding distutils.  It's not my fault,
             ;; mate, setuptools is right there, but you won't pick it!
             "--ignore=testing/test_list_remove.py"
             "--ignore=testing/test_main.py"
             "--ignore=testing/test_install.py"
             "--ignore=testing/test_functional.py"
             "--ignore=testing/test_test.py")
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'patch-tests
           (lambda _
             ;; Do not replace the directory name of the store item.
             (substitute* "testing/conftest.py"
               (("\"devpi-server\", \"devpi-init\"")
                "\"/bin/devpi-server\", \"/bin/devpi-init\""))))
         (add-before 'check 'set-HOME
           ;; Some tests need this
           (lambda _ (setenv "HOME" "/tmp"))))))
    (propagated-inputs (list python-pypa-build
                             python-check-manifest
                             python-colorama
                             python-devpi-common
                             python-iniconfig
                             python-pkginfo
                             python-platformdirs
                             python-pluggy
                             python-pypitoken
                             python-tomli))
    (native-inputs
     (list python-devpi-server
           python-pytest
           python-setuptools
           python-virtualenv))
    (home-page "https://github.com/devpi/devpi")
    (synopsis "Devpi upload/install/... commands for Python developers")
    (description
     "The devpi command line tool is typically used in conjunction with
devpi-server.  It allows uploading, testing and installing packages from devpi
indexes.")
    (license license:expat)))

(define-public python-devpi-common
  (package
    (name "python-devpi-common")
    (version "4.0.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "devpi_common" version))
       (sha256
        (base32 "1k217b0fvsc7k2afw6wwlvqr1ksnv1vjzfm61g358vn98nd0lni3"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-lazy python-packaging-legacy
                             python-requests))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (home-page "https://github.com/devpi/devpi")
    (synopsis
     "Utilities jointly used by devpi-server, devpi-client and others")
    (description
     "This package provides utilities jointly used by devpi-server,
devpi-client and others.")
    (license license:expat)))

(define-public python-devpi-process
  (package
    (name "python-devpi-process")
    (version "1.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "devpi_process" version))
       (sha256
        (base32 "0v26i8bs0n8f2ikizwyvq77fw3l0nsyl4wj8yff0r3y351ydqbs1"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'relax-requirements
           (lambda _
             ;; Our package is too old, sorry.
             (substitute* "pyproject.toml"
               (("typing-extensions>=4.12.2")
                "typing-extensions>=4.10.0"))))
         (add-after 'unpack 'patch-tool-locations
           (lambda* (#:key inputs #:allow-other-keys)
             (substitute* "src/devpi_process/__init__.py"
               (("_exe\\(\"devpi-init\"\\)")
                (string-append "\"" (search-input-file inputs "/bin/devpi-init") "\""))
               (("_exe\\(\"devpi-server\"\\)")
                (string-append "\"" (search-input-file inputs "/bin/devpi-server") "\""))
               (("_exe\\(\"devpi\"\\)")
                (string-append "\"" (search-input-file inputs "/bin/devpi") "\""))))))))
    (propagated-inputs (list python-devpi-client python-devpi-server
                             python-typing-extensions))
    (native-inputs
     (list nss-certs-for-test
           python-hatchling
           python-hatch-vcs
           python-httpx
           python-pytest))
    (home-page "https://github.com/devpi/devpi")
    (synopsis "API to create and use a devpi server process")
    (description
     "This package provides a programmatic API to create and use a devpi
server process.")
    (license license:expat)))

(define-public python-devpi-server
  (package
    (name "python-devpi-server")
    (version "6.20.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/devpi/devpi")
              (commit (string-append "server-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11q1bnd8rl55gcv99xkmg10i8z9l91kvmgrvcz1803mwkcs0isp8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1134 passed, 53 skipped, 29 warnings
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              (chdir "server")))
          (add-after 'chdir 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                ;; It straggles to check argon2 in passlib on any versions
                ;; starting from 6.14.0: UnknownExtra("passlib 1.7.4 has no
                ;; such extra feature 'argon2'",).
                (("passlib\\[argon2\\]") "passlib")
                (("\"py>=1.4.23\",") ""))))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (propagated-inputs (list python-argon2-cffi
                             python-attrs
                             python-defusedxml
                             python-devpi-common
                             python-httpx
                             python-itsdangerous
                             python-lazy
                             python-passlib
                             python-platformdirs
                             python-pluggy
                             python-pyramid
                             python-repoze-lru
                             python-requests
                             python-ruamel.yaml-0.16 ;FIXME: rename
                             python-strictyaml
                             python-waitress))
    (native-inputs
     (list nss-certs-for-test
           python-execnet
           python-pytest
           python-pytest-asyncio
           python-pytest-timeout
           python-setuptools
           python-webtest))
    (home-page "https://devpi.net")
    (synopsis "Pypi.org caching server")
    (description "This package implements a reliable private and pypi.org
caching server.")
    (license license:expat)))

(define-public python-dicomweb-client
  (package
    (name "python-dicomweb-client")
    (version "0.60.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ImagingDataCommons/dicomweb-client")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       ;; https://github.com/ImagingDataCommons/dicomweb-client/pull/131
       (patches (search-patches "python-dicomweb-client-pillow-13.patch"))
       (sha256
        (base32 "1zad0905cc4jy4hnh9yhcw63bg25f7xa33x9rj9fhh5r4fznha8d"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-dynamic-versioning
            (lambda _
              (substitute* "pyproject.toml"
                ;; Dynamic versioning via 'uv-dynamic-versioning' is
                ;; not suitable for Guix.
                (("dynamic = \\[\"version\"\\]")
                 (string-append "version = \""
                                #$version "\""))))))))
    (native-inputs
     (list python-hatchling
           python-pytest
           python-pytest-localserver))
    (propagated-inputs
     (list python-numpy
           python-pillow
           python-pydicom
           python-requests
           python-retrying))
    (home-page "https://github.com/ImagingDataCommons/dicomweb-client")
    (synopsis "Python client for DICOMweb RESTful services")
    (description
     "@code{dicomweb_client} provides client interfaces for DICOMweb RESTful
services QIDO-RS, WADO-RS and STOW-RS to search, retrieve and store
DICOM objects over the web, respectively.")
    (license license:expat)))

(define-public python-dnslib
  (package
    (name "python-dnslib")
    (version "0.9.26")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/paulc/dnslib")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x1l727qx6x0kw7yhzhxhbm40wgrh367dr3y0vaix0wrhi30qsyk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "./run_tests.sh")))))))
    (native-inputs
     (list python-setuptools))
    (home-page "https://github.com/paulc/dnslib")
    (synopsis "Library to encode/decode DNS wire-format packets")
    (description
     "This package provides a simple Python library to encode/decode DNS
wire-format packets.")
    (license license:bsd-3)))

(define-public python-docusign-esign
  (package
    (name "python-docusign-esign")
    (version "5.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "docusign-esign" version))
       (sha256
        (base32 "18n9szjxbmsccz4vlvsl4xa73jn0y16l0c344m83gil25v2amn69"))))
    (build-system pyproject-build-system)
    ;; Testing requires undocumented setup changes with network access to
    ;; <demo.docusign.net>, and so testing is disabled here.
    (arguments `(#:tests? #f))
    (native-inputs
     (list python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-certifi
           python-dateutil
           python-urllib3
           python-pyjwt
           python-cryptography))
    (home-page "https://developers.docusign.com/")
    (synopsis "DocuSign Python Client")
    (description
     "The Official DocuSign Python Client Library used to interact with the
eSign REST API.  Send, sign, and approve documents using this client.")
    (license license:expat)))

(define-public python-domain-connect
  (package
    (name "python-domain-connect")
    (version "0.0.11")
    (source
     (origin
       (method git-fetch)               ;no tests in PyPI archive
       (uri (git-reference
             (url "https://github.com/Domain-Connect/domainconnect_python")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dhqbx15h074g51mj73j9hlyvb11isjnj4s9ih5kbw1g4vf1q1jk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Check and sanity-check phases require /etc/resolv.conf, which is not
      ;; present in container.
      #:tests? #f
      #:phases #~(modify-phases %standard-phases (delete 'sanity-check))))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-cryptography
           python-dnspython
           python-future
           python-publicsuffixlist))
    (home-page "https://github.com/Domain-Connect/domainconnect_python")
    (synopsis "Client library for Domain Connect protocol")
    (description
     "This package provides a Service Provider functionality in both Sync and
Async mode for @url{https://domainconnect.org/, Domain Connect protocol}.")
    (license license:expat)))

(define-public python-domain-connect-dyndns
  (package
    (name "python-domain-connect-dyndns")
    (version "0.0.9")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "domain-connect-dyndns" version))
       (sha256
        (base32 "0srrblcb64bp7k5cqqivx4kykqdkmmzmspxwv66vix9k7wxdwqzx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Check and sanity-check phases require /etc/resolv.conf, which is not
      ;; present in container.
      #:tests? #f
      #:phases #~(modify-phases %standard-phases (delete 'sanity-check))))
    (native-inputs
     (list python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-dnspython
           python-domain-connect
           python-requests
           python-validators))
    (home-page "https://github.com/Domain-Connect/DomainConnectDDNS-Python")
    (synopsis "Domain Connect Dynamic DNS in Python")
    ;; Project lacks meaningful description in README, see
    ;; <https://github.com/Domain-Connect/DomainConnectDDNS-Python/issues/43>.
    (description
     "Python client library for Dynamic DNS using
@url{https://www.domainconnect.org/, Domain Connect} protocol.")
    (license license:expat)))

(define-public python-dominate
  (package
    (name "python-dominate")
    (version "2.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Knio/dominate")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kv5ly8w2026pwvgamfjxav1g58wmgim30nr9w9qfwcipfjxwn5c"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://github.com/Knio/dominate")
    (synopsis "Python library for creating and manipulating HTML documents")
    (description
     "Dominate is a Python library for creating and manipulating HTML
documents using an elegant DOM API.")
    (license license:lgpl3+)))

(define-public python-dpkt
  (package
    (name "python-dpkt")
    (version "1.9.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kbandla/dpkt")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dhy8l4sqfxqdda6lishb95g3v6hnw14l20ipqpzb6vaw1vf7mzj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--pyargs" "dpkt")))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/kbandla/dpkt")
    (synopsis "Packet generator and parser for TCP/IP protocols")
    (description
     "The dpkt module is a fast, simple packet generator and parser for the
basic TCP/IP protocols.")
    (license license:bsd-3)))

(define-public python-dropbox
  (package
    (name "python-dropbox")
    (version "12.0.2")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
             (url "https://github.com/dropbox/dropbox-sdk-python")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pyvi2mbibah42kq8804d98ghypm46wr8swqr34apnvnlp9j2nzl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-join
                    ;; Network access is required.
                    (list "not test_bad_auth"
                          "test_app_auth"
                          "test_bad_pins"
                          "test_bad_pins_session"
                          "test_downscope"
                          "test_multi_auth"
                          "test_path_root"
                          "test_path_root_err"
                          "test_refresh"
                          "test_rpc"
                          "test_team"
                          "test_upload_download"
                          "test_versioned_route")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "setup.py"
                ;; 'stone>=2,<3.3.3',
                ((">=2,<3.3.3") ">=2,<3.4.0"))))
          (add-before 'check 'pre-check
            (lambda _
              ;; Otherwise tests setup erroring.
              (setenv "LEGACY_USER_DROPBOX_TOKEN" "guix")
              (setenv "LEGACY_USER_CLIENT_ID" "guix")
              (setenv "LEGACY_USER_CLIENT_SECRET" "guix")
              (setenv "LEGACY_USER_REFRESH_TOKEN" "guix")
              (setenv "SCOPED_USER_DROPBOX_TOKEN" "guix")
              (setenv "SCOPED_USER_CLIENT_ID" "guix")
              (setenv "SCOPED_USER_CLIENT_SECRET" "guix")
              (setenv "SCOPED_USER_REFRESH_TOKEN" "guix")
              (setenv "SCOPED_TEAM_DROPBOX_TOKEN" "guix")
              (setenv "SCOPED_TEAM_CLIENT_ID" "guix")
              (setenv "SCOPED_TEAM_CLIENT_SECRET" "guix")
              (setenv "SCOPED_TEAM_REFRESH_TOKEN" "guix")
              (setenv "DROPBOX_SHARED_LINK" "guix"))))))
    (native-inputs
     (list nss-certs-for-test
           python-mock
           python-pytest
           python-pytest-mock
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-requests python-six python-stone))
    (home-page "https://www.dropbox.com/developers")
    (synopsis "Official Dropbox API Client")
    (description "This package provides a Python SDK for integrating with the
Dropbox API v2.")
    (license license:expat)))

(define-public python-dukpy
  (package
    (name "python-dukpy")
    (version "0.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/amol-/dukpy")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qsqfgy12frrdikjf353bsvhln11jixc3qs9rc1zra55k0569036"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list #$@(map (lambda (test)
                        (string-append "--deselect=tests/test_installer.py"
                                       "::TestPackageInstaller::"
                                       test))
                      ;; Network access is required.
                      (list "test_install_command"
                            "test_install_command_latest_ver"
                            "test_install_command_substrate_error"
                            "test_install_command_without_dest"
                            "test_install_react"
                            "test_install_scoped_package"
                            "test_install_unexisting_package"
                            "test_install_unexisting_version")))))
    (native-inputs
     (list python-mock
           python-pytest
           python-setuptools
           python-webassets))
    (home-page "https://github.com/amol-/dukpy")
    (synopsis "Simple JavaScript interpreter for Python")
    (description
     "DukPy is a simple JavaScript interpreter for Python built on top of
duktape engine without any external dependency.  It comes with a bunch of
common transpilers built-in for convenience:
@itemize
@item CoffeeScript
@item BabelJS
@item TypeScript
@item JSX
@item LESS
@end itemize")
    (license license:expat)))

(define-public python-elastic-transport
  (package
    (name "python-elastic-transport")
    (version "9.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "elastic_transport" version))
       (sha256
        (base32 "0g879z8rqrfbwkxsm6xcycjha1swl7gdgs6m0y0j1zmh4m5f940m"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Deselect failing tests (mostly due to network not reachable)
      #~(list "-k"
              (string-append
               "not .badssl.com"
               " and not test_assert_fingerprint_in_cert_chain_failure"))))
    (propagated-inputs (list python-certifi python-urllib3))
    (native-inputs (list nss-certs-for-test
                         python-aiohttp
                         ;; python-furo
                         python-httpx
                         python-opentelemetry-api
                         python-opentelemetry-sdk
                         python-orjson
                         python-pytest
                         python-pytest-asyncio-0.26
                         ;; python-pytest-cov
                         python-pytest-httpbin
                         python-pytest-httpserver
                         python-pytest-mock
                         python-requests
                         python-respx ;test
                         python-setuptools
                         ;; python-sphinx
                         ;; python-sphinx-autodoc-typehints
                         python-trustme
                         python-wheel))
    (home-page "https://github.com/elastic/elastic-transport-python")
    (synopsis "Common library for Python Elastic client libraries")
    (description
     "This library was lifted from @code{elasticsearch-py} and then transformed to
be used across all Elastic services rather than only Elasticsearch.  It
provides transport classes and utilities shared among Python Elastic client
libraries.")
    ;; Apache-2.0 in setup.py and LICENSE file.
    (license license:asl2.0)))

(define-public python-elasticsearch
  (package
    (name "python-elasticsearch")
    (version "9.1.1")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
             (url "https://github.com/elastic/elasticsearch-py")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "015x73y84nyigcyg00lh32p2pfrqf834fr7clfnzymgzrrxa73jf"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list nss-certs-for-test
           python-aiohttp
           python-dateutil
           python-mock
           python-orjson
           python-pytest
           python-pytest-asyncio
           python-pytz
           python-pyyaml
           python-requests
           python-hatchling))
    (propagated-inputs
     (list python-certifi
           python-elastic-transport))
    (home-page "https://github.com/elastic/elasticsearch-py")
    (synopsis "Low-level client for Elasticsearch")
    (description "Official low-level client for Elasticsearch.  Its goal is to
provide common ground for all Elasticsearch-related code in Python; because of
this it tries to be opinion-free and very extendable.")
    ;; Apache-2.0 in setup.py and LICENSE file.
    (license license:asl2.0)))

(define-public python-engineio
  (package
    (name "python-engineio")
    (version "4.13.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/miguelgrinberg/python-engineio/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ndp68cqssjpvln958v236rg5jgpzy57vs3z45sz7xfscmbi893r"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-setuptools
           python-tornado))
    (propagated-inputs
     (list python-simple-websocket
           ;; [optional]
           python-aiohttp
           python-requests
           python-websocket-client))
    (home-page "https://github.com/miguelgrinberg/python-engineio/")
    (synopsis "Engine.IO server")
    (description "This package provides a Python implementation of the
@code{Engine.IO} realtime client and server.")
    (license license:expat)))

(define-public python-enoslib
  (package
    (name "python-enoslib")
    (version "8.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.inria.fr/discovery/enoslib")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256 "0vs6b0bnlv95mzv0rjbxqwrhzkgjkn91gqipgwdf7y4ffpz8nybg")))
    (arguments
     (list
      #:test-flags
      #~(list "enoslib/tests/unit"
              "--ignore" "enoslib/tests/unit/infra/test_utils.py"
              "--ignore-glob" "enoslib/tests/unit/infra/enos_iotlab/*")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                ;; Otherwise Ansible fails to create its config directory.
                (setenv "HOME" "/tmp"))))
          ;; Disable the sanity check, which fails with the following error:
          ;;
          ;; ContextualVersionConflict(rich 12.4.1
          ;; (/gnu/store/...-python-rich-12.4.1/lib/python3.9/site-packages),
          ;; Requirement.parse('rich[jupyter]~=12.0.0'), {'enoslib'})
          ;;
          ;; The optional jupyter dependency of rich isn't critical for
          ;; EnOSlib to work
          (delete 'sanity-check))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-ddt
           python-freezegun
           python-pytest
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list ansible
           python-cryptography
           python-grid5000
           python-jsonschema
           python-netaddr
           python-packaging
           python-requests
           python-rich
           python-sshtunnel
           python-pytz))
    (home-page "https://discovery.gitlabpages.inria.fr/enoslib/index.html")
    (synopsis "Deploy distributed testbeds on a variety of platforms")
    (description
     "EnOSlib is a library to build experimental frameworks on various
scientific testbeds.  It lets you deploy networks of machines on actual
hardware on Grid'5000 or via OpenStack, to Vagrant, Chameleon, and more.")
    (license license:gpl3+)))

(define-public python-ephemeral-port-reserve
  (package
    (name "python-ephemeral-port-reserve")
    (version "1.1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Yelp/ephemeral-port-reserve")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ifmf5zcw7mhbm73awmf5jwc4rw8lhk81mn4zp797lwkysjm38s7"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://github.com/Yelp/ephemeral-port-reserve/")
    (synopsis "Find an unused port, reliably")
    (description
     "Bind to an ephemeral port, force it into the TIME_WAIT state, and unbind
it.")
    (license license:expat)))

(define-public python-essentials-openapi
  (package
    (name "python-essentials-openapi")
    (version "1.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Neoteroi/essentials-openapi")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f3lhpkqhvv8sr1c34cvzdqkc61306m03w3jp0zdih1v6is05j8x"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-flask
           python-hatchling
           python-pydantic
           python-pytest
           python-rich))
    (propagated-inputs
     (list python-essentials
           python-httpx
           python-jinja2
           python-markupsafe
           python-pyyaml))
    (home-page "https://github.com/Neoteroi/essentials-openapi/")
    (synopsis "Generator for OpenAPI Documentation")
    (description
     "Generator for OpenAPI Documentation version 2 and 3, in JSON and YAML
formats.  Generator for other kinds of documents from OpenAPI Documentation
files.")
    (license license:expat)))

(define-public python-eventlet
  (package
    (name "python-eventlet")
    (version "0.41.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/eventlet/eventlet")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1rn8f5v08n48dh6aycdxfwz17w4xwkgny7bhy5llqn5dl0g2dw43"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 618 passed, 121 skipped, 20 deselected, 52 warnings
      #:test-flags
      #~(list
         #$@(map (lambda (test)
                   (string-append "--deselect=tests/" test))
                 (list
                  ;; dns.resolver.NoResolverConfiguration: cannot open
                  ;; /etc/resolv.conf
                  "greendns_test.py::TestProxyResolver::test_clear"
                  "greendns_test.py::TinyDNSTests::test_noraise_dns_tcp"
                  "greendns_test.py::TinyDNSTests::test_raise_dns_tcp"
                  ;; assert <built-in function gethostbyname> is <function
                  ;; gethostbyname at 0x7ffff3491120>
                  "socket_test.py::test_dns_methods_are_green"
                  ;; socket.gaierror: [Errno -8] Servname not supported for
                  ;; ai_socktype
                  "greendns_test.py::TestGetaddrinfo::test_getaddrinfo"
                  "greendns_test.py::TestGetaddrinfo::test_getaddrinfo_idn"
                  "greendns_test.py::TestGetaddrinfo::test_getaddrinfo_inet"
                  "greendns_test.py::TestGetaddrinfo::test_getaddrinfo_inet6"
                  "greendns_test.py::test_hosts_no_network"
                  ;; AssertionError: Expected single line "pass" in stdout
                  "asyncio_test.py::test_asyncio_does_not_use_greendns"
                  "greendns_test.py::test_import_rdtypes_then_eventlet"
                  "patcher_test.py::test_patcher_existing_logging_module_lock")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'avoid-OSError
            (lambda _
              ;; If eventlet tries to load greendns, an OSError is thrown when
              ;; getprotobyname is called.  Thankfully there is an environment
              ;; variable to disable the greendns import, so use it.  Note that
              ;; this error is propagated to child packages too, so enforce the
              ;; changed default.
              (substitute* "eventlet/green/socket.py"
                (("os\\.environ\\.get\\(\"EVENTLET_NO_GREENDNS\", ''\\)")
                 "os.environ.get(\"EVENTLET_NO_GREENDNS\", \"yes\")"))))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "EVENTLET_HUB" "asyncio"))))))
    (native-inputs
     (list python-hatchling
           python-hatch-vcs
           python-pytest
           python-pytest-aiohttp))
    (propagated-inputs
     (list python-dnspython
           python-greenlet))
    (home-page "https://eventlet.net")
    (synopsis "Concurrent networking library for Python")
    (description
     "Eventlet is a concurrent networking library for Python that
allows you to change how you run your code, not how you write it.
It uses @code{epoll} or @code{libevent} for highly scalable non-blocking I/O.
Coroutines ensure that the developer uses a blocking style of programming
that is similar to threading, but provide the benefits of non-blocking I/O.
The event dispatch is implicit, which means you can easily use @code{Eventlet}
from the Python interpreter, or as a small part of a larger application.

Note: In Guix, this package assumes the environment variable
@code{EVENTLET_NO_GREENDNS} defaults to @code{yes}.  To try to use it, set it
to anything else.")
    (license license:expat)))

(define-public python-extruct
  (package
    (name "python-extruct")
    (version "0.18.0")
    (source (origin
              (method git-fetch)        ;for tests
              (uri (git-reference
                    (url "https://github.com/scrapinghub/extruct")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "03qdldqrvmbsk6klq4nkxvvp3b2a0qqgqg115i3crbmialiaai45"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; 67 passed, 3 deselected
      ;; XXX: 3 tests fail with errors in assertion.
      #~(list "-k" (string-append
                    "not test_microformat"
                    " and not test_microformat"
                    " and not test_umicroformat"))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-html-text
           python-jstyleson
           python-lxml
           python-mf2py
           python-pyrdfa3
           python-rdflib
           python-w3lib))
    (home-page "https://github.com/scrapinghub/extruct")
    (synopsis "Extract embedded metadata from HTML markup")
    (description "@code{extruct} is a Python library for extracting embedded
metadata from HTML markup.  Currently, extruct supports:
@itemize
@item W3C's HTML Microdata
@item embedded JSON-LD
@item Microformat via mf2py
@item Facebook's Open Graph
@item (experimental) RDFa via rdflib
@item Dublin Core Metadata (DC-HTML-2003)
@end itemize")
    (license license:bsd-3)))

(define-public python-falcon
  (package
    (name "python-falcon")
    (version "4.0.2")
    (source
     (origin
       ;; Use git, as there are some test files missing from the PyPI release,
       ;; such as 'examples' directory.
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/falconry/falcon")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1zhyvfbz4c1bxd4vbsgk19dzih6kkzgin10lmsr32x3b4qgnwqxs"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      '(list "-k" "not slow"
             "--ignore-glob=examples/*" "--ignore-glob=bench/*" "tests")
      #:phases
      '(modify-phases %standard-phases
         (add-before 'check 'pre-check
           (lambda _
             (setenv "FALCON_ASGI_WRAP_NON_COROUTINES" "Y")
             (setenv "FALCON_TESTING_SESSION" "Y")
             (setenv "PYTHONASYNCIODEBUG" "1")
             (setenv "HOME" "/tmp"))))))
    (propagated-inputs
     (list python-mimeparse))
    (native-inputs
     (list python-aiofiles
           python-cbor2
           python-cython                ;for faster binaries
           python-fakeredis
           python-httpx
           python-mujson
           python-msgpack
           python-orjson
           python-pecan
           python-pillow
           python-pytest
           python-pytest-asyncio
           python-pyyaml
           python-rapidjson
           python-requests
           python-setuptools
           python-testtools
           python-ujson
           python-websockets
           python-wheel))
    (home-page "https://falconframework.org")
    (synopsis "Web framework for building APIs and application backends")
    (description "Falcon is a web API framework for building microservices,
application backends and higher-level frameworks.  Among its features are:
@itemize
@item Optimized and extensible code base
@item Routing via URI templates and REST-inspired resource
classes
@item Access to headers and bodies through request and response
classes
@item Request processing via middleware components and hooks
@item Idiomatic HTTP error responses
@item Straightforward exception handling
@item Unit testing support through WSGI helpers and mocks
@item Compatible with both CPython and PyPy
@item Cython support for better performance when used with CPython
@end itemize")
    (license license:asl2.0)))

(define-public python-falcon-cors
  (package
    (name "python-falcon-cors")
    (properties '((commit . "41e9f075e193c1f76b26c0a8c67ad6e87462dfa6")
                  (revision . "0")))
    (version (git-version "1.1.7"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lwcolton/falcon-cors")
             (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0iqz1i1p5xr32n34j77p2a86jmrkg1w90d2wcmmy1mhi5mgdm5gx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: The last commit's tests are incompatible with the more recent
      ;; version of python-falcon.
      #:tests? #f))
    (native-inputs
     (list python-falcon python-mock python-pynose python-setuptools))
    (home-page "https://github.com/lwcolton/falcon-cors")
    (synopsis "Falcon @dfn{cross-origin resource sharing} (CORS) library")
    (description
     "This middleware provides @dfn{cross-origin resource sharing} (CORS)
support for Falcon.  It allows applying a specially crafted CORS object to the
incoming requests, enabling the ability to serve resources over a different
origin than that of the web application.")
    (license license:asl2.0)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-falcon-minimal
  (package/inherit python-falcon
    (name "python-falcon-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-cython
           python-setuptools))
    (propagated-inputs
     (list python-mimeparse))))

(define-public python-fastapi
  (package
    (name "python-fastapi")
    (version "0.142.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "fastapi" version))
       (sha256
        (base32 "1lcjaw6qrnwrwbf7sivq7i0rq49kq85xwk105w3c5b5cz1wa972i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 3322 passed, 6 skipped, 5 xfailed
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              "--ignore=scripts"               ;not a part of FastAPI package
              ;; ImportError: cannot import name 'InMemoryLogRecordExporter'
              ;; from 'opentelemetry.sdk._logs.export'
              "--ignore=tests/test_telemetry"
              "--ignore=tests/test_tutorial/test_opentelemetry"
              ;; Failed: some snapshots in this test have incorrect values.
              (string-append "--ignore=tests/test_tutorial/"
                             "test_header_param_models/test_tutorial001.py")
              (string-append "--ignore=tests/test_tutorial/"
                             "test_header_param_models/test_tutorial003.py")
              ;; Test needs Git.
              (string-append "--deselect=tests/test_translate.py"
                             "::test_commit_translation_changes")
              ;; AssertionError: 'Path does not exist non_existent_file.py'
              "--deselect=tests/test_fastapi_cli.py::test_fastapi_cli")))
    (native-inputs
     (list python-anyio
           python-dirty-equals
           python-flask
           python-inline-snapshot
           python-pdm-backend
           python-pwdlib
           python-pyjwt
           python-pytest
           python-pytest-timeout
           python-pytest-xdist
           python-sqlalchemy
           python-sqlmodel-minimal
           python-strawberry-graphql-minimal
           python-types-orjson
           python-types-ujson))
    (propagated-inputs
     (list python-annotated-doc
           python-opentelemetry-api
           python-pydantic
           python-starlette
           python-typing-extensions
           python-typing-inspection
           ;; [optional]
           python-email-validator
           python-fastapi-cli
           ;; python-fastar
           python-httpx
           python-itsdangerous
           python-jinja2
           python-multipart
           python-opentelemetry-sdk
           ;; python-opentelemetry-exporter-otlp-proto-http
           python-orjson
           python-pydantic
           python-pydantic-extra-types
           python-pydantic-settings
           python-pyyaml
           python-ujson
           python-uvicorn))
    (home-page "https://github.com/fastapi/fastapi")
    (synopsis "Web framework based on type hints")
    (description "FastAPI provides a web API framework based on pydantic and
starlette.")
    (license license:expat)))

(define-public python-fastapi-cli
  (package
    (name "python-fastapi-cli")
    (version "0.0.32")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fastapi/fastapi-cli")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0q8z9qdqja812s845lscws744jf7smldlbpi7jlmbld1js744y28"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--deselect=tests/test_cli.py::test_script"   ;coverage test
              ;; Neds optional python-fastapi-cloud-cli.
              "--deselect=tests/test_cli.py::test_version")))
    (native-inputs
     (list python-fastapi-minimal
           python-httpx
           python-inline-snapshot
           python-pdm-backend
           python-pytest))
    (propagated-inputs
     (list python-rich-toolkit
           python-typer
           python-uvicorn
           ;; [optinal]
           ;; python-fastapi-cloud-cli              ;not packaged yet in Guix
           #;python-fastapi-new))                   ;not packaged yet in Guix
    (home-page "https://github.com/fastapi/fastapi-cli")
    (synopsis
     "Run and manage FastAPI apps from the command line with FastAPI CLI")
    (description
     "FastAPI CLI is a command line program fastapi that you can use to serve
your FastAPI app, manage your FastAPI project, and more.")
    (license license:expat)))

(define-public python-fastapi-csrf-protect
  (package
    (name "python-fastapi-csrf-protect")
    (version "0.3.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/aekasitt/fastapi-csrf-protect")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "181yawlbpd4709mamsradr9zj0jrbp4qvwfvmggs80pd36iiwyy8"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-fastapi python-itsdangerous
           python-pydantic))
    (native-inputs
     (list python-poetry-core
           python-pytest))
    (home-page "https://github.com/aekasitt/fastapi-csrf-protect")
    (synopsis "Cross-Site Request Forgery (XSRF) protection")
    (description
     "This package provides a stateless implementation of @dfn{Cross-Site
Request Forgery} (XSRF) Protection by using the Double Submit Cookie mitigation
pattern.")
    (license license:expat)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-fastapi-minimal
  (package/inherit python-fastapi
    (name "python-fastapi-minimal")
     (arguments
      (substitute-keyword-arguments arguments
        ((#:tests? #t #t) #f)))
    (native-inputs
     (list python-pdm-backend))
    (propagated-inputs
     (list python-annotated-doc
           python-opentelemetry-api
           python-pydantic
           python-starlette
           python-typing-extensions
           python-typing-inspection))))

(define-public python-fastapi-pagination
  (package
    (name "python-fastapi-pagination")
    (version "0.16.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/uriyyo/fastapi-pagination")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01ipwc7nlx9ryk1c9n3c7gjqx33m4vzhwmqx9b8ghqy5dv6p6vy5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--ignore=tests/ext")   ;run unit tests only
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-tests
            (lambda _
              ;; We don't have a package for python-cassandra or motor, but we
              ;; also don't need them as we only run the unit tests anyway.
              (substitute* "tests/conftest.py"
                (("from cassandra.*") "")
                (("from motor.*") "")))))))
    (native-inputs
     (list python-asgi-lifespan
           ;; python-cassandra                      ;not packaged yet in Guix
           python-dirty-equals
           python-faker
           python-hatchling
           python-pytest
           python-pytest-asyncio))
    (propagated-inputs
     (list python-fastapi
           python-pydantic
           python-typing-extensions
           ;; [optional]
           python-aiosqlite
           python-asyncpg
           ;; python-beanie                         ;not packaged yet in Guix
           python-django
           python-elasticsearch
           ;; python-google-cloud-firestore         ;not packaged yet in Guix
           python-greenlet
           ;; python-mongoengine                    ;not packaged yet in Guix
           ;; python-ormar                          ;not packaged yet in Guix
           python-peewee
           python-piccolo
           python-psycopg
           ;; python-scylla-driver                  ;not packaged yet in Guix
           ;; python-sqlakeyset                     ;not packaged yet in Guix
           python-sqlalchemy
           python-sqlmodel
           python-tortoise-orm))
    (home-page "https://uriyyo-fastapi-pagination.netlify.app/")
    (synopsis "FastAPI pagination library")
    (description
     "@code{fastapi-pagination} is a Python library designed to simplify
pagination in FastAPI applications.  It provides a set of utility functions
and data models to help you paginate your database queries and return
paginated responses to your clients.")
    (license license:expat)))

;;; Deprecated on <2026-10-15>.
(define-deprecated-package python-fastapi-pagination-minimal
  python-fastapi-pagination)

(define-public python-feedgen
  (package
    (name "python-feedgen")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lkiesow/python-feedgen")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1ppwxp9yck29pk2p2dlrrad6rz16l9h4fhcajp9yb7ns94fm5v3l"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-dateutil
           python-lxml))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://feedgen.kiesow.be")
    (synopsis "Atom and RSS feed generator")
    (description
     "This module can be used to generate web feeds in both Atom and RSS
format.  It also extensible and comes with an extension to produce podcasts.")
    ;; The README says that this package is released under both licenses, and
    ;; permits the user to choose whichever is more convenient to them.
    (license (list license:bsd-2
                   license:lgpl3+))))

(define-public python-flask
  (package
    (name "python-flask")
    (version "3.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pallets/flask")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "006s5rm4syg48ymmwlnrkx8f8j758waksvhdsfiqx51zv52c0p8l"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; assert 404 == 400
      ;; This test is removed on master branch.
      #~(list (string-append "--deselect=tests/test_reqctx.py"
                             "::test_bad_environ_raises_bad_request"))))
    (native-inputs
     (list python-flit-core
           python-pytest))
    (propagated-inputs
     (list python-blinker
           python-click
           python-itsdangerous
           python-jinja2
           python-markupsafe
           python-werkzeug
           ;; [optional]
           python-asgiref
           python-dotenv))
    (home-page "https://palletsprojects.com/p/flask/")
    (synopsis "Microframework based on Werkzeug, Jinja2 and good intentions")
    (description "Flask is a micro web framework based on the Werkzeug toolkit
and Jinja2 template engine.  It is called a micro framework because it does not
presume or force a developer to use a particular tool or library.")
    (license license:bsd-3)))

(define-public python-flask-assets
  ;; The latest release still depends on the abandoned flask-script, whereas
  ;; at this later commit (already 2 years old at the time of this writing)
  ;; the dependency has been lifted.
  (let ((commit "62efd23fe95ee6a86fc1cfaa98fc1e2152093557")
        (revision "1"))
    (package
      (name "python-flask-assets")
      (version (git-version "2.1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/miracle2k/flask-assets/")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "11q8vm2ipj4xrvawy9vl1l4k8kb4r72ghy1n8xrzci52v6lx8960"))))
      (build-system pyproject-build-system)
      (propagated-inputs
       (list python-flask python-webassets))
      (native-inputs
       (list nss-certs-for-test python-pytest python-setuptools python-wheel))
      (home-page "https://github.com/miracle2k/flask-assets")
      (synopsis "Asset management for Flask")
      (description "This package integrates @code{webassets} with Flask, adding
support for merging, minifying and compiling CSS and Javascript files.")
      (license license:bsd-2))))

(define-public python-flask-babel
  (package
    (name "python-flask-babel")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch) ;no tests in pypi release
       (uri (git-reference
             (url "https://github.com/python-babel/flask-babel")
             (commit (string-append "v" version))))
       (sha256
        (base32
         "19yq3f5rixbwhv7wxdarvi9hdj98a9dq8y76in9c1q3jxaigw104"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-poetry-core
           python-pytest
           python-pytest-mock))
    (propagated-inputs
     (list python-babel
           python-flask
           python-jinja2
           python-pytz))
    (home-page "https://github.com/python-babel/flask-babel")
    (synopsis "Add i18n/l10n support to Flask applications")
    (description "This package implements internationalization and localization
support for Flask.  This is based on the Python babel module as well as pytz -
both of which are installed automatically if you install this library.")
    (license license:bsd-3)))

(define-public python-flask-caching
  (package
    (name "python-flask-caching")
    (version "2.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "flask_caching" version))
       (sha256
        (base32 "1jcqgfzvqhgpngf9nhpfjs129cslh8jyczfy8kw11y7b9qdzvmv5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Tests requiring running Redis or dated python-cache.
      #~(list "--deselect=tests/test_init.py::test_init_nullcache[MemcachedCache]"
              "--deselect=tests/test_init.py::test_init_nullcache[RedisCache]"
              "--deselect=tests/test_init.py::test_init_nullcache[RedisSentinelCache]"
              "--deselect=tests/test_init.py::test_init_nullcache[SASLMemcachedCache]"
              "--deselect=tests/test_init.py::test_init_nullcache[SpreadSASLMemcachedCache]"
              "-k" "not test_client_override_reflected_on_cachelib_methods")))
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-pytest-xprocess
           python-setuptools))
    (propagated-inputs
     (list python-cachelib
           python-flask))
    (home-page "https://github.com/pallets-eco/flask-caching")
    (synopsis "Caching extension for Flask")
    (description
     "This package provides a caching support to Flask applications, it's a
fort ok https://github.com/thadeusb/flask-cache.")
    (license license:bsd-3)))

(define-public python-flask-combo-jsonapi
  ;; XXX: No updates for 3y not compatible with current version of Flask.
  (let ((commit "3cfff98ecdbadc45d25a3fd443ad67d3743be6f5")
        (revision "0"))
    (package
      (name "python-flask-combo-jsonapi")
      (version (git-version "1.1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/AdCombo/flask-combo-jsonapi")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1lp81v96qh9hdj3c95kvfaq0vy5vd8cm55j03aszc93bs8z5jg7h"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        #:tests? #f ;deprecation candidate
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'loosen-requirements
              (lambda _
                ;; Don't pin specific versions of dependencies.
                (substitute* "requirements.txt"
                  (("^(sqlalchemy|marshmallow|Flask)[=<>].*" _ dep)
                   (string-append dep "\n"))
                  (("^marshmallow_jsonapi[=<>].*")
                   "marshmallow_jsonapi_minfork\n"))
                ;; Drop support for marshmallow < 3.
                (substitute* (list "flask_combo_jsonapi/data_layers/alchemy.py"
                                   "flask_combo_jsonapi/schema.py")
                  (("from marshmallow\\.base import SchemaABC")
                   "from marshmallow import Schema")
                  (("if isinstance\\(related_schema_cls, SchemaABC\\):")
                   "if isinstance(related_schema_cls, Schema):"))
                (substitute* "tests/test_sqlalchemy_data_layer.py"
                  (("default=None")
                   "dump_default=None")
                  (("missing=")
                   "load_default=")))))))
      (propagated-inputs
       (list python-flask
             python-marshmallow
             python-marshmallow-jsonapi
             python-simplejson
             python-sqlalchemy
             python-apispec
             python-simplejson
             python-six))
      (native-inputs
       (list python-pytest python-setuptools))
      (home-page "https://github.com/AdCombo/flask-combo-jsonapi")
      (synopsis "Flask extension to quickly create JSON:API 1.0 REST Web APIs")
      (description
       "Flask-COMBO-JSONAPI is a Python Flask extension for building REST Web
APIs compliant with the @uref{https://jsonapi.org, JSON:API 1.0}
specification.

It tries to combine the power of Flask-Restless with the flexibility of
Flask-RESTful to quickly build APIs that fit the complexity of existing
real-life projects with legacy data and diverse storage providers.")
      (license license:expat))))

(define-public python-flask-compress
  (package
    (name "python-flask-compress")
    (version "1.24")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/colour-science/flask-compress")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0mid5c34r75vax1r7l2l5sjjhs6bl8rbsdmhc7kz39snq6xw3cr5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-flask-caching
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-backports-zstd
           python-brotli
           python-flask))
    (home-page "https://github.com/colour-science/flask-compress")
    (synopsis "Compress responses in a Flask app")
    (description
     "This package lets you compress Flask application responses and static
files with gzip, deflate or brotli.  Flask-Compress both adds the various
headers required for a compressed response and compresses the response data.")
    (license license:expat)))

(define-public python-flask-cors
  (package
    (name "python-flask-cors")
    (version "6.0.2")
    (source
     (origin
       (method git-fetch)               ;no tests in PyPI archive
       (uri (git-reference
             (url "https://github.com/CoryDolphin/flask-cors")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02y740h951dscgkm7ghsss1bc0m8ymsfdpsimm1j0nkl0zjl6sgm"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-version
            (lambda _
              ;; Otherwise sanity-check of dependents will fail.
              (substitute* "pyproject.toml"
                (("version = \"0\\.0\\.1\"" all)
                 (string-append "version = \"" #$version "\""))))))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-flask
           python-werkzeug))
    (home-page "https://flask-cors.readthedocs.io/en/latest/")
    (synopsis "Handle Cross-Origin Resource Sharing with Flask")
    (description
     "This package provides a Flask extension for handling @acronym{CORS,Cross
Origin Resource Sharing}, making cross-origin AJAX possible.")
    (license license:expat)))

(define-public python-flask-htmlmin
  (package
    (name "python-flask-htmlmin")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hamidfzm/Flask-HTMLmin")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ybqssnqwa9zgv61azp5r1grgnq28ypfhr80p9rp61x2z0y0zl32"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (propagated-inputs (list python-cssmin python-flask python-htmlmin2))
    (home-page "https://github.com/hamidfzm/Flask-HTMLmin")
    (synopsis "HTML response minifier for Flask")
    (description
     "Minify @code{text/html} MIME type responses when using @code{Flask}.")
    (license license:bsd-3)))

(define-public python-flask-httpauth
  (package
    (name "python-flask-httpauth")
    (version "4.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "Flask-HTTPAuth" version))
       (sha256
        (base32
         "0yh9fn6pak64has89pcy03f1cn198vkil872y5jjr53kph2qlmk6"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-flask))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-setuptools
           python-wheel))
    (home-page "https://github.com/miguelgrinberg/flask-httpauth/")
    (synopsis "Basic and Digest HTTP authentication for Flask routes")
    (description "@code{flask_httpauth} provides Basic and Digest HTTP
authentication for Flask routes.")
    (license license:expat)))

(define-public python-flask-limiter
  (package
    (name "python-flask-limiter")
    (version "4.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/alisaifee/flask-limiter")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18n12iayzw6qqys26824j5lfbphfcammpmyrvys1k0rn4xcbifln"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 155 passed, 620 deselected
      #:test-flags
      #~(list "-k" (simple-format #f "not (~a)"
                     (string-join
                      (append
                       ;; The test suite spawns storages in Docker.
                       '("memcache" "reset_unsupported")
                       '("mongo")
                       '("redis" "clear_limits"
                         "constructor_arguments_over_config"
                         "custom_key_prefix" "fallback_to_memory"))
                      " or ")))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'adjust-tests
            (lambda _
              (substitute* "pytest.ini"
                ((".*--cov=.*") ""))
              (substitute* (find-files "tests" "\\.py$")
                (("import pymemcache.*") "")
                (("import pymongo.*") "")
                (("import redis.*") "")))))))
    (native-inputs (list python-flask-restful
                         python-hatch-vcs
                         python-hatchling
                         python-hiro
                         python-pytest
                         python-pytest-check
                         python-pytest-mock))
    (propagated-inputs (list python-flask
                             python-limits
                             python-ordered-set
                             python-rich))
    (home-page "https://flask-limiter.readthedocs.org/")
    (synopsis "Rate limiting for Flask applications")
    (description
     "Flask-Limiter adds rate limiting to Flask applications.
Rate limits can be configured at different levels such as:

@itemize
@item Application wide global limits per user
@item Default limits per route
@item By blueprints
@item By class-based views
@item By individual routes
@end itemize")
    (license license:expat)))

(define-public python-flask-login
  (let ((commit "c8bba84b9ba6768e878317fc46c54bd13fa1ac07")
        (revision "0"))
    (package
      (name "python-flask-login")
      (version (git-version "0.6.3" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/maxcountryman/flask-login")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0q0ga1zwm06kvpnsf50ckmsc77959i1spx7z2y3jkbwaa4klsyli"))))
      (build-system pyproject-build-system)
      (propagated-inputs
       (list python-flask))
      (native-inputs
       ;; For tests.
       (list python-blinker
             python-flit-core
             python-mock
             python-pytest
             python-semantic-version
             python-werkzeug))
      (home-page "https://github.com/maxcountryman/flask-login")
      (synopsis "User session management for Flask")
      (description
       "@code{Flask-Login} provides user session management for Flask.  It
handles the common tasks of logging in, logging out, and remembering your
users' sessions over extended periods of time.")
      (license license:expat))))

(define-public python-flask-markdown
  (package
    (name "python-flask-markdown")
    (version "0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/dcolish/flask-markdown")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1rqqmvjc4rjal6l4y3caxw9b3157pl923h4i1ihbm0gziqv3g2hl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f  ;Tests seem to be incompatible with latest python
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-version
            (lambda _
              (substitute* "setup.py"
                (("dev")
                 #$version)))))))
    (propagated-inputs (list python-markdown python-flask))
    (native-inputs (list python-pynose python-setuptools))
    (home-page "https://github.com/dcolish/flask-markdown")
    (synopsis "Small extension to help with using Markdown in Flask")
    (description
     "Flask-Markdown supports several extensions for Markdown and integrates
into Jinja2 by default.")
    (license license:bsd-3)))

(define-public python-flask-migrate
  (package
    (name "python-flask-migrate")
    (version "4.1.0")
    (home-page "https://github.com/miguelgrinberg/flask-migrate/")
    (source (origin
              (method git-fetch)
              (uri (git-reference (url home-page)
                                  (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "09qw1hhyssa5gahm199x67d55c55m3k9m23xp2bdacwsiv8jw57g"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-flask python-alembic python-flask-sqlalchemy))
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (synopsis "SQLAlchemy database migrations for Flask programs using
Alembic")
    (description "This package contains SQLAlchemy database migration tools
for Flask programs that are using @code{python-alembic}.")
    (license license:expat)))

(define-public python-flask-multistatic
  (package
    (name "python-flask-multistatic")
    (version "1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "flask-multistatic" version))
       (sha256
        (base32
         "0p4v50rwv64wcd0zlq7rzl4waprwr4hj19s3cgf1isywa7jcisgm"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))  ; No tests upstream.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-flask))
    (home-page "https://pagure.io/flask-multistatic")
    (synopsis "Flask plugin to allow overriding static files")
    (description "@code{flask-multistatic} is a flask plugin that adds support
for overriding static files.")
    (license license:gpl3+)))

(define-public python-flask-paginate
  (package
    (name "python-flask-paginate")
    (version "2024.4.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lixxu/flask-paginate")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1q4ajwk0pzc6934g07gdryjcwi6rd9iqcwv5g5s718dfx2bj1831"))))
    (arguments
     (list #:test-backend #~'custom
           #:test-flags #~(list "tests/tests.py")))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-flask))
    (home-page "https://github.com/lixxu/flask-paginate")
    (synopsis "Simple paginate support for Flask")
    (description
     "Flask-paginate is a simple pagination extension for Flask which is
inspired by Ruby's will_paginate library.  It supports several CSS frameworks.")
    (license license:bsd-3)))

(define-public python-flask-principal
  (package
    (name "python-flask-principal")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pallets-eco/flask-principal")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hcqcj768inmyfsw1y2vk6pa9p22dh138ll809rhpz9vjz6spnqk"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-blinker))
    (native-inputs (list python-flask python-pynose python-setuptools))
    (home-page "https://github.com/pallets-eco/flask-principal")
    (synopsis "Identity management for Flask")
    (description
     "@code{flask_principal} is a identity management library for Flask.  It
supports managing both authentication and authorization data in a thread-local
variable.")
    (license license:expat)))

(define-public python-flask-restful
  (package
    (name "python-flask-restful")
    (version "0.3.10")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "Flask-RESTful" version))
        (sha256
         (base32
          "0dzckjjz3aw8nmisr5g9mnv02s2nqlhblykr9ydqzpr703pz4jpy"))))
    (build-system pyproject-build-system)
    (arguments
     ;; See <https://github.com/flask-restful/flask-restful/issues/980>.
     (list #:tests? #f))
    (propagated-inputs
     (list python-aniso8601 python-flask python-pytz))
    (native-inputs
     (list python-blinker
           python-mock
           python-pytest
           python-setuptools
           python-six))
    (home-page "https://github.com/flask-restful/flask-restful/")
    (synopsis "Flask module for creating REST APIs")
    (description
     "This package contains a Flask module for creating REST APIs.")
    (license license:bsd-3)))

(define-public python-flask-restful-swagger
  (package
    (name "python-flask-restful-swagger")
    (version "0.20.1")
    ;; XXX: Unbundle minified javascript.
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rantav/flask-restful-swagger")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ppdwn25ijf8b3zchxkvwj4ipc68v3p522i8mm51jm0w6mg5bvsh"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f)) ; No tests.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-flask-restful python-six))
    (home-page "https://github.com/rantav/flask-restful-swagger")
    (synopsis "Extract Swagger specs from Flask-Restful projects")
    (description "This package lets you extract Swagger API documentation
specs from your Flask-Restful projects.")
    (license license:expat)))

(define-public python-flask-restx
  (package
    (name "python-flask-restx")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)       ;no tests in PyPI archive
       (uri (git-reference
              (url "https://github.com/python-restx/flask-restx")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qmm3i1cdv0bvzsc1gn4ql2dsf1fbx85fk69vcmzpsdxzczmw508"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; 1214 passed, 6 skipped, 16 deselected, 3 warnings
      #:test-flags
      #~(list "--benchmark-skip"
              ;; ValueError: http://www.google.com is not a valid URL. Domain
              ;; does not exists.
              "--deselect=tests/test_inputs.py::URLTest::test_check"
              "-k" (string-join
                    ;; See: <https://github.com/python-restx/flask-restx/issues/620>.
                    (list "not test_rfc822_value"
                          "test_iso8601_value"
                          ;; assert 404 == 2000
                          "test_specs_endpoint_host_and_subdomain"
                          ;; ValueError: test@gmail.com is not a valid email
                          "test_valid_value_check")
                    " and not "))))
    (native-inputs
     (list python-blinker
           python-faker
           python-pytest
           python-pytest-benchmark
           python-pytest-flask
           python-pytest-mock
           python-setuptools))
    (propagated-inputs
     (list python-aniso8601
           python-flask
           python-importlib-resources
           python-jsonschema
           python-pytz
           python-werkzeug))
    (home-page "https://github.com/python-restx/flask-restx")
    (synopsis
     "Framework for fast, easy and documented API development with Flask")
    (description
     "Flask-RESTX is an extension for Flask that adds support for quickly building
REST APIs.  Flask-RESTX encourages best practices with minimal setup.  If you are familiar
 with Flask, Flask-RESTX should be easy to pick up.  It provides a coherent collection of
decorators and tools to describe your API and expose its documentation properly using
Swagger.")
    (license license:bsd-3)))

(define-public python-flask-seasurf
  (package
    (name "python-flask-seasurf")
    (version "2.0.0")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "Flask-SeaSurf" version))
              (sha256
               (base32
                "0g5dsm2ikv8q4qcrb2446pbs972l5wkxyfmxsriqdsl02nz06h4f"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #false)) ;there are none
    (propagated-inputs (list python-flask))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/maxcountryman/flask-seasurf/")
    (synopsis "CSRF extension for Flask")
    (description "SeaSurf is a Flask extension for preventing cross-site
request forgery (CSRF).  CSRF attacks are problematic because the mechanism
they use is relatively easy to exploit.  This extension attempts to aid you in
securing your application from such attacks.  This extension is based on the
Django middleware.")
    (license license:bsd-3)))

(define-public python-flask-session
  (package
    (name "python-flask-session")
    (version "0.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "flask_session" version))
       (sha256
        (base32
         "1zs20zpq6gxz9gsccbd2jrrbbcfvh0x9z9741gkr8dhh07mlbq10"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ; Tests require the various storage backends to be present
    (native-inputs (list python-flit-core))
    (propagated-inputs
     (list python-cachelib python-flask python-msgspec))
    (home-page "https://github.com/pallets-eco/flask-session")
    (synopsis "Adds server-side session support to your Flask application")
    (description
     "Flask-Session is an extension for Flask that adds support for
Server-side sessions, with a variety of different backends for session
storage.")
    (license license:bsd-3)))

(define-public python-flask-socketio
  (package
    (name "python-flask-socketio")
    (version "5.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/miguelgrinberg/Flask-SocketIO/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bs594bxggwn78yhf86whv6bcs8gb7mhrm5dnk5x4c3jb20nhfmm"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-redis
           python-setuptools))
    (propagated-inputs
     (list python-flask
           python-socketio))
    (home-page "https://github.com/miguelgrinberg/Flask-SocketIO/")
    (synopsis "Socket.IO integration for Flask applications")
    (description "Socket.IO integration for Flask applications")
    (license license:expat)))

(define-public python-flask-sqlalchemy
  (package
    (name "python-flask-sqlalchemy")
    ;; Released version fails tests in Python 3.12.
    (properties '((commit . "168cb4b7b50fe5176307a10d873781bfafc6eeda")
                  (revision . "0")))
    (version (git-version "3.1.1"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pallets-eco/flask-sqlalchemy")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0xw8v1540m21x9crpgb0i3rxyhh1d24ldg354vndw9cif74ls5p6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-append "not test_explicit_table[db2]"
                                  " and not test_explicit_table[db4]")
              "-W" "ignore::DeprecationWarning")))
    (native-inputs
     (list python-flit-core
           python-pytest))
    (propagated-inputs
     (list python-flask
           python-sqlalchemy))
    (home-page "https://github.com/mitsuhiko/flask-sqlalchemy")
    (synopsis "Module adding SQLAlchemy support to your Flask application")
    (description
     "This package adds SQLAlchemy support to your Flask application.")
    (license license:bsd-3)))

(define-public python-flask-wtf
  (package
    (name "python-flask-wtf")
    (version "1.2.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "Flask-WTF" version))
       (sha256
        (base32
         "0sv6hjva1fdizb7sr46230pplx8qz8rnb4bxrfy71xbc8cgfxlkr"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-flask python-flask python-itsdangerous python-wtforms))
    (native-inputs
     (list python-hatchling python-pytest))
    (home-page "https://github.com/lepture/flask-wtf")
    (synopsis "Simple integration of Flask and WTForms")
    (description "Flask-WTF integrates Flask and WTForms, including CSRF, file
upload, and reCAPTCHA.")
    (license license:bsd-3)))

(define-public python-frozenlist
  (package
    (name "python-frozenlist")
    (version "1.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aio-libs/frozenlist")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0r1kxf5b562zrn04nl912i6a8y1fyc891l1284v0zj9llb97limy"))))
    ;; XXX: Without "wheel", the 'install phase can't find the wheel.
    (outputs (list "out" "wheel"))
    (build-system pyproject-build-system)
    ;; The configuration contains explicit early calls to pytest_cov.
    (arguments (list #:test-flags #~(list  "-o" "addopts=''")))
    (native-inputs
     (list python-cython
           python-expandvars
           python-pytest
           python-setuptools
           python-tomli))
    (home-page "https://github.com/aio-libs/frozenlist")
    (synopsis "List-like data structure for Python")
    (description "@code{frozenlist.FrozenList} is a list-like structure which
implements @code{collections.abc.MutableSequence}.  It can be made immutable
by calling @code{FrozenList.freeze}.")
    (license license:asl2.0)))

(define-public python-furl
  (package
    (name "python-furl")
    (version "2.1.4")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "furl" version))
        (sha256
          (base32 "05b058xisv8kghvcpaxvssml2jjkh1cmzyrrjwk2kjb62985fxl7"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags
           #~(list "-k" (string-append "not test_hosts"
                                       " and not test_netloc"
                                       " and not test_odd_urls"))))
    (propagated-inputs
     (list python-orderedmultidict python-six))
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/gruns/furl")
    (synopsis "URL manipulation in Python")
    (description "Furl provides an easy-to-use alternative to the
@code{urllib} and @code{urlparse} modules for manipulating URLs.")
    (license license:unlicense)))

(define-public python-gdown
  (package
    (name "python-gdown")
    (version "5.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gdown" version))
       (sha256
        (base32 "11y7xx6zjipx15a5626lhiwmwb2jxp4mdcwqrnij0mfqc981ci91"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ;network access is required
    (native-inputs
     (list python-hatch-fancy-pypi-readme
           python-hatch-vcs
           python-hatchling))
    (propagated-inputs
     (list python-beautifulsoup4
           python-filelock
           python-requests
           python-tqdm))
    (home-page "https://github.com/wkentaro/gdown")
    (synopsis "Google Drive Public File/Folder Downloader")
    (description
     "This package implements a functionality to download large files
recursively from Google Drive with option to filter them by file
formats (PDF/XML/CSV).")
    (license license:expat)))

(define-public python-genshi
  (package
    (name "python-genshi")
    (version "0.7.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/edgewall/genshi")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dmf0ggp0s3371jv483kjriw9jscawxcik6q70a0wqjdfh5383i6"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-six))
    (home-page "https://genshi.edgewall.org/")
    (synopsis "Toolkit for generation of output for the web")
    (description "Genshi is a Python library that provides an integrated set
of components for parsing, generating, and processing HTML, XML or other
textual content for output generation on the web.")
    (license license:bsd-3)))

(define-public python-gevent-websocket
  (package
    (name "python-gevent-websocket")
    (version "0.10.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "gevent-websocket" version))
       (sha256
        (base32 "1c2zv2rahp1gil3cj66hfsqgy0n35hz9fny3ywhr2319d0lz7bky"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; no tests in PyPI or git
    (native-inputs
     (list python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-gevent))
    (home-page "https://gitlab.com/noppo/gevent-websocket")
    (synopsis "Websocket handler for the gevent pywsgi server")
    (description
     "Websocket handler for the gevent pywsgi server, a Python network
library.

Features include:
@itemize
@item integration on both socket level or using an abstract interface
@item RPC and PubSub framework using @acronym{WebSocket Application Messaging
Protocol, WAMP}
@item easily extendible using a simple WebSocket protocol plugin API
@end itemize")
    (license license:asl2.0)))

(define-public python-geventhttpclient
  (package
    (name "python-geventhttpclient")
    (version "2.6.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/geventhttpclient/geventhttpclient")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1r8i7j5xflssgi6bkfz6y1kz01acw8j2v1cvqr61qyylx3j7rkk7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-m" "not network")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'substitute-git-submodules
            (lambda _
              (rmdir "llhttp")
              (symlink #$(package-source (this-package-input "llhttp"))
                       "llhttp"))))))
    (native-inputs
     (list nss-certs-for-test
           python-dpkt
           python-httplib2
           python-pytest
           python-setuptools
           python-setuptools-scm))
    (inputs
     (list llhttp))
    (propagated-inputs
     (list python-brotli
           python-certifi
           python-gevent))
    (home-page "https://github.com/geventhttpclient/geventhttpclient")
    (synopsis "HTTP client library for gevent")
    (description "@code{python-geventhttpclient} is a high performance,
concurrent HTTP client library for python using @code{gevent}.")
    (license license:expat)))

(define-public python-gitlab
  (package
    (name "python-gitlab")
    (version "7.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/python-gitlab/python-gitlab")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rf1hz5n724f8sfc7g3fzfz96jsv9y145pi6gc8qscsjq3z4vi37"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--ignore=tests/unit/test_graphql.py"
              ;; XXX: Missing helper script.
              "-k" "not test_data_from_helper" "tests/unit")))
    (native-inputs
     (list python-anyio
           python-pytest
           python-responses
           python-setuptools))
    (propagated-inputs (list python-requests python-requests-toolbelt))
    (home-page "https://github.com/python-gitlab/python-gitlab")
    (synopsis "Interact with GitLab API")
    (description "This package provides an extended library for interacting
with GitLab instances through their API.")
    (license license:lgpl3+)))

(define-public python-giturlparse
  (package
    (name "python-giturlparse")
    (version "0.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/nephila/giturlparse")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fdbxp176p17sn5xc1418mz2vk00hlcsd5qmi2fdcfphqal6raan"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/nephila/giturlparse")
    (synopsis "Git URL parsing module")
    (description
     "This package provides a git URL parsing module which supports parsing
and rewriting of remote git URLs from various hosting providers.")
    (license license:asl2.0)))

(define-public python-globus-sdk
  (package
    (name "python-globus-sdk")
    (version "4.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/globus/globus-sdk-python")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d0zw9dkpdhsf9zdg3nk6b55gqwzc3v2rj76nj7999hjmq8350vh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _ (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-flaky
           python-pytest
           python-pytest-randomly
           python-responses
           python-setuptools))
    (propagated-inputs
     (list python-cryptography
           python-importlib-resources
           python-pyjwt
           python-requests))
    (home-page "https://github.com/globus/globus-sdk-python")
    (synopsis "Globus SDK for Python")
    (description
     "This package provides a SDK for convenient Pythonic interface to
@url{https://www.globus.org/, Globus} APIs.")
    (license license:asl2.0)))

(define-public python-google
  (package
    (name "python-google")
    (version "3.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "google" version))
       (sha256
        (base32 "1gncv3l11za0mpxvmpaf5n5j3jzp282rz62yml4ha4z55q930d8l"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ;There are no tests.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-beautifulsoup4))
    (home-page "https://breakingcode.wordpress.com/")
    (synopsis "Python bindings to the Google search engine")
    (description
     "This package provides Python bindings for using the Google search
engine.  Its module is called @code{googlesearch}.")
    (license license:bsd-3)))

(define-public python-google-api-client
  (package
    (name "python-google-api-client")
    (version "2.198.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/google-api-python-client")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1adjr3ylp8bwbvywxm11hs4y913pvaga0dn6nwmb3622y62zxfhg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         "-k"
         (string-join
          (list
           ;; XXX: Deprecated behavior.
           "not test_client_options_universe_configured_with_mtls"
           "test_universe_env_var_configured_with_mtls"
           ;; XXX: Requires CA certificates.
           "test_credentials_and_credentials_file_mutually_exclusive")
          " and not ")
         "tests")))
    (native-inputs
     (list python-parameterized
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-google-api-core
           python-google-auth
           python-google-auth-httplib2
           python-httplib2
           python-pyparsing
           python-uritemplate-3))
    (home-page "https://github.com/google/google-api-python-client")
    (synopsis "Core Python library for accessing Google APIs")
    (description "Python client library for Google's discovery based APIs")
    (license license:asl2.0)))

(define-public python-google-api-core
  (package
    (name "python-google-api-core")
    (version "2.29.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/googleapis/python-api-core")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ahs8abyl7719paarlnspqp8yds149w7vm3w7zz6f7q04sscd862"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: DeprecationWarning: datetime.datetime.utcfromtimestamp() is
      ;; deprecated and scheduled for removal in a future version. Use
      ;; timezone-aware objects to represent datetimes in UTC:
      ;; datetime.datetime.fromtimestamp(timestamp, datetime.UTC).
      #~(list "-W" "ignore::DeprecationWarning")))
    (propagated-inputs
     (list python-google-auth
           python-googleapis-common-protos
           python-protobuf
           python-proto-plus
           python-requests))
    (native-inputs
     (list python-mock
           python-pytest
           python-pytest-asyncio
           python-pytest-mock
           python-setuptools))
    (home-page "https://github.com/googleapis/python-api-core")
    (synopsis "Google API client core library")
    (description
     "This library defines common helpers used by all Google API clients.")
    (license license:asl2.0)))

(define-public python-google-auth
  (package
    (name "python-google-auth")
    (version "2.56.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "google_auth" version))
       (sha256
        (base32 "0lx5cw49lfjqvd9vx1vlslrxyh9q0xd6d46np5a2dab9nlqa03zr"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-aiohttp
           python-cryptography
           python-pyasn1-modules
           python-requests
           python-rsa
           python-urllib3))
    (native-inputs
     (list nss-certs-for-test
           python-aiohttp
           python-aioresponses
           python-flask
           python-freezegun
           python-grpcio
           python-oauth2client
           python-packaging
           python-pyjwt
           python-pyopenssl
           python-pytest
           python-pytest-asyncio
           python-pytest-localserver
           python-pyu2f
           python-requests
           python-responses
           python-rsa
           python-setuptools
           python-urllib3))
    (home-page "https://github.com/googleapis/google-auth-library-python")
    (synopsis "Google Authentication Library")
    (description "This library simplifies using Google's various
server-to-server authentication mechanisms to access Google APIs.")
    (license license:asl2.0)))

(define-public python-google-auth-httplib2
  (package
    (name "python-google-auth-httplib2")
    (version "0.4.0")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "google_auth_httplib2" version))
              (sha256
               (base32 "0dgdzy2ps3z71dc2b4s1fhmyx094nq0sg75sagav995p0ji31c6m"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-google-auth python-httplib2))
    (native-inputs
     (list python-pytest
           python-pyparsing
           python-pytest-localserver
           python-flask
           python-setuptools))
    (home-page "https://github.com/googleapis/google-cloud-python")
    (synopsis "Google Authentication Library: httplib2 transport")
    (description "This package provides a Google Authentication Library plugin
for httplib2 transport.")
    (license license:asl2.0)))

(define-public python-google-auth-oauthlib
  (package
    (name "python-google-auth-oauthlib")
    (version "1.2.4")
    (home-page
     "https://github.com/GoogleCloudPlatform/\
google-auth-library-python-oauthlib")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1j25kdbs2j1x23pdv4n49xl9pz2ppn55vsav65ir796kq4lf9nca"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-google-auth python-requests-oauthlib))
    (native-inputs
     (list python-click python-mock python-pytest python-setuptools))
    (synopsis "Google Authentication Library: oauthlib")
    (description "This package provides a Google Authentication Library plugin
with oauthlib.")
    (license license:asl2.0)))

(define-public python-google-cloud-core
  (package
    (name "python-google-cloud-core")
    (version "2.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/googleapis/python-cloud-core")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1d7li74cakgl9vghxfir9nxwy36980alvxwgwjg0zyla3hgj07cq"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: DeprecationWarning: datetime.datetime.utcfromtimestamp() is
      ;; deprecated and scheduled for removal in a future version. Use
      ;; timezone-aware objects to represent datetimes in UTC:
      ;; datetime.datetime.fromtimestamp(timestamp, datetime.UTC).
      #~(list "-W" "ignore::DeprecationWarning")))
    (propagated-inputs (list python-google-api-core python-google-auth))
    (native-inputs
     (list python-grpcio
           python-grpcio-status
           python-pytest
           python-setuptools))
    (home-page "https://github.com/googleapis/python-cloud-core")
    (synopsis "Google Cloud API client core library")
    (description
     "This library defines common helpers (e.g. base @code{Client} classes)
used by all of the @code{google-cloud-*} packages.")
    (license license:asl2.0)))

(define-public python-google-cloud-storage
  (package
    (name "python-google-cloud-storage")
    (version "2.19.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/googleapis/python-storage")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19w10v2j4ciwlf8j2ylm77f8z1b0kqzg8lkh9rvh2swv1zrhydpj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; XXX: Missing test_utils.retry.
         "--ignore=tests/system/"
         ;; Needs docker.
         "--ignore=tests/conformance/"
         ;; XXX: Deprecations.
         "-k" (string-join
               (list "not test_set_api_request_attr"
                     "test_create_bucket_w_custom_endpoint"
                     "test_ctor_w_api_endpoint_override"
                     "test_ctor_w_custom_endpoint_use_auth"
                     "test_list_buckets_w_custom_endpoint")
               " and not ")
         "tests")))
    (native-inputs
     (list python-googleapis-common-protos
           python-mock
           python-pytest
           python-test-utils
           python-setuptools))
    (propagated-inputs
     (list python-google-api-core
           python-google-auth
           python-google-cloud-core
           python-google-resumable-media
           python-protobuf
           python-requests))
    (home-page "https://github.com/googleapis/python-storage")
    (synopsis "Google Cloud Storage API client library")
    (description
     "Google Cloud Storage allows you to store data on Google infrastructure,
and it can be used to distribute large data objects to users via direct
download.  This package provides a Google Cloud Storage API client library for
Python.")
    (license license:asl2.0)))

(define-public python-google-resumable-media
  (package
    (name "python-google-resumable-media")
    (version "2.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url
               "https://github.com/googleapis/google-resumable-media-python")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ndida5yr06bal0m09yri80bvf8x7yy690b14ywnxl4ixi8rlh6s"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; XXX: Missing test_utils.retry.
         "--ignore-glob=tests*/system/"
         ;; XXX: md5_hash is not mock.sentinel.md5_hash
         "-k" (string-join
               (list "not test_brotli"
                     "test_constructor"
                     "test_decompress")
               " and not "))))
    (propagated-inputs (list python-google-crc32c))
    (native-inputs
     (list python-google-auth
           python-mock
           python-pytest
           python-pytest-asyncio
           python-setuptools
           python-test-utils))
    (home-page "https://github.com/googleapis/google-resumable-media-python")
    (synopsis "Utilities for Google Media Downloads and Resumable Uploads")
    (description "This package provides utilities for Google Media Downloads
and Resumable Uploads.")
    (license license:asl2.0)))

(define-public python-googleapis-common-protos
  (package
    (name "python-googleapis-common-protos")
    (version "1.66.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/googleapis/python-api-common-protos")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fb7bcmjngmwwhqrldslli6r5z3s6r2kj4ywjmdjj92d1i51c29r"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-protobuf))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/googleapis/python-api-common-protos")
    (synopsis "Common protobufs used in Google APIs")
    (description
     "This package contains Python classes generated from the common protos in
the @code{googleapis/api-common-protos} repository.")
    (license license:asl2.0)))

(define-public python-grequests
  (let ((commit "60f70e99e942a2df378b4e4f6202dcf862754c2d")
        (revision "0"))
    (package
      (name "python-grequests")
      (version (git-version "0.7.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/kennethreitz/grequests")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0132yv1rr4pmrmwasrnasqbnd80pi6rgy52608731p7lidkmxz9a"))))
      (build-system pyproject-build-system)
      (arguments
       (list
        ;; XXX: Most failing tests seem to be caused by network access,
        ;; but there is no easy/flag way to disable tests selectively.
        #:tests? #f
        #:test-backend #~'unittest
        #:test-flags #~(list "tests.py")))
      (propagated-inputs (list python-gevent python-requests))
      (native-inputs (list python-setuptools))
      (home-page "https://github.com/kennethreitz/grequests")
      (synopsis "Python library for asynchronous HTTP requests")
      (description
       "GRequests is a Python library that allows you to use @code{Requests}
with @code{Gevent} to make asynchronous HTTP Requests easily.")
      (license license:bsd-2))))

(define-public python-grid5000
  (package
    (name "python-grid5000")
    (version "1.2.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.inria.fr/msimonin/python-grid5000")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               "0px5dr6kn7i5dyy4g42vqap1zpkc4hdvg7prrxdkkl57lfhz5w61")))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; No tests.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-requests python-ipython python-pyyaml))
    (home-page "https://pypi.org/project/python-grid5000/")
    (synopsis "Grid5000 python client")
    (description
     "python-grid5000 is a python package wrapping the Grid5000 REST API.
You can use it as a library in your python project or you can explore the
Grid5000 resources interactively using the embedded shell.")
    (license license:gpl3+)))

(define-public python-guardpost
  (package
    (name "python-guardpost")
    (version "1.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Neoteroi/guardpost")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xsakqn36g2h1s5rnbaf1lasx1jn4skqhmb8kdl1k4pgxp5sczyy"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Possible timing issue, see:
      ;; <https://github.com/Neoteroi/GuardPost/issues/18>.
      #:test-flags '(list "--ignore=tests/test_jwts.py")))
    (native-inputs
     (list python-flask
           python-hatchling
           python-pytest
           python-pytest-asyncio))
    (propagated-inputs
     (list python-rodi
           ;; [optional]
           python-cryptography
           python-essentials
           python-pyjwt))
    (home-page "https://github.com/Neoteroi/GuardPost/")
    (synopsis
     "Authentication and authorization framework for Python applications")
    (description
     "GuardPost is a framework to handle authentication and
authorization in asynchronous Python applications.

Its features include

@itemize
@item Strategy to implement authentication.
@item Strategy to implement authorization.
@item Support for dependency injection
@item Built-in support for JSON Web Tokens (JWTs) authentication.
@end itemize")
    (license license:expat)))

(define-public python-gwebsockets
  (package
    (name "python-gwebsockets")
    (version "0.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sugarlabs/gwebsockets")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w422yz0qdix5xb6aqrrci1s1hy4whncspwb03m9ankqww0s1yv2"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ; No tests upstream.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-pygobject))
    (home-page "https://github.com/sugarlabs/gwebsockets")
    (synopsis "GLib based websockets server")
    (description
     "This package provides a websocket server written in Python.  It uses GIO
for network communication and hence it easily integrates with the GLib
mainloop.")
    (license license:asl2.0)))

(define-public python-habanero
  (package
    (name "python-habanero")
    (version "2.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sckott/habanero")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a842izcc8l4wb8004v92zsq1h4yc7qc2wi9am6x0f7idlx993sw"))))
    (build-system pyproject-build-system)
    (arguments
     ;; Run only a small portion of unit tests without network access
     ;; requirement.
     (list #:test-flags #~(list "test/test-filters.py")))
    (native-inputs
     (list python-hatchling
           python-pytest))
    (propagated-inputs
     (list python-httpx
           python-packaging
           python-tqdm
           python-urllib3))
    (home-page "https://github.com/sckott/habanero")
    (synopsis "Low Level Client for Crossref Search API")
    (description
     "Low Level Client for
@url{https://api.crossref.org/swagger-ui/index.html, Crossref Search API}.")
    (license license:expat)))

(define-public python-hookdns
  (package
    (name "python-hookdns")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hookdns" version))
       (sha256
        (base32 "087x12dy6slhyqwqblby2fpjdcy61yk3lqp3fplami0rmbn02fb7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-k" (string-join
                    ;; Tests requiring networking.
                    (list
                     "not test_patch_contextmanager_with_another_hostname"
                     "test_patch_contextmanager_with_another_hostname_ipv6"
                     "test_patch_contextmanager_with_ipv4"
                     "test_patch_contextmanager_with_name"
                     "test_patch_contextmanager_with_public_fqdn_and_"
                     "test_patch_contextmanager_with_unknown_hostname"
                     "test_patch_decorator_with_another_hostname"
                     "test_patch_decorator_with_another_hostname_ipv6"
                     "test_patch_decorator_with_ipv4"
                     "test_patch_decorator_with_name"
                     "test_patch_decorator_with_public_fqdn_and_a_name_for_"
                     "test_patch_decorator_with_unknown_hostname"
                     "test_real_getaddrinfo_with_name_ipv6"
                     "test_real_getaddrinfo_with_public_fqdn_ipv4"
                     "test_real_getaddrinfo_with_public_fqdn_ipv6"
                     "test_real_gethostbyname_ex_with_public_fqdn"
                     "test_real_gethostbyname_with_public_fqdn"
                     "test_real_requests_ip"
                     "test_real_requests_name"
                     "test_real_requests_with_public_fqdn"
                     "test_reentrant")
                    " and not "))))
    (native-inputs
     (list python-pytest
           python-requests
           python-setuptools
           python-wheel))
    (home-page "https://github.com/cle-b/hookdns")
    (synopsis "DNS resolution customization library")
    (description
     "HookDNS implements functionality that allows for modifying name
resolution in a Python script without any changes to the hosts file or the use
of a fake DNS resolver.")
    (license license:asl2.0)))

(define-public python-htgettoken
  (package
    (name "python-htgettoken")
    (version "2.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/fermitools/htgettoken")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10zf71i1j7w31j03lx1qn4g9kphygqpc5d8yd33s5ysrf578lwlc"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))  ;no unit tests are provided
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-gssapi python-paramiko python-urllib3))
    (home-page "https://github.com/fermitools/htgettoken")
    (synopsis "OIDC authentication tokens Python library")
    (description
     "@code{htgettoken} gets @acronym{OpenID Connect, OIDC} bearer access
tokens by interacting with a Hashicorp vault server configured for retrieving
and storing OIDC refresh tokens using the
@url{https://github.com/fermitools/htvault-config, htvault-config package}.")
    (license license:bsd-3)))

(define-public python-httpcore2
  (package
    (name "python-httpcore2")
    (version "2.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pydantic/httpx2")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05mql79icxigldzw01hs77jpgihvzjahvniwncb7ji2rqzhjr42g"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'preparation
            (lambda _
              (chdir "src/httpcore2")
              (copy-recursively "../../tests/httpcore2" "tests")
              (substitute* (find-files "tests" "\\.py$")
                (("tests\\.httpcore2") "tests")
                (("tests/httpcore2") "tests"))))
          (add-before 'build 'set-version
            (lambda _
              (substitute* "pyproject.toml"
                ((".*uv-dynamic-versioning>.*") "")
                (("source.*uv-dynamic-versioning.*") "source = 'vcs'"))
              (substitute* "httpcore2/__init__.py"
                ((".*= version\\(.*")
                 (format #f "__version__ = ~s~%" #$version))))))))
    (native-inputs
     (list python-hatch-fancy-pypi-readme
           python-hatch-vcs
           python-hatchling
           python-pytest
           python-pytest-httpbin
           python-pytest-trio))
    (propagated-inputs
     (list python-h11
           python-truststore
           ;; [optional]
           python-anyio
           python-h2
           python-socksio
           python-trio))
    (home-page "https://github.com/pydantic/httpx2")
    (synopsis "Minimal low-level HTTP client")
    (description
     "The HTTP Core package provides a minimal low-level HTTP client, which
does one thing only.  Sending HTTP requests.

Some things HTTP Core does do:
@itemize
@item Sending HTTP requests.
@item Thread-safe / task-safe connection pooling.
@item HTTP(S) proxy & SOCKS proxy support.
@item Supports HTTP/1.1 and HTTP/2.
@item Provides both sync and async interfaces.
@item Async backend support for @code{asyncio} and @code{trio}.
@end itemize")
    (license license:bsd-3)))

(define-public python-httpretty
  (package
    (name "python-httpretty")
    (version "1.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "httpretty" version))
       (sha256
        (base32 "0s1vjdaf3pk2xd0hvi5f7p3jm2rgwpbc734jdp9r50m1smfhxpi0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Only run Unit tests.
      #~(list "--ignore=tests/bugfixes"
              "--ignore=tests/functional"
              "--ignore=tests/pyopenssl"
              "-k" (string-join
                    ;; Tests pattern failing with one of these errors:
                    ;; AttributeError: '(str|bool|bytes|list|tuple)' object
                    ;; has no attribute 'should'
                    ;; AttributeError: 'function' object has no attribute
                    ;; 'when'
                    ;; AttributeError: 'AssertionBuilder' object has no
                    ;; attribute 'should_not'
                    (list "not fake_socket_passes_through"
                          "fakesock_socket"
                          "request_parse_body_when"
                          "test_Entry_class_normalizes_headers"
                          "test_has_request"
                          "test_httpretty_should_raise_proper"
                          "test_parse_request_line_connect"
                          "test_request_parse_querystring"
                          "test_request_string_representation"
                          "test_request_stubs_internals")
                    " and not "))))
    (native-inputs
     (list nss-certs-for-test
           python-freezegun
           python-mock
           python-pytest
           python-setuptools
           python-sure
           python-wheel))
    (home-page "https://httpretty.readthedocs.io")
    (synopsis "HTTP client mock for Python")
    (description
     "@code{httpretty} is a helper for faking web requests,inspired by Ruby's
@code{fakeweb}.")
    (license license:expat)))

(define-public python-httpx2
  (package
    (name "python-httpx2")
    (version "2.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pydantic/httpx2")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "05mql79icxigldzw01hs77jpgihvzjahvniwncb7ji2rqzhjr42g"))))
    (arguments
     (list
      ;; tests: 1227 passed, 200 deselected
      #:test-flags
      ;; Networking tests.
      #~(list "-k" (string-join
                    (list "not test_async_proxy_close[asyncio]"
                          "test_async_proxy_close[trio]"
                          "test_auth"
                          "test_binary"
                          "test_client_decode_text_using_autodetect"
                          "test_client_decode_text_using_explicit_encoding"
                          "test_follow_redirects"
                          "test_get"
                          "test_idna_url[http_with_custom_port]"
                          "test_idna_url[http_with_port]"
                          "test_idna_url[https_with_custom_port]"
                          "test_idna_url[https_with_port]"
                          "test_idna_url[https_without_port]"
                          "test_idna_url[idna_label_after_ascii_label]"
                          "test_idna_url[unicode_tr46_compat]"
                          "test_json"
                          "test_post"
                          "test_redirects"
                          "test_response_decode_text_using_autodetect"
                          "test_sync_proxy_close"
                          "test_url_malformed_idna_label_after_ascii_label"
                          "test_url_mixed_valid_and_malformed_idna_labels"
                          "test_verbose")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'preparation
            (lambda _
              (chdir "src/httpx2")
              (copy-recursively "../../tests/httpx2" "tests")
              (substitute* (find-files "tests" "\\.py$")
                (("tests\\.httpx2") "tests")
                (("tests/httpx2") "tests"))))
          (add-before 'build 'set-version
            (lambda _
              (substitute* "pyproject.toml"
                (("\"uv-dynamic-versioning>=0\\.8\\.0\"") "")
                (("source.*uv-dynamic-versioning.*") "source = 'vcs'")
                (("\\.uv-dynamic-versioning") ".vcs")))))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-chardet
           python-hatch-fancy-pypi-readme
           python-hatch-vcs
           python-hatchling
           python-pytest
           python-trustme
           python-uvicorn))
    (propagated-inputs
     (list python-anyio
           python-httpcore2
           python-idna
           python-truststore
           python-typing-extensions    ;Python version < 3.13
           ;; [optional]
           python-brotli
           python-click
           python-h2
           python-pygments
           python-rich
           python-socksio
           python-zstandard))
    (home-page "https://github.com/pydantic/httpx2")
    (synopsis "The next generation HTTP client")
    (description
     "HTTPX2 is a fully featured HTTP client library for Python.  It includes
an integrated command line client, has support for both HTTP/1.1 and HTTP/2,
and provides both sync and async APIs.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-httpx2-minimal
  (package/inherit python-httpx2
    (name "python-httpx2-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-hatch-fancy-pypi-readme
           python-hatch-vcs
           python-hatchling))
    (propagated-inputs
     (list python-anyio
           python-httpcore2
           python-idna
           python-truststore
           python-typing-extensions))))    ;Python version < 3.13

(define-public python-igwn-auth-utils
  (package
    (name "python-igwn-auth-utils")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://git.ligo.org/computing/software/igwn-auth-utils")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11h8a3sxlhy226gilprnm55745x8bxxvp927j6fbi5daga8rcpdb"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 112 passed, 1 skipped, 1 deselected
      #:test-flags
      ;; Failed: DID NOT RAISE <class 'netrc.NetrcParseError'>
      #~(list (string-append "--deselect=igwn_auth_utils/tests/"
                             "test_requests.py"
                             "::test_get_netrc_auth_permissions"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-dependencies
            (lambda _
              (substitute* "pyproject.toml"
                (("cryptography >=44.0.1") "cryptography >=44.0.0")))))))
    (native-inputs
     (list python-gssapi
           python-htgettoken
           python-pytest
           python-requests-mock
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-cryptography
           python-requests
           python-safe-netrc
           python-scitokens))
    (home-page "https://rtd.igwn.org/projects/igwn-auth-utils/en/stable/")
    (synopsis "Authorisation utilities for IGWN")
    (description
     "This package provides a Python library functions to simplify using
@url{https://www.ligo.org/, IGWN} authorisation credentials.")
    (license license:bsd-3)))

(define-public python-jiter
  (package
    (name "python-jiter")
    (version "0.15.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pydantic/jiter/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z2ljacsc64yykkxvjnq6rq4z56xwr8jhcw02ckv6b85kc66x63p"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules (append %cargo-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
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
          (add-after 'prepare-cargo-build-system 'chdir
            (lambda _
              (chdir "crates/jiter-python"))))))
    (native-inputs
     (append (list maturin
                   python-dirty-equals
                   python-pytest
                   rust
                   `(,rust "cargo"))
             (or (and=> (%current-target-system)
                        (compose list make-rust-sysroot))
                 '())))
    (inputs (cargo-inputs 'jiter))
    (home-page "https://github.com/pydantic/jiter/")
    (synopsis "Iterable JSON parser")
    (description
     "This package provides a fast Python iterable JSON parser, backed by Rust
libraries.")
    (license license:bsd-3)))

(define-public python-justhtml
  (package
    (name "python-justhtml")
    (version "1.13.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/emilstenstrom/justhtml")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hy5w3lr08sj3pivs46nnlfsvrd9ynmicxcrjk4sxbpg7411lyj5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatchling))
    (home-page "https://github.com/emilstenstrom/justhtml")
    (synopsis "Pure Python HTML5 parser")
    (description
     "JustHTML is a pure Python HTML5 parser.  It has a simple API and does
not require C extensions or system dependencies.")
    (license license:expat)))

(define-public python-hf-xet
  (package
    (name "python-hf-xet")
    (version "1.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/huggingface/xet-core")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bczy0a8g7fnscpz2plq2pq0b8vapx9q5sny13rs2fa04ypq992f"))
       (modules '((guix build utils)))
       (snippet #~(for-each delete-file
                            (find-files "." "Cargo\\.lock$")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules (append %cargo-build-system-modules
                                 %pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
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
          (add-after 'prepare-cargo-build-system 'chdir
            (lambda _
              (chdir "hf_xet"))))))
    (native-inputs
     (append (list maturin
                   python-pytest
                   rust
                   `(,rust "cargo"))
             (or (and=> (%current-target-system)
                        (compose list make-rust-sysroot))
                 '())))
    (inputs (cargo-inputs 'hf_xet))
    (home-page "https://github.com/huggingface/xet-core")
    (synopsis "Transfer large files with the Hugging Face Hub")
    (description
     "This package enables @code{python-huggingface-hub} to utilize xet
storage for uploading and downloading to HF Hub.  Xet storage provides
chunk-based deduplication, efficient storage/retrieval with local disk
caching, and backwards compatibility with Git LFS.  This library is not meant
to be used directly, and is instead intended to be used from
@code{python-huggingface-hub}.")
    (license license:asl2.0)))

(define-public python-huggingface-hub
  (package
    (name "python-huggingface-hub")
    (version "0.36.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/huggingface/huggingface_hub")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hgdkfp7472sp0fjm5mwsx2rdlbr2ms8mzfzs0zr501gdwr7jjki"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 470 passed, 67 skipped, 212 deselected, 49 subtests passed
      #:test-flags
      ;; We don't have sentence_transformers...
      '(list "--ignore=contrib/sentence_transformers/test_sentence_transformers.py"
             ;; ...nor do we have InquirerPy...
             "--ignore=tests/test_command_delete_cache.py"
             ;; ...or timm...
             "--ignore=contrib/timm/test_timm.py"
             ;; ...or spacy_huggingface_hub
             "--ignore=contrib/spacy/test_spacy.py"
             ;; These all require internet access
             "--ignore=tests/test_cache_no_symlinks.py"
             "--ignore=tests/test_cache_layout.py"
             "--ignore=tests/test_commit_scheduler.py"
             "--ignore=tests/test_file_download.py"
             "--ignore=tests/test_hf_api.py"
             "--ignore=tests/test_hf_file_system.py"
             "--ignore=tests/test_inference_api.py"
             "--ignore=tests/test_inference_async_client.py"
             "--ignore=tests/test_inference_client.py"
             "--ignore=tests/test_inference_text_generation.py"
             "--ignore=tests/test_login_utils.py"
             "--ignore=tests/test_offline_utils.py"
             "--ignore=tests/test_repocard.py"
             "--ignore=tests/test_repository.py"
             "--ignore=tests/test_snapshot_download.py"
             "--ignore=tests/test_utils_cache.py"
             "--ignore=tests/test_utils_git_credentials.py"
             "--ignore=tests/test_utils_http.py"
             "--ignore=tests/test_utils_pagination.py"
             "--ignore=tests/test_webhooks_server.py"
             "-k" (string-append
                   "not test_push_to_hub"
                   " and not test_from_pretrained_model_id_only"
                   " and not test_from_pretrained_model_id_and_revision"
                   ;; These all require internet access
                   " and not test_auth"
                   " and not test_oauth"
                   " and not test_utils_sha"
                   " and not test_inference_providers"
                   " and not test_xet"))
      #:phases
      '(modify-phases %standard-phases
         (add-before 'check 'pre-check
           ;; Some tests need to write to HOME.
           (lambda _ (setenv "HOME" "/tmp"))))))
    (propagated-inputs
     (list python-filelock
           python-fsspec
           python-hf-xet
           python-packaging
           python-pyyaml
           python-requests
           python-tqdm
           python-typing-extensions
           ;; [optional]
           python-typer))
    (native-inputs
     (list python-jedi
           python-pytest
           python-pytest-env
           python-pytest-mock
           python-pytest-rerunfailures
           python-setuptools
           ;; Test with minimal variants of Web frameworks.
           python-aiohttp-minimal
           python-fastapi-minimal
           python-starlette-minimal))
    (home-page "https://huggingface.co/docs/huggingface_hub/")
    (synopsis "Client library for accessing the huggingface.co hub")
    (description
     "This package provides a client library to download and publish models,
datasets and other repos on the @url{huggingface.co} hub.")
    (license license:asl2.0)))

(define-public python-kubernetes
  (package
    (name "python-kubernetes")
    (version "35.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "kubernetes" version))
       (sha256
        (base32 "1vh9bzq175fzv9av3v37lcfh37yzss2d9vxrb0a84fa2ji2d601x"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; The following tests expect a local running Kubernetes cluster.
         "--ignore=kubernetes/e2e_test"
         "--ignore=kubernetes/dynamic")))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-certifi
           python-dateutil
           python-durationpy
           python-google-auth
           python-pyyaml
           python-requests
           python-requests-oauthlib
           python-six           ;XXX: hard dependency
           python-urllib3
           python-websocket-client))
    (home-page "https://github.com/kubernetes-client/python")
    (synopsis "Python client for Kubernetes")
    (description
     "This package provides an official Python client library for
@url{http://kubernetes.io, Kubernetes}.")
    (license license:asl2.0)))

(define-public python-lazr-restfulclient
  (package
    (name "python-lazr-restfulclient")
    (version "0.14.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lazr.restfulclient" version))
       (sha256
        (base32 "1nzzmp9aaaxh25jy3wm71cpf9dfw56s4g303c8a3nij874fjmwa3"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          ;; Disable part of the test suite to avoid the lazr.authentication
          ;; requirement, which requires 'oauth', a Python 2 only library.
          (add-after 'unpack 'remove-some-checks
            (lambda _
              (with-directory-excursion "src/lazr/restfulclient/tests"
                (for-each delete-file '("test_oauth.py" "test_docs.py")))
              (substitute* "setup.py"
                (("\"(oauth|lazr\\.(authentication|restful>=0\\.11\\.0))\",")
                 ""))))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs
     (list python-setuptools
           python-testtools
           python-wheel
           python-wsgi-intercept
           python-zope-testrunner))
    (propagated-inputs
     (list python-distro
           python-httplib2
           python-oauthlib
           python-pyparsing
           python-setuptools
           python-six
           python-wadllib))
    (home-page "https://launchpad.net/lazr.restfulclient")
    (synopsis "Web client Python library extending wadlib")
    (description "This package provides a programmable client library that
adds functionality on top of @code{wadlib}.")
    (license license:lgpl3+)))

(define-public python-launchpadlib
  (package
    (name "python-launchpadlib")
    (version "2.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "launchpadlib" version))
       (sha256
        (base32 "0br4j76l83lvyrhm8psml9cqmdsn65rx48w1q1a0s1bmpf85ihml"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:phases #~(modify-phases %standard-phases
                        (add-before 'check 'set-home
                          (lambda _
                            ;; Tests require a writable home.
                            (setenv "HOME" "/tmp"))))))
    (propagated-inputs
     (list python-httplib2 python-lazr-restfulclient python-lazr-uri))
    (native-inputs (list python-pytest python-testresources python-wadllib
                         python-setuptools python-wheel))
    (home-page "https://documentation.ubuntu.com/launchpad")
    (synopsis "Python client library for Launchpad's web service")
    (description "@code{launchpadlib} is a Python library that allows
scripting Launchpad via its the web service API.")
    (license license:lgpl3+)))

(define-public python-lazr-uri
  (package
    (name "python-lazr-uri")
    (version "1.0.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "lazr_uri" version))
       (sha256
        (base32 "1vm34pw8fksc6m8fnqwh215sqdlw546cxcdga93i2l746grzc37d"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-setuptools python-zope-testrunner))
    (home-page "https://launchpad.net/lazr.uri")
    (synopsis "Python URI manipulation library")
    (description "This Python package provides a self-contained, easily
reusable library for parsing, manipulating, and generating URIs.")
    (license license:lgpl3)))

(define-public python-ldaptor
  (package
    (name "python-ldaptor")
    (version "21.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "ldaptor" version))
       (sha256
        (base32 "0n53czn5pyh8923y282spdb7xc8c9rhn0n43bczanjjx6wcynjcc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-m" "twisted.trial"
              (string-append "-j" (number->string (parallel-job-count)))
              "ldaptor")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'python-3.12-patch
            (lambda _
              (substitute* "ldaptor/config.py"
                (("SafeConfigParser")
                 "ConfigParser"))))
          (add-before 'check 'disable-failing-tests
            (lambda _
              ;; Testing with Twisted 22.4 results in infinite loop creating
              ;; temporary config files, see
              ;; <https://github.com/twisted/ldaptor/issues/238>.
              (delete-file "ldaptor/test/test_config.py")))
          (replace 'check
            (lambda* (#:key tests? test-flags #:allow-other-keys)
              (when tests?
                (apply invoke "python" test-flags)))))))
    (native-inputs
     (list python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-passlib
           python-pyopenssl
           python-service-identity ; to pass sanity check, for Twisted[tls]
           python-pyparsing
           python-twisted
           python-zope-interface))
    (home-page "https://github.com/twisted/ldaptor")
    (synopsis "Pure-Python Twisted library for LDAP")
    (description
     "This package provides a Python Twisted library for LDAP, which key
feaatures are:
@itemize
@item LDAP client logic
@item separately-accessible LDAP and BER protocol message generation/parsing
@item ASCII-format LDAP filter generation and parsing
@item LDIF format data generation
@item Samba password changing logic
@end itemize")
    (license license:expat)))

(define-public python-legacy-cgi
  (package
    (name "python-legacy-cgi")
    (version "2.6.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "legacy_cgi" version))
       (sha256
        (base32 "0hksizyq7awmwh3337zy0rmj47x6b5igzam6ffj74gbwfjfakbgj"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-poetry-core python-pytest))
    (home-page "https://github.com/jackrosenthal/legacy-cgi")
    (synopsis "Fork of the legacy standard library cgi and cgitb modules")
    (description
     "This is a fork of the standard library modules @code{cgi} and
@code{cgitb}.  They are slated to be removed from the Python standard library
in Python 3.13 by PEP-594.")
    (license license:psfl)))

(define-public python-librouteros
  (package
    (name "python-librouteros")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/luqasz/librouteros")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0in952b2idb5j8v6sxfm21gqbr5i5776w5ir0hdsxjrl2f29305v"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:build-backend "hatchling.build"
      #:test-flags
      #~(list "tests/unit")))
    (native-inputs
     (list python-hatchling
           python-pytest
           python-pytest-asyncio
           python-stamina))
    (home-page "https://github.com/luqasz/librouteros")
    (synopsis "Python implementation of MikroTik RouterOS API")
    (description
     "This package implements MikroTik's @code{RouterOS} API.")
    (license license:gpl2+)))

(define-public python-litestar
  (package
    (name "python-litestar")
    (version "2.24.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/litestar-org/litestar")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yg49qjhhq2vv6qnn4b1sizp71vjl2qd16j44370n1af6fxzfssa"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 3332 passed, 45 skipped, 1 xfailed, 8 warnings, 3 rerun
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              "--timeout=10"
              "--reruns=3"
              "--ignore=tests/e2e/"
              "--ignore=tests/examples/"
              "--ignore=tests/unit/test_middleware/"
              "--ignore=tests/unit/test_plugins/"
              ;; Tests hang.
              "--ignore=tests/unit/test_testing/test_sub_client/"
              ;; Tests miss optional dependencies.
              "--ignore=tests/unit/test_app.py"
              "--ignore=tests/unit/test_channels/test_backends.py"
              "--ignore=tests/unit/test_contrib/test_minijinja.py"
              "--ignore=tests/unit/test_contrib/test_opentelemetry.py"
              "--ignore=tests/unit/test_contrib/test_prometheus.py"
              "--ignore=tests/unit/test_contrib/test_sqlalchemy.py"
              "--ignore=tests/unit/test_dto/test_factory/test_integration.py"
              "--ignore=tests/unit/test_repository/test_generic_mock_repository.py"
              "--ignore=tests/unit/test_template/test_built_in.py"
              "--ignore=tests/unit/test_template/test_builtin_functions.py"
              "--ignore=tests/unit/test_template/test_context.py"
              "--ignore=tests/unit/test_template/test_csrf_token.py"
              "--ignore=tests/unit/test_template/test_template.py"
              "--ignore=tests/unit/test_testing/test_test_client.py"
              ;; Tests require Docker.
              "--ignore=tests/docker_service_fixtures.py"
              ;; XXX: Tests need running Redis, PostgreSQL and Valkey.
              "--ignore=tests/unit/test_stores.py"
              "--ignore=tests/unit/test_channels/test_plugin.py"
              ;; Assert 'export namespace API.
              (string-append "--deselect=tests/unit/test_openapi/"
                             "test_typescript_converter/"
                             "test_converter.py"
                             "::test_openapi_to_typescript_converter")
              ;; Tests fail find correct version or on deprecation warnings.
              #$@(map (lambda (ls) (string-append "--deselect=tests/unit/"
                                                  (string-join ls "::")))
                      '(("test_cli/test_suggestions.py"
                         "test_suggest_version")
                        ("test_connection/test_request.py"
                         "test_request_headers")
                        ("test_connection/test_websocket.py"
                         "test_websocket_headers")
                        ("test_deprecations.py"
                         "test_contrib_minijnja_deprecation")
                        ("test_deprecations.py"
                         "test_minijinja_from_state_deprecation")))
              "tests")))
    (native-inputs
     (list python-aiosqlite
           python-asyncpg
           ;; python-beanie                         ;not packaged yet in Guix
           python-beautifulsoup4
           python-fsspec
           python-hatchling
           python-httpx-sse
           python-psutil
           python-psycopg
           python-pytest
           python-pytest-asyncio
           python-pytest-lazy-fixtures
           python-pytest-mock
           python-pytest-rerunfailures
           python-pytest-timeout
           python-pytest-xdist
           python-starlette
           python-time-machine-2
           python-trio))
    (propagated-inputs
     (list python-anyio
           python-click
           python-httpx
           python-litestar-htmx
           python-msgspec
           python-multidict
           python-multipart/defnull
           python-polyfactory
           python-pyyaml
           python-rich
           python-rich-click
           python-sniffio
           python-typing-extensions
           ;; [optional]
           python-advanced-alchemy
           python-annotated-types
           python-attrs
           python-brotli
           python-cryptography
           python-email-validator
           python-jinja2
           python-jsbeautifier
           python-mako
           ;; python-minijinja                      ;not packaged yet in Guix
           ;; python-opentelemetry-instrumentation-asgi
           python-opentelemetry-sdk
           python-piccolo
           python-pydantic
           python-pydantic-extra-types
           python-pyjwt
           python-redis
           python-structlog
           python-valkey
           python-uvicorn))
    (home-page "https://litestar.dev/")
    (synopsis "Light ASGI framework")
    (description
     "Litestar is a powerful,flexible yet opinionated ASGI framework, focused
on building APIs.  It offers high-performance data validation, dependency
injection, first-class ORM integration, authorization primitives, a rich
plugin API, middleware, and much more that's needed to get applications up and
running.")
    (license license:expat)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-litestar-minimal
  (package/inherit python-litestar
    (name "python-litestar-minimal")
    (arguments (list #:tests? #f))
    (native-inputs
     (list python-hatchling))
    (propagated-inputs
     (list python-anyio
           python-click
           python-httpx
           python-litestar-htmx
           python-msgspec
           python-multidict
           python-multipart/defnull
           python-polyfactory
           python-pyyaml
           python-rich
           python-rich-click
           python-sniffio
           python-typing-extensions))))

(define-public python-litestar-htmx
  (package
    (name "python-litestar-htmx")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/litestar-org/litestar-htmx")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0brz2w2xk67v69rrj0cj0yd76x152vkyflq5cb6x3km2xn7cdgqw"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))     ;cycles with python-litestar
    (native-inputs (list python-hatchling))
    (home-page "https://github.com/litestar-org/litestar-htmx")
    (synopsis "Litestar plugin for HTMX")
    (description
     "This package provides @url{https://htmx.org/, HTMX} Integration for
Litestar.")
    (license license:expat)))

(define-public python-multipart/defnull
  (package
    (name "python-multipart-defnull")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/defnull/multipart")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kga8h03rk44nipks2dal9lrs455alfdh4rl1dmpr8q1l8fkcnia"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-flit-core python-pytest))
    (home-page "https://multipart.readthedocs.io/")
    (synopsis "Multipart/form-data parser for Python")
    (description
     "This package provides a fast incremental non-blocking parser for
multipart/form-data [HTML5, @url{https://www.rfc-editor.org/rfc/rfc7578,
RFC7578}], as well as blocking alternatives for easier use in WSGI or CGI
applications:

@itemize
@item PushMultipartParser: Fast SansIO (incremental, non-blocking) parser
suitable for ASGI, asyncio and other IO, time or memory constrained
environments.

@item MultipartParser: Streaming parser that reads from a byte stream and
yields memory- or disk-buffered MultipartPart instances.

@item WSGI Helper: High-level functions and containers for WSGI or CGI
applications with support for both multipart and urlencoded form submissions.
@end itemize

It is hosted in PyPI as @url{https://pypi.org/project/multipart/,
multipart}.")
    (license license:expat)))

(define-public python-opentelemetry-api
  (package
    (name "python-opentelemetry-api")
    (version "1.45.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "opentelemetry_api" version))
       (sha256
        (base32 "0xgvmmlrw64mcsyxsvddsz73wa426mdjawrag11bm160phcysf5a"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-typing-extensions))
    (native-inputs
     (list python-hatchling
           python-pytest
           python-opentelemetry-test-utils-bootstrap))
    (home-page "https://opentelemetry.io/docs/languages/python/")
    (synopsis "OpenTelemetry Python API")
    (description "@code{OpenTelemetry} Python API.")
    (license license:asl2.0)))

(define-public python-opentelemetry-api-bootstrap
  (hidden-package
   (package/inherit python-opentelemetry-api
     (name "python-opentelemetry-api-bootstrap")
     (arguments
      (list
       #:tests? #f))
     (native-inputs (list python-hatchling)))))

(define-public python-opentelemetry-sdk
  (package
    (name "python-opentelemetry-sdk")
    (version "1.45.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "opentelemetry_sdk" version))
       (sha256
        (base32 "1wrbfv27r2p7i85n9jln26ndqfp9fff9jlba3rirl0a5lrn4mlk3"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-opentelemetry-api
                             python-opentelemetry-semantic-conventions
                             python-typing-extensions))
    (native-inputs (list python-hatchling
                         python-opentelemetry-test-utils-bootstrap
                         python-pytest))
    (home-page "https://opentelemetry.io/docs/languages/python/")
    (synopsis "OpenTelemetry Python SDK")
    (description "@code{OpenTelemetry} Python SDK.")
    (license license:asl2.0)))

(define-public python-opentelemetry-sdk-bootstrap
  (hidden-package
   (package/inherit python-opentelemetry-sdk
     (name "python-opentelemetry-sdk-bootstrap")
     (arguments (list #:tests? #f))
     (propagated-inputs (list python-opentelemetry-api-bootstrap
                         python-opentelemetry-semantic-conventions-bootstrap))
     (native-inputs (list python-hatchling)))))

(define-public python-opentelemetry-semantic-conventions
  (package
    (name "python-opentelemetry-semantic-conventions")
    (version "0.58b0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "opentelemetry_semantic_conventions" version))
       (sha256
        (base32 "098czakcawikaspl46vy6vickw80mm2bnrspflrw8ya24r8nzm3b"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-opentelemetry-api python-typing-extensions))
    (native-inputs (list python-hatchling))
    (home-page "https://opentelemetry.io/docs/languages/python/")
    (synopsis "OpenTelemetry Semantic Conventions")
    (description "@code{OpenTelemetry} Semantic Conventions.")
    (license license:asl2.0)))

(define-public python-opentelemetry-semantic-conventions-bootstrap
  (hidden-package
   (package/inherit python-opentelemetry-semantic-conventions
     (name "python-opentelemetry-semantic-conventions-bootstrap")
     (arguments
      (list
       #:tests? #f))
     (propagated-inputs (list python-opentelemetry-api-bootstrap
                              python-typing-extensions)))))

(define-public python-opentelemetry-test-utils
  (package
    (name "python-opentelemetry-test-utils")
    (version "0.66b1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "opentelemetry_test_utils" version))
       (sha256
        (base32 "0hsrp9mzm33dag96rxh068ahplng9fnyngxxg2hkh7sbdxcz16kx"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ; No tests in the wheel.
    (propagated-inputs
     (list python-asgiref
           python-opentelemetry-api
           python-opentelemetry-sdk))
    (native-inputs (list python-hatchling))
    (home-page "https://opentelemetry.io/docs/languages/python/")
    (synopsis "Test utilities for OpenTelemetry unit tests")
    (description "Test utilities for @code{OpenTelemetry} unit tests.")
    (license license:asl2.0)))

(define-public python-opentelemetry-test-utils-bootstrap
  (hidden-package
   (package/inherit python-opentelemetry-test-utils
     (name "python-opentelemetry-test-utils-bootstrap")
     (propagated-inputs
      (list python-asgiref
            python-opentelemetry-api-bootstrap
            python-opentelemetry-sdk-bootstrap)))))

(define-public python-pathy
  (package
    (name "python-pathy")
    (version "0.11.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pathy" version))
       (sha256
        (base32 "0vbhcfg8g74g90bzmdgxr1jyvwhadvlr2w9wyvs6xxwb1dmhwgdv"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-mock
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-pathlib-abc-for-python-pathy
           python-smart-open-6
           python-typer))
    (home-page "https://github.com/justindujardin/pathy")
    (synopsis "Path interface for local and cloud bucket storage")
    (description "Pathy is a python package (with type annotations) for
working with Cloud Bucket storage providers using a @code{pathlib} interface.
It provides @code{pathlib.Path} subclasses for local and cloud bucket
storage.")
    (license license:asl2.0)))

(define-public python-portend
  (package
    (name "python-portend")
    (version "3.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "portend" version))
       (sha256
        (base32 "12b4ikxyv32n33mvm4brp74igl1mvw825x01sjvvs54y3yml17da"))))
    (build-system pyproject-build-system)
    ;; Do not test pyproject.toml with python-pytest-checkdocs as it tries to
    ;; download dependencies.
    (arguments
     '(#:test-flags '("-k" "not project")))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-tempora))
    (home-page "https://github.com/jaraco/portend")
    (synopsis "Monitor TCP ports for bound or unbound states")
    (description
     "@code{python-portend} can be used to monitor TCP ports for bound or
unbound states.  For example, waiting for a port to be occupied or freed
within a set timeout.  @code{python-portend} can also be used directly from
the command line.")
    (license license:expat)))

(define-public python-prawcore
  (package
    (name "python-prawcore")
    (version "4.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/praw-dev/prawcore")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kqqv1n9bibxfgagbyd8vl0yzrd4lr58xl59swz5v70w0kfap5fm"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; This test fails with a str rather than a bytes-like object.
      #:test-flags #~(list "-k" "not test_request__service_unavailable")))
    (native-inputs
     (list nss-certs-for-test
           python-betamax
           python-betamax-matchers
           python-betamax-serializers
           python-hatchling
           python-mock
           python-pytest
           python-testfixtures
           python-vcrpy))
    (propagated-inputs
     (list python-requests))
    (synopsis "Core component of PRAW")
    (description "PRAWcore is a low-level communication layer used by PRAW.")
    (home-page "https://praw.readthedocs.io/en/latest/")
    (license license:bsd-2)))

(define-public python-praw
  (package
    (name "python-praw")
    (version "8.0.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/praw-dev/praw")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15kwvkc6ag83p3mrfnq6ffyvbw4d3njx0dl0vv00y7724b2rpqxw"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags
           #~(list "--ignore=tests/units/models"
                   "--ignore=tests/integration/models"
                   "--ignore=tests/unit/test_config.py"
                   "--ignore=tests/integration/test_reddit.py")))
    (native-inputs
     (list nss-certs-for-test
           python-betamax
           python-betamax-matchers
           python-hatchling
           python-pytest
           python-vcrpy))
    (propagated-inputs
     (list python-defusedxml
           python-prawcore
           python-update-checker
           python-websocket-client))
    (synopsis "Python Reddit API Wrapper")
    (description "PRAW is a Python package that allows for simple access to
Reddit’s API.  It aims to be easy to use and internally follows all of Reddit’s
API rules.")
    (home-page "https://praw.readthedocs.io/en/latest/")
    (license license:bsd-2)))

(define-public python-httpauth
  (package
    (name "python-httpauth")
    (version "0.4.1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "httpauth" version))
              (sha256
               (base32
                "1m6rwvivg61l3h34hf6p6gkqmr69sb1c4k5ha379nxq0p8bfgahb"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/jonashaag/httpauth")
    (synopsis "WSGI HTTP Digest Authentication middleware")
    (description "@code{python-httpauth} is WSGI middleware that secures some/all
routes using HTTP Digest Authentication.")
    (license license:bsd-2)))

(define-public python-publicsuffixlist
  (package
    (name "python-publicsuffixlist")
    (version "1.0.2.20250202")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "publicsuffixlist" version))
       (sha256
        (base32 "0llam7g7sv08lcfgy18iph8br8ldjmy2qbjaykc9pd3z4iisb0yd"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/ko-zu/psl")
    (synopsis "Public suffix list for Python")
    (description
     "This package provides an implementation of
@url{https://publicsuffix.org/, Public Suffix List } as Python library.

Features:
@itemize
@item supports IDN (unicode and punycoded)
@item shipped with built-in PSL and an updater script
@item written in Pure Python with no library dependencies
@end itemize")
    (license license:mpl2.0)))

(define-public python-pycognito
  (package
    (name "python-pycognito")
    (version "2024.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pycognito" version))
       (sha256
        (base32 "1r1sq87spqcfgg17khgpqc2ga8m9nk10flg9h23drhy2k1kcc4g2"))))
    (build-system pyproject-build-system)
    (arguments
     ;; XXX: cycles with python-moto, bootstrap/minimal variant is required.
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-boto3
           python-envs
           python-pyjwt
           python-requests))
    (home-page "https://github.com/pvizeli/pycognito")
    (synopsis "Python library for using AWS Cognito")
    (description
     "This package provides a Python class to integrate Boto3's Cognito
client so it is easy to login users, with @acronym{Secure Remote Password,
SRP} support.")
    (license license:asl2.0)))

(define-public python-pydap
  (package
    (name "python-pydap")
    (version "3.5.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pydap/pydap")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "000b7jqjpx71miwxhbi07amyjyijq925x9x3paa7kzrr268klc2z"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 435 passed, 6 skipped
      #:test-flags
      ;; Tests need extra packaging.
      #~(list "--ignore=src/pydap/tests/test_wsgi_functions.py"
              "--ignore=src/pydap/tests/test_wsgi_ssf.py"
              ;; Network access is required.
              "--ignore=src/pydap/tests/test_client.py"
              "--ignore=src/pydap/tests/test_handlers_dap.py"
              "--ignore=src/pydap/tests/test_open_dap4_url.py"
              "--ignore=src/pydap/tests/test_virtualizarr.py")))
    (native-inputs
     (list nss-certs-for-test
           python-requests-mock
           python-pytest
           python-setuptools
           python-setuptools-scm
           python-webtest))
    (propagated-inputs
     (list python-beautifulsoup4
           python-jinja2
           python-lxml
           python-numpy
           python-requests
           python-requests-cache
           python-scipy
           python-webob
           ;; [optional]
           gunicorn
           python-docopt-ng
           ;; python-coards    ;not packaged yet in Guix
           python-fastparquet
           ;; python-gsw       ;not packaged yet in Guix
           python-netcdf4
           python-openpyxl
           python-pastedeploy
           python-werkzeug))
    (home-page "https://pydap.github.io/pydap/en/intro.html")
    (synopsis "Data Access Protocol implementation in Python")
    (description
     "This package provides a pure Python implementation of the Data Access
Protocol (DAP, aka OPeNDAP).")
    (license license:expat)))

(define-public python-pyrate-limiter
  (package
    (name "python-pyrate-limiter")
    (version "4.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/vutran1710/PyrateLimiter")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hl1zv8r87dcpw68772xmy7x7q5nsb5bgdgk0iz9cwa2i5pmfhsi"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--retries=0"
              ;; These tests have fragile timing assumptions and may fail or
              ;; hang under load.
              ;; See: <https://github.com/vutran1710/PyrateLimiter#247>.
              #$@(map (lambda (test)
                        (string-append "--deselect=tests/" test))
                      '("test_bucket_all.py::test_bucket_leak[create_sqlite_bucket]"
                        "test_bucket_all.py::test_bucket_flush[create_sqlite_bucket]"
                        "test_bucket_all.py::test_bucket_waiting"
                        "test_bucket_factory.py::test_factory_leak[create_sqlite_bucket]"
                        "test_limiter.py::test_limiter_01"
                        "test_multiprocessing.py::test_bucket_full"
                        "test_multiprocessing.py::test_limiter_delay"
                        ;; Covers the other test_mp_bucket variants as well.
                        "test_multiprocessing.py::test_mp_bucket"
                        "test_multiprocessing.py::test_sqlite_filelock_bucket"))
              ;; Keep the separate weight-zero factory test enabled.
              "-k" (string-append "not test_limiter_async_factory_get"
                                  " or test_limiter_async_factory_get_weight0"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-version
            (lambda _
              (substitute* "pyproject.toml"
                ((".*uv-dynamic-versioning>.*") "")
                (("source.*uv-dynamic-versioning.*") "source = 'vcs'"))))
          (add-before 'check 'start-test-services
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "redis-server" "--daemonize" "yes")
                (let ((dbdir (string-append (getcwd) "/pgdata")))
                  (invoke "initdb" "-D" dbdir "-A" "trust" "-U" "postgres")
                  (invoke "pg_ctl" "-D" dbdir
                          "-o" "-h 127.0.0.1 -p 5432 -k /tmp"
                          "-l" (string-append dbdir "/server.log")
                          "start"))))))))
    (native-inputs
     (list postgresql
           python-hatchling
           python-hatch-vcs
           python-pytest
           python-pytest-asyncio
           python-pytest-retry
           python-schedule
           redis))
    (propagated-inputs
     (list python-aiohttp
           python-filelock
           python-httpx
           python-httpx2
           python-psycopg
           python-psycopg-pool
           python-redis
           python-requests))
    (home-page "https://github.com/vutran1710/PyrateLimiter")
    (synopsis "Rate limiting for Python applications")
    (description
     "PyrateLimiter implements rate limiting using a leaky bucket algorithm,
with support for multiple limits and storage backends.")
    (license license:expat)))

(define-public python-python3-saml
  (package
    (name "python-python3-saml")
    (version "1.16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/SAML-Toolkits/python3-saml")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1isisymhk8zblj5942jfl0zq392q5fpjikx52nywvzb0m2dcc81b"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; 214 tests pass, 50 fail; many fail because of required Internet
      ;; access or because of assumptions about the location of test files.
      #:tests? #false))
    (native-inputs
     (list python-freezegun
           python-poetry-core))
    (inputs
     (list xmlsec-openssl))
    (propagated-inputs
     (list python-isodate
           python-lxml
           python-xmlsec))
    (home-page "https://github.com/SAML-Toolkits/python3-saml")
    (synopsis "Saml Python toolkit")
    (description
     "The SAML Python Toolkit lets you add SAML support to your Python
software.")
    (license license:expat)))

(define-public python-ovh
  (package
    (name "python-ovh")
    (version "1.1.0")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "ovh" version))
              (sha256
               (base32
                "0ygniv12lixh9rvnjcd01gzbzk2b5xwcg2a59b7964a77dd9p3qh"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ; XXX: tests require networking
    (propagated-inputs (list python-requests))
    (native-inputs (list python-setuptools))
    (home-page "https://api.ovh.com")
    (synopsis "Interact with OVHcloud APIs")
    (description "This package provides the official module to perform HTTP requests
to the OVHcloud APIs.")
    (license license:bsd-3)))

(define-public python-pyzabbix
  (package
    (name "python-pyzabbix")
    (version "1.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/lukecyca/pyzabbix")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dbs3bz1mjlvlg46ikhg5j7agwni61ljlpiziknklv95yp29n86v"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags #~(list "tests")))
    (native-inputs
     (list python-pytest
           python-requests-mock
           python-setuptools))
    (propagated-inputs
     (list python-packaging
           python-requests))
    (home-page "https://github.com/lukecyca/pyzabbix")
    (synopsis "Python interface to the Zabbix API")
    (description
     "@code{pyzabbix} is a Python module for working with the Zabbix API.")
    (license license:lgpl2.1+)))

(define-public python-requests-cache
  (package
    (name "python-requests-cache")
    (version "1.3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/requests-cache/requests-cache")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yhvidmmd02c95i1hamyy34rb3wfzgzxil2k8ay1p4r4kv7pjada"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 429 passed, 1051 warnings
      #:test-flags
      #~(list "--numprocesses" (number->string (parallel-job-count))
              ;; These tests require access to external services, e.g. MongoDB
              ;; and Redis.
              "--ignore=tests/integration")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              ;; PermissionError: [Errno 13] Permission denied:
              ;; '/homeless-shelter'
              (setenv "HOME" "/tmp"))))))
    (native-inputs
     (list python-hatchling
           python-pytest
           python-pytest-rerunfailures
           python-pytest-xdist
           python-requests-mock
           python-responses
           python-rich
           python-tenacity
           python-time-machine
           python-timeout-decorator))
    (propagated-inputs
     (list python-attrs
           python-cattrs
           python-platformdirs
           python-requests
           python-url-normalize
           python-urllib3
           ;; [optional]
           python-boto3
           python-botocore
           python-itsdangerous
           python-orjson        ;Python version < 3.14
           python-pymongo
           python-pyyaml
           python-redis
           python-ujson))
    (home-page "https://github.com/requests-cache/requests-cache")
    (synopsis "Persistent HTTP cache for Python requests")
    (description
     "This package provides a drop-in replacement for @code{requests.Session}
with caching offload to SQLite, Redis, MongoDB and AWS DynamoDB or save
responses as planin JSON/YAML file or save responses as plain JSON/YAML
files.")
    (license license:bsd-2)))

(define-public python-requests-futures
  (package
    (name "python-requests-futures")
    (version "1.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "requests_futures" version))
       (sha256
        (base32 "1njqfjmd72l5f32jvcppg2afrvb0cd8angdwmq7q0vik81wvazkb"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-greenlet
           python-pytest
           python-pytest-httpbin
           python-setuptools
           python-werkzeug))
    (propagated-inputs (list python-requests))
    (home-page "https://github.com/ross/requests-futures")
    (synopsis "Asynchronous Python HTTP for Humans")
    (description
     "This package provides and add-on the Python Requests HTTP library to run
code asynchronously.")
    (license license:asl2.0)))

(define-public python-requests-ratelimiter
  (package
    (name "python-requests-ratelimiter")
    (version "0.10.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "requests_ratelimiter" version))
       (sha256
        (base32 "0cvs1rydmaca85508dcc5jz2klqnpld38v0s477mrakcckbph6lw"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-hatchling
           python-pytest
           python-requests-cache
           python-requests-mock))
    (propagated-inputs
     (list python-pyrate-limiter
           python-requests))
    (home-page "https://github.com/JWCook/requests-ratelimiter")
    (synopsis "Rate limiting for Python Requests")
    (description
     "Requests-Ratelimiter adds per-host rate limiting to Python's Requests
library using PyrateLimiter.")
    (license license:expat)))

(define-public python-requests-unixsocket
  (package
    (name "python-requests-unixsocket")
    (version "0.4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/msabramo/requests-unixsocket")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1f0pi31xqzm3cdag4s4gpdj36x169jwc8ibqvcwqz6h9c0pklf3n"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm
           python-waitress))
    (propagated-inputs
     (list python-requests))
    (home-page "https://github.com/msabramo/requests-unixsocket")
    (synopsis "Use requests to talk HTTP via a UNIX domain socket")
    (description
     "This package provides an extension to @code{requests} which let it talk
HTTP via a UNIX domain socket.")
    (license license:asl2.0)))

(define-public python-s3path
  (package
    (name "python-s3path")
    (version "0.6.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "s3path" version))
       (sha256
        (base32 "1lp5243jjf9ngqmajgnfr1px1kmpkfmgh248xlqz0nkww4wcy1hh"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: All tests fail with error: fixture 's3_mock' not found.
      #:tests? #f))
    (native-inputs
     (list python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-boto3
           python-smart-open))
    (home-page "https://github.com/liormizr/s3path")
    (synopsis "Pathlib extension for AWS S3 Service")
    (description
     "S3Path provide a Python convenient File-System/Path like interface for
AWS S3 Service using boto3 S3 resource as a driver.")
    (license license:asl2.0)))

(define-public python-httplib2
  (package
    (name "python-httplib2")
    (version "0.31.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/httplib2/httplib2")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "0wdnf4rhw9ar8b15lzvif11ibnnpqkfif3alkhkfywy3ikk8nrxb"))))
    (build-system pyproject-build-system)
    (arguments
     (list
       #:phases
       #~(modify-phases %standard-phases
           (add-after 'unpack 'adjust-test-requirements
             (lambda _
               (substitute* "requirements-test.txt"
                 (("==") ">=")))))))
    (propagated-inputs
     (list python-pyparsing
           python-pysocks))
    (native-inputs
     (list python-cryptography
           python-mock
           python-pytest
           python-pytest-randomly
           python-pytest-timeout
           python-setuptools))
    (home-page "https://github.com/httplib2/httplib2")
    (synopsis "Comprehensive HTTP client library")
    (description
     "A comprehensive HTTP client library supporting many features left out of
other HTTP libraries.")
    (license license:expat)))

(define-public python-parfive
  (package
    (name "python-parfive")
    (version "2.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Cadair/parfive")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09kkh7kp9qy8m26zk6p7zc84yrc81pjgsi594kaa1v1n83mprl4b"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Compatibility issue with aiohttp, see:
      ;; <https://github.com/Cadair/parfive/pull/197>.
      #~(map (lambda (test) (string-append "--deselect=parfive/tests/" test))
             (list"test_downloader.py::test_retrieve_some_content"
                  "test_downloader.py::test_retry"
                  "test_downloader.py::test_explicit_checksum"
                  "test_downloader_multipart.py::test_multipart"
                  "test_downloader_multipart.py::test_multipart_with_error"
                  "test_main.py::test_run_cli_success"
                  "test_utils.py::test_head_or_get"
                  ;; Network access is required.
                  "test_downloader.py::test_ftp"
                  "test_downloader.py::test_ftp_http"
                  "test_downloader.py::test_ftp_callback_success"
                  "test_downloader.py::test_problematic_http_urls"))))
    (native-inputs
     (list python-aiofiles
           python-pytest
           python-pytest-asyncio
           python-pytest-localserver
           python-pytest-socket
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-aiohttp
           python-tqdm
           ;; [optional]
           python-aioftp))
    (home-page "https://parfive.readthedocs.io/")
    (synopsis "HTTP and FTP parallel file downloader")
    (description
     "This package provides CLI tool and Python library @code{parallel} file
downloader using asyncio. parfive can handle downloading multiple files in
parallel as well as downloading each file in a number of chunks.

asciicast demo of parfive parfive works by creating a downloader object,
appending files to it and then running the download. parfive has a synchronous
API, but uses asyncio to parallelise downloading the files.")
    (license license:expat)))

(define-public python-html2text
  (package
    (name "python-html2text")
    (version "2020.1.16")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "html2text" version))
       (sha256
        (base32 "1fvv4z6dblii2wk1x82981ag8yhxbim1v2ksgywxsndh2s7335p2"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/Alir3z4/html2text")
    (synopsis "Convert HTML into plain text")
    (description
     "html2text takes HTML and converts it into plain ASCII text
which is also valid markdown.  html2text was originally written by Aaron
Swartz.")
    (license license:gpl3+)))

(define-public python-jose
  (package
    (name "python-jose")
    (version "3.5.0")
    (home-page "https://github.com/mpdavis/python-jose")
    (source (origin
              (method git-fetch)
              (uri (git-reference (url home-page) (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0frv7r6q43mjl7s82hh8qvqpdgyfvmyq2b6aq4402riq2i238d7h"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pyasn1 python-pytest python-setuptools))
    (propagated-inputs
     (list python-cryptography python-ecdsa python-rsa))
    (synopsis "JOSE implementation in Python")
    (description
     "The @dfn{JavaScript Object Signing and Encryption} (JOSE) technologies
- JSON Web Signature (JWS), JSON Web Encryption (JWE), JSON Web Key (JWK), and
JSON Web Algorithms (JWA) - collectively can be used to encrypt and/or sign
content using a variety of algorithms.")
    (license license:expat)))

(define-public python-joserfc
  (package
    (name "python-joserfc")
    (version "1.5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "joserfc" version))
       (sha256
        (base32 "0mhwx7znnhhvxfd6l1imwga2lid8vpb5v8b10lvivv08rxbxg22f"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-cryptography))
    (native-inputs
     (list python-pycryptodome python-pytest python-setuptools))
    (home-page "https://github.com/authlib/joserfc")
    (synopsis "Python library for JOSE RFCs")
    (description
     "This package provides a Python library for JOSE RFCs, including JWS,
JWE, JWK, JWA, and JWT.")
    (license license:bsd-3)))

(define-public python-jwcrypto
  (package
    (name "python-jwcrypto")
    (version "1.5.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "jwcrypto" version))
       (sha256
        (base32 "0fdhn5jrsdxqr1yr6rmh585q4j08z1aajn392vk1l20c59v8f6kp"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-cryptography
           python-typing-extensions))
    (home-page "https://github.com/latchset/jwcrypto")
    (synopsis "Implementation of JOSE Web standards")
    (description
     "WCrypto is an implementation of the @dfn{Javascript Object Signing and
Encryption} (JOSE) Web Standards.")
    (license license:lgpl3+)))

(define-public python-pypitoken
  (package
    (name "python-pypitoken")
    (version "7.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pypitoken" version))
       (sha256
        (base32 "18hhwmdfs9y5ypl1n8z2h2ys2f52mv5xr043gzgb34mpmg0wi46x"))))
    (build-system pyproject-build-system)
    ;; There are no tests.
    (arguments (list #:tests? #false))
    (propagated-inputs (list python-jsonschema python-pymacaroons
                             python-typing-extensions))
    (native-inputs (list python-poetry-core))
    (home-page "https://pypitoken.readthedocs.io/en/latest/")
    (synopsis "Manipulate PyPI API tokens")
    (description "This package lets you manipulate PyPI API tokens.")
    (license license:expat)))

(define-public python-jsonpickle
  (package
    (name "python-jsonpickle")
    (version "4.1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/jsonpickle/jsonpickle")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02ahz44snp8d7aa3xp96afknv0hp3ji3kqbnk9mxldhdnmiayiwx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 338 passed, 23 skipped, 1 deselected, 338 warnings
      #:test-flags
      ;; Ignore benchmark tests, fuzzing and tests requiring NumPy and Pandas.
      #~(list "--ignore=benchmarking/"
              "--ignore=fuzzing/"
              "--ignore=jsonpickle/ext/numpy.py"
              "--ignore=jsonpickle/ext/pandas.py"
              "--ignore=jsonpickle/tags_pd.py"
              ;; See: <https://github.com/jsonpickle/jsonpickle/issues/601>.
              "--deselect=tests/jsonpickle_test.py::test_warnings")))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm
           python-simplejson
           tzdata-for-tests))
    (home-page "https://jsonpickle.github.io/")
    (synopsis "Serialize object graphs into JSON")
    (description
     "This package provides a Python library for serializing any arbitrary
object graph to and from JSON.")
    (license license:bsd-3)))

(define-public python-mcp
  (package
    (name "python-mcp")
    (version "1.30.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "mcp" version))
       (sha256
        (base32 "1r53nwh7idaxjdydaa20dymn3rpcmhdv2nshm9gjjp6fbxi18m24"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1327 passed, 95 skipped, 3 deselected, 1 xfailed
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; No such file or directory: 'uv'
              "--deselect=tests/client/test_config.py::test_command_execution"
              ;; McpError('Connection closed')
              (string-append "--deselect=tests/issues/test_1027"
                             "_win_unreachable_cleanup.py"
                             "::test_lifespan_cleanup_executed")
              ;; No such file or directory: 'ruff'
              (string-append "--deselect=tests/test_examples.py"
                             "::test_docs_examples[README.md:92-136]"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (substitute* "pyproject.toml"
                (("--numprocesses auto") ""))))
          (add-before 'build 'set-version
            (lambda _
              (substitute* "pyproject.toml"
                ((".*uv-dynamic-versioning>.*") "")
                (("source.*uv-dynamic-versioning.*") "source = 'vcs'")))))))
    (native-inputs
     (list nss-certs-for-test
           python-dirty-equals
           python-hatch-vcs
           python-hatchling
           python-inline-snapshot
           python-pytest
           python-pytest-examples
           python-pytest-xdist
           python-requests
           python-trio))
    (propagated-inputs
     (list python-anyio
           python-httpx
           python-httpx-sse
           python-jsonschema
           python-multipart
           python-pydantic
           python-pydantic-settings
           python-pyjwt
           python-sse-starlette
           python-starlette
           python-typing-extensions
           python-typing-inspection
           python-uvicorn
           ;; [optional]
           python-dotenv
           python-rich
           python-typer
           python-websockets))
    (home-page "https://modelcontextprotocol.io")
    (synopsis "Model Context Protocol SDK")
    (description
     "This package provides a Python Software Development Kit for the Model
Context Protocol (MCP).")
    (license license:expat)))

(define-public python-mechanicalsoup
  (package
    (name "python-mechanicalsoup")
    (version "1.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "mechanicalsoup" version))
       (sha256
        (base32 "0k1ac77ld6jyjm5fsr44399l5gmiwnz5w6s74i3qqx2scfbsgs6w"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Unclear why test fails.
      #~(list "-k" "not test_select_form_associated_elements")
      ;; The following dependencies are not directly required, the developer
      ;; only pinned versions because of vulnerabilities.  They also break
      ;; sanity-check because it checks for a python-certifi version which is
      ;; more recent than the one available in Guix.
      #:phases #~(modify-phases %standard-phases
                   (add-after 'unpack 'relax-dependencies
                     (lambda _
                       (substitute* "requirements.txt"
                         (("certifi.*") "")
                         (("urllib3.*") "")))))))
    (propagated-inputs
     (list python-beautifulsoup4 python-lxml python-requests))
    (native-inputs
     (list python-pytest
           python-pytest-flake8
           python-pytest-httpbin
           python-pytest-mock
           python-requests-mock
           python-setuptools
           python-wheel))
    (home-page "https://mechanicalsoup.readthedocs.io/")
    (synopsis "Python library for automating website interaction")
    (description
     "MechanicalSoup is a Python library for automating interaction with
websites.  It automatically stores and sends cookies, follows redirects, and can
follow links and submit forms.  It doesn’t do JavaScript.")
    (license license:expat)))

(define-public python-hypercorn
  (package
    (name "python-hypercorn")
    (version "0.18.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pgjones/hypercorn")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jdi05n5isxn0rysq242p198lz03gbwsnizzb9yp6rxr7ajapns4"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-aioquic
           python-h11
           python-h2
           python-priority
           python-pydata-sphinx-theme
           python-sphinxcontrib-mermaid
           python-tomli
           python-trio
           python-typing-extensions
           python-uvloop
           python-wsproto))
    (native-inputs
     (list nss-certs-for-test
           python-httpx
           python-pdm-backend
           python-pytest
           python-pytest-asyncio
           python-pytest-cov
           python-pytest-trio))
    (home-page "https://github.com/pgjones/hypercorn")
    (synopsis "ASGI Server based on Hyper libraries")
    (description
     "This package provides an ASGI (Asynchronous Server Gateway Interface)
Server based on Hyper libraries and inspired by @code{python-gunicorn}.")
    (license license:expat)))

(define-public python-hyperframe
  (package
    (name "python-hyperframe")
    (version "6.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hyperframe" version))
       (sha256
        (base32 "021v58w1b7mbwqkvbz11p3a4qk1sj91jnf6nmgg7ljl502590c7n"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools))
    (home-page "https://github.com/python-hyper/hyperframe")
    (synopsis "HTTP/2 framing layer for Python")
    (description
     "This library contains the HTTP/2 framing code used in the hyper project.
It provides a pure-Python codebase that is capable of decoding a binary stream
into HTTP/2 frames.")
    (license license:expat)))

(define-public python-hpack
  (package
    (name "python-hpack")
    (version "4.1.0")
    (source
     (origin
       ;; PyPI tarball is missing some files necessary for the tests.
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/python-hyper/hpack")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1kgbx38p3a48iz914dqbx7av750a3s3x5kj3rvpcbh23ah75zg5x"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools))
    (home-page "https://hyper.rtfd.org")
    (synopsis "Pure-Python HPACK header compression")
    (description
     "This module contains a pure-Python HTTP/2 header encoding (HPACK) logic
for use in Python programs that implement HTTP/2.")
    (license license:expat)))

(define-public python-h11
  (package
    (name "python-h11")
    (version "0.16.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "h11" version))
       (sha256
        (base32 "1wazxq4b4jg5001h5ypvz9pvrg80pagyd1aqm962wya5rxbbjdaf"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools))
    (home-page "https://github.com/python-hyper/h11")
    (synopsis "Pure-Python, bring-your-own-I/O implementation of HTTP/1.1")
    (description
     "This is a little HTTP/1.1 library written from scratch in Python, heavily
inspired by hyper-h2.  It's a bring-your-own-I/O library; h11 contains no IO
code whatsoever.  This means you can hook h11 up to your favorite network API,
and that could be anything you want.")
    (license license:expat)))

(define-public python-h2
  (package
    (name "python-h2")
    (version "4.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/python-hyper/h2")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00rf0ii4xgdczx5xmv1k6b65q1axvxizbnl20d5vpr512zdix36k"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1594 passed, 5 deselected
      ;; AssertionError: assert '<RemoteSettingsChanged
      ;; changed_settings:{ChangedSetting(setting=4, original_value=65536,
      ;; new_value=32768)}>' == '<RemoteSettingsChanged
      ;; changed_settings:{ChangedSetting(setting=SettingCodes.INITIAL_WINDOW_SIZE,
      ;; original_value=65536, new_value=32768)}>'
      #:test-flags
      #~(list "-k"
              (string-join
               (list "not test_remotesettingschanged_repr"
                     ;; This test exceededs the Hypothesis deadline.
                     #$@(if (target-riscv64?)
                            #~("test_changing_max_frame_size")
                            #~())
                     "test_streamreset_repr"
                     "test_settingsacknowledged_repr"
                     "test_connectionterminated_repr[None-None]"
                     "test_connectionterminated_repr[some"
                     "test_remotesettingschanged_repr"
                     "test_streamreset_repr"
                     "test_settingsacknowledged_repr"
                     "test_connectionterminated_repr[None-None]"
                     "test_connectionterminated_repr[some")
               " and not "))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-hpack
           python-hyperframe))
    (home-page "https://github.com/python-hyper/h2")
    (synopsis "HTTP/2 State-Machine based protocol implementation")
    (description
     "This module contains a pure-Python implementation of a HTTP/2 protocol
stack.  It does not provide a parsing layer, a network layer, or any rules
about concurrency.  Instead, it's a purely in-memory solution, defined in
terms of data actions and HTTP/2 frames.  This is one building block of a full
Python HTTP implementation.")
    (license license:expat)))

(define-public python-scitokens
  (package
    (name "python-scitokens")
    (version "1.9.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/scitokens/scitokens")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yfgv6f6xx2s0bnbzhzs8hqpq6d1v5bkvqdza4zl4f375flb961m"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(map (lambda (lst) (string-append "--deselect=tests/"
                                          (string-join lst "::")))
             ;; Network access is required.
             '(("test_demo.py" "TestToken" "test_empty_payload")
               ("test_demo.py" "TestToken" "test_valid_payload")
               ("test_demo.py" "TestParsedToken" "test_empty_parsed")
               ("test_demo.py" "TestParsedToken" "test_valid_parsed")
               ("test_keycache_threadsafe.py" "TestKeyCache"
                "test_clients_calling_valid_keys")
               ("test_with_http.py" "TestDeserialization"
                "test_deserialization")
               ("test_with_http.py" "TestDeserialization"
                "test_ec_deserialization")))))
    (native-inputs
     (list python-pytest python-setuptools))
    (propagated-inputs
     (list python-cryptography python-pyjwt python-requests))
    (home-page "https://scitokens.org")
    (synopsis "SciToken reference implementation library")
    (description
     "This package provides a Python library aiming to be a reference
implementation of the SciTokens' JSON Web Token (JWT) token format.

SciTokens is built on top of the PyJWT and cryptography libraries.  It aims to
provide a safe, high-level interface for token manipulation, avoiding common
pitfalls of using the underling libraries directly.")
    (license license:asl2.0)))

(define-public python-slixmpp
  (package
    (name "python-slixmpp")
    (version "1.17.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/poezio/slixmpp")
             (commit (string-append "slix-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ml590qs3siajz00f40pdxcz27d41i25ld30819qrf0n9ilqlc6n"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Use the upstream runner: it collects only tests/, skips itests/
      ;; which need a live XMPP server, and additionally runs the doctests.
      #:test-backend #~'custom
      #:test-flags #~'("run_tests.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'disable-rust-extension
            ;; Upstream marks the Rust JID implementation as optional; skip
            ;; it and use the pure Python one in slixmpp/jid.py to avoid
            ;; pulling in the Cargo dependency tree.
            (lambda _
              (substitute* "pyproject.toml"
                (("\"setuptools-rust\", ") "")
                (("\\[\\[tool\\.setuptools-rust\\.ext-modules\\]\\]")
                 "[tool.slixmpp-rust-disabled]"))))
          (add-before 'build 'set-version
            ;; setuptools-scm cannot determine the version without .git.
            (lambda _
              (setenv "SETUPTOOLS_SCM_PRETEND_VERSION" #$version))))))
    (native-inputs
     (list gnupg        ; 'gnupg' is required by the XEP-0027 tests.
           python-setuptools
           python-setuptools-scm))
    (propagated-inputs
     (list python-aiodns
           python-aiohttp
           python-cryptography
           python-defusedxml
           python-emoji
           python-pyasn1
           python-pyasn1-modules))
    (home-page "https://codeberg.org/poezio/slixmpp")
    (synopsis "XMPP library without threads")
    (description
     "Slixmpp is a XMPP library for Python 3.11+.  It is a fork of SleekXMPP.
Its goal is to only rewrite the core of the library (the low level socket
handling, the timers, the events dispatching) in order to remove all
threads.")
    (license license:expat)))

(define-public python-sockjs-tornado
  (package
    (name "python-sockjs-tornado")
    (version "1.0.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mrjoes/sockjs-tornado/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1y4wjca1776nvd0b79pz4d52i312xsyb2vahb883qmrw6s56mynk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f))     ;The only test in examples/test/test.py runs a server.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-tornado))
    (home-page "https://github.com/mrjoes/sockjs-tornado/")
    (synopsis
     "SockJS Python server implementation on top of the Tornado framework")
    (description
     "SockJS-tornado provides the server-side counterpart to a SockJS client
library, through the Tornado framework.

SockJS provides a low-latency, full-duplex, cross-domain communication channel
between a web browser and web server.")
    (license license:expat)))

(define-public python-html5lib
  (package
    (name "python-html5lib")
    (version "1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "html5lib" version))
       (sha256
        (base32 "0vqlhk0hgbsfkh7ybmby93xhlx8dq6pr5blf356ka3z2c41b9rdj"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f))    ;tests depend on dated pytest-expect
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-six
           python-webencodings
           ;; Required by Calibre 5.
           python-chardet))
    (home-page "https://github.com/html5lib/html5lib-python")
    (synopsis "Python HTML parser based on the WHATWG HTML specification")
    (description
     "Html5lib is an HTML parser based on the WHATWG HTML specification
and written in Python.")
    (license license:expat)))

(define-public python-html5-parser
  (package
    (name "python-html5-parser")
    (version "0.4.12")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kovidgoyal/html5-parser")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0axrz2x67nhsh3kijy68wwy5hx8h8418d8g2qz6f3pyxix7gw2fi"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'set-configure-flags
            (lambda _
              (setenv "CFLAGS" "-Wno-error=implicit-function-declaration"))))))
    (native-inputs (list pkg-config python-setuptools))
    (inputs (list libxml2))
    (propagated-inputs (list python-lxml python-beautifulsoup4 python-chardet))
    (home-page "https://html5-parser.readthedocs.io")
    (synopsis "Fast C-based HTML5 parsing for Python")
    (description
     "This package provides a fast implementation of the HTML5 parsing spec
for Python.  Parsing is done in C using a variant of the gumbo parser.  The
gumbo parse tree is then transformed into an lxml tree, also in C, yielding
parse times that can be a thirtieth of the html5lib parse times.")
    ;; src/as-python-tree.[c|h] are licensed GPL3.  The other files
    ;; indicate ASL2.0, including the LICENSE file for the whole project.
    (license (list license:asl2.0 license:gpl3))))

(define-public python-html5tagger
  (package
    (name "python-html5tagger")
    (version "2.0.0")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "html5tagger" version))
              (sha256
               (base32
                "090nmjhr0yj3x5iy9zmbmv07dpxn234dqpi2lglk0fa4aj83rvhd"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;no tests in PyPI or Git
    (native-inputs
     (list python-hatch-vcs python-hatchling))
    (home-page "https://github.com/sanic-org/html5tagger")
    (synopsis "Create HTML documents from Python")
    (description
     "@code{html5tagger} provides a simplified HTML5 syntax that can
be written directly in Python without templates.")
    (license license:unlicense)))

(define-public python-minio
  (package
    (name "python-minio")
    (version "7.1.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/minio/minio-py")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01734ki3p7844dya366hy1kvmmgy3xr0l0zbkchnnv4p611510vc"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: requires network access.
      #~(list "--ignore=tests/unit/credentials_test.py")))
    (native-inputs (list python-pytest python-setuptools))
    (propagated-inputs
     (list python-certifi python-dateutil python-pytz python-urllib3))
    (home-page "https://github.com/minio/minio-py")
    (synopsis "Programmatically access Amazon S3 from Python")
    (description
     "This package provides a Python library for interacting with any
Amazon S3 compatible object storage server.")
    (license license:asl2.0)))

(define-public python-pycrdt
  (package
    (name "python-pycrdt")
    (version "0.14.13")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/y-crdt/pycrdt")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00a7cind32b831qlyzm566ihalvcymfa0gij7dhm998ixvx9spj2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules `(,@%cargo-build-system-modules
                           ,@%pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
      #:test-flags #~(list "--ignore=tests/test_types.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("requires = \\[\"maturin>=.*\"\\]")
                 "requires = [\"maturin\"]"))))
          (add-after 'unpack 'prepare-cargo-build-system
            (lambda args
              (for-each
               (lambda (phase)
                 (format #t "Running cargo phase: ~a~%" phase)
                 (apply (assoc-ref cargo:%standard-phases phase)
                        #:cargo-target #$(cargo-triplet)
                        args))
               '(unpack-rust-crates
                 configure
                 check-for-pregenerated-files
                 patch-cargo-checksums)))))))
    (propagated-inputs
     (list python-anyio
           python-typing-extensions))
    (inputs (cargo-inputs 'pycrdt))
    (native-inputs
     (append
      (list maturin
            python-pydantic
            python-pytest
            rust
            `(,rust "cargo"))
      (or (and=> (%current-target-system)
                 (compose list make-rust-sysroot))
          '())))
    (home-page "https://github.com/y-crdt/pycrdt")
    (synopsis "Python CRDTs library ported from Yjs framework")
    (description
     "Conflict-free Replicated Data Types (CRDTs) allow creating shared
documents that can automatically merge changes made concurrently on different
copies of the data.  When the data lives on different machines, they make it
possible to build distributed systems that work with local data, leaving the
synchronization and conflict resolution with remote data to the CRDT
algorithm, which ensures that all data replicas eventually converge to the
same state.

This is a Python CRDT library that provides bindings for Yrs, the Rust port of
the Yjs framework.")
    (license license:expat)))

(define-public python-pycrdt-store
  (package
    (name "python-pycrdt-store")
    (version "0.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/y-crdt/pycrdt-store")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18yvv5lgxb4v0qlbi8bbkcm1666nxbkmhbx445sxpzab7027fl1a"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-anyio
           python-pycrdt
           python-sqlite-anyio))
    (native-inputs
     (list python-hatchling
           python-pytest
           python-pytest-rerunfailures
           python-trio))
    (home-page "https://github.com/y-crdt/pycrdt-store")
    (synopsis "Persistent storage for pycrdt")
    (description
     "This package provides a persistent storage feature for
@code{python-pycrdt}.")
    (license license:expat)))

(define-public python-pycrdt-websocket
  (package
    (name "python-pycrdt-websocket")
    (version "0.16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/y-crdt/pycrdt-websocket")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bcxivdra0v5fwlz3hcz98vxi61884bfvcwifsdp3mji28iprv22"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; These tests require the unpackaged Yjs.
      #:test-flags #~(list "--deselect=tests/test_pycrdt_yjs.py")))
    (propagated-inputs
     (list python-anyio
           python-pycrdt
           python-pycrdt-store))
    (native-inputs
     (list nss-certs-for-test
           python-hatchling
           python-hypercorn
           python-httpx-ws
           python-pytest))
    (home-page "https://github.com/y-crdt/pycrdt-websocket")
    (synopsis "WebSocket connector for pycrdt")
    (description "This package provides an asynchronous @code{WebSocket}
connector for @code{python-pycrdt}.")
    (license license:expat)))

(define-public python-pycurl
  (package
    (name "python-pycurl")
    (version "7.48.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pycurl/pycurl")
             (commit (string-append
                      "REL_" (string-replace-substring version "." "_")))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06d6fji6qmiimfnfgfxqnq4hj245q5ipcfvr1csm53ly1sa3jcfy"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:test-flags
       ;; The test suite is not thread safe:
       ;; - some tests want to use the same port: address already in use
       ;; - some tests use signal.Signal, i.e. main-thread only
       (list "-k" (string-append
                   ;; OSError: tests/fake-curl/libcurl/with_gnutls.so: cannot
                   ;; open shared object file: No such file or directory
                   "not test_libcurl_ssl_gnutls"
                   ;; OSError: tests/fake-curl/libcurl/with_nss.so: cannot
                   ;; open shared object file: No such file or directory
                   " and not test_libcurl_ssl_nss"
                   ;; OSError: tests/fake-curl/libcurl/with_openssl.so: cannot
                   ;; open shared object file: No such file or directory
                   " and not test_libcurl_ssl_openssl"
                   ;; AssertionError: proc.returncode == 130
                   " and not test_sigint"))
       #:phases (modify-phases %standard-phases
                  (add-before 'build 'configure-tls-backend
                    (lambda _
                      ;; XXX: PycURL fails to automatically determine which
                      ;; TLS backend to use when cURL is built with
                      ;; --disable-static.  See setup.py and
                      ;; <https://github.com/pycurl/pycurl/pull/147>.
                      (setenv "PYCURL_SSL_LIBRARY" "gnutls"))))))
    (native-inputs
     (list python-bottle
           python-flaky
           python-flask
           python-numpy
           python-pytest
           python-setuptools
           python-websockets))
    (inputs
     (list curl gnutls))
    (home-page "https://pycurl.github.io/")
    (synopsis "Lightweight Python wrapper around libcurl")
    (description "Pycurl is a lightweight wrapper around libcurl.  It provides
high-speed transfers via libcurl and frequently outperforms alternatives.")

    ;; Per 'README.rst', this is dual-licensed: users can redistribute pycurl
    ;; under the terms of LGPLv2.1+ or Expat.
    (license (list license:lgpl2.1+ license:expat))))

(define-public python-stamina
  (package
    (name "python-stamina")
    (version "25.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/hynek/stamina")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "100iadhzmxbavk0ras3srnagh9af5pxbqrm4mrrkyy69knih9jiy"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-anyio
           python-dirty-equals
           python-hatch-fancy-pypi-readme
           python-hatch-vcs
           python-hatchling
           python-structlog))
    (propagated-inputs
     (list python-tenacity
           python-typing-extensions))
    (home-page "https://github.com/hynek/stamina")
    (synopsis "Retries library for Python")
    (description
     "@code{stamina} is an opinionated wrapper around the
@url{https://tenacity.readthedocs.io/en/latest/, Tenacity} package.")
    (license license:expat)))

(define-public python-strawberry-graphql
  (package
    (name "python-strawberry-graphql")
    (version "0.332.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/strawberry-graphql/strawberry")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ch0lvsqx918mzasnp23xyppgdfclyz28ji627xnv5c1lvflxj64"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 5052 passed, 227 skipped, 105 xfailed, 19 xpassed, 4274 warnings
      #:test-flags
      #~(list "-m" "not channels"
              "--numprocesses" (number->string (parallel-job-count))
              "--ignore=tests/benchmarks/"
              "--ignore=tests/experimental/pydantic/test_fields.py"
              "--ignore=tests/test_benchmark_contracts.py"
              ;; TypeError: expected str, bytes or os.PathLike object, not
              ;; NoneType
              (string-append "--deselect=tests/schema/test_lazy/"
                             "test_lazy_generic.py"
                             "::test_lazy_types_loaded_from_same_module[cli]"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'pre-check
            (lambda _
              (setenv "PYTHONPATH" ".")
              (setenv "DJANGO_SETTINGS_MODULE"
                      "tests.django.django_settings"))))))
    (native-inputs
     (list python-asgiref
           python-freezegun
           python-inline-snapshot
           python-libcst
           python-multipart
           python-opentelemetry-sdk
           python-pyinstrument
           python-pytest
           python-pytest-asyncio
           python-pytest-django
           python-pytest-emoji
           python-pytest-mock
           python-pytest-snapshot
           python-pytest-xdist
           python-sanic-testing
           python-setuptools
           python-typer
           python-uv-build
           python-uvicorn
           ;; Test with minimal variants of Web frameworks.
           python-django-minimal
           python-fastapi-minimal
           python-litestar-minimal
           python-sanic-minimal))
    (propagated-inputs
     (list python-cross-web
           python-graphql-core
           python-packaging
           python-dateutil
           python-typing-extensions))
    (home-page "https://strawberry.rocks/")
    (synopsis "Python GraphQL library based on dataclasses")
    (description
     "Strawberry is a Python library for GraphQL that aims to stay close to
the GraphQL specification and allow for a more natural way of defining GraphQL
schemas.")
    (license license:expat)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-strawberry-graphql-minimal
  (package/inherit python-strawberry-graphql
    (name "python-strawberry-graphql-minimal")
    (arguments (list #:tests? #f))
    (native-inputs (list python-uv-build))
    (propagated-inputs
     (list python-cross-web-minimal
           python-graphql-core
           python-packaging
           python-dateutil
           python-typing-extensions))))

(define-public python-stripe
  (package
    (name "python-stripe")
    (version "13.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/stripe/stripe-python")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f0d1hqias3qylrhk56w055lqrlzjs9s7wxva30v54ykmn9nj6dx"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f))  ;; tests require network
    (native-inputs
     (list python-flit-core))
    (propagated-inputs
     (list python-httpx
           python-requests))
    (home-page "https://github.com/stripe/stripe-python")
    (synopsis "Python bindings for the Stripe financial services' API")
    (description "This package provides access to the Stripe financial
services' API.  It includes a pre-defined set of classes for API resources
that initialize themselves dynamically from API responses which makes it
compatible with a wide range of versions of the Stripe API.")
    (license license:expat)))

(define-public python-stripe-12
  (hidden-package
   (package/inherit python-stripe
     (name "python-stripe")
     (version "12.5.1")
     (source
      (origin
        (inherit (package-source python-stripe))
        (uri (git-reference
               (url "https://github.com/stripe/stripe-python")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256 (base32
                 "0jgixfb8ydlx387vm7rdaqrzsiqbvi99nszrpb1ghjqyn755xigd"))))
     (native-inputs
      (list python-setuptools)))))

(define-public python-tldextract
  (package
    (name "python-tldextract")
    (version "5.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "tldextract" version))
       (sha256
        (base32 "02c6cyh8f3dagcw786m9nl5y0n3xa98p5mb7d7xfr84l2l5bglmk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("\"requests-file.*\",")
                 "\"requests-file\",")))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-pytest-mock
           python-responses
           python-setuptools
           python-setuptools-scm
           python-syrupy))
    (propagated-inputs
     (list python-filelock
           python-idna
           python-requests
           python-requests-file))
    (home-page "https://github.com/john-kurkowski/tldextract")
    (synopsis
     "Separate the TLD from the registered domain and subdomains of a URL")
    (description
     "TLDExtract accurately separates the TLD from the registered domain and
subdomains of a URL, using the Public Suffix List.  By default, this includes
the public ICANN TLDs and their exceptions.  It can optionally support the
Public Suffix List's private domains as well.")
    (license license:bsd-3)))

(define-public python-tracerite
  (package
    (name "python-tracerite")
    (version "2.5.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "tracerite" version))
       (sha256
        (base32 "087i51ybbj62nx5jzx8znhqb6cd7279mi7v9j6lrxf8lhb81nr3r"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;no tests in PyPI or Git
    (native-inputs
     (list python-hatch-vcs python-hatchling))
    (propagated-inputs
     (list python-html5tagger))
    (home-page "https://github.com/sanic-org/tracerite")
    (synopsis "Human-readable HTML tracebacks")
    (description
     "@code{tracerite} converts Python tracebacks into useful error messages
in human-readable HTML format.")
    (license license:unlicense)))

(define-public python-trio-websocket
  (package
    (name "python-trio-websocket")
    (version "0.12.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/HyperionGray/trio-websocket")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lm712gakpskcn3adna22kj8m1hspz9l68pmlziklr0ycphmyqac"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-trio
           python-setuptools
           python-trustme))
    (propagated-inputs
     (list python-outcome
           python-trio
           python-wsproto))
    (home-page "https://github.com/HyperionGray/trio-websocket")
    (synopsis "WebSocket library for Trio")
    (description "This library implements both server and client aspects of
the @url{https://tools.ietf.org/html/rfc6455, the WebSocket protocol},
striving for safety, correctness, and ergonomics.  It is based on the
@url{https://wsproto.readthedocs.io/en/latest/, wsproto project}, which is a
@url{https://sans-io.readthedocs.io/, Sans-IO} state machine that implements
the majority of the WebSocket protocol, including framing, codecs, and events.
This library handles I/O using @url{https://trio.readthedocs.io/en/latest/,
the Trio framework}.")
    (license license:expat)))

(define-public python-txacme
  ;; 0.9.3 tag was placed in 2020 and there a lot of changes providing
  ;; compatibility with twisted, use the latest commit from trunk branch.
  ;;
  ;;See: <https://github.com/twisted/txacme/issues/165>.
  (let ((commit "ac18f92f6dde971a6b38f2ecfae44665815db583")
        (revision "0"))
    (package
      (name "python-txacme")
      (version (git-version "0.9.3" revision commit))
      (source
       (origin
         (method git-fetch)               ;no fresh release in PyPI
         (uri (git-reference
                (url "https://github.com/twisted/txacme")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0mgdfxldv8qflbn75ywslbarnd4i3l7c4krs4aibl2dpryclsjzs"))))
      (build-system pyproject-build-system)
      (arguments
       (list #:test-backend #~'custom
             #:test-flags #~(list "-m" "twisted.trial" "txacme")))
      (native-inputs
       (list python-setuptools))
      (propagated-inputs
       (list python-acme
             python-attrs
             python-eliot
             python-josepy
             python-pem
             python-treq
             python-twisted
             python-txsni))
      (home-page "https://github.com/twisted/txacme")
      (synopsis "Twisted implexmentation of the ACME protocol")
      (description
       "ACME is Automatic Certificate Management Environment, a protocol that
allows clients and certificate authorities to automate verification and
certificate issuance.  The ACME protocol is used by the free Let's Encrypt
Certificate Authority.

txacme is an implementation of the protocol for Twisted, the event-driven
networking engine for Python.")
    (license license:expat))))

(define-public python-txaio
  (package
    (name "python-txaio")
    (version "25.9.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "txaio" version))
       (sha256
        (base32 "16ch62yk2gdikkak113h6qw13ns9ksca817hky0vabn0fyh08874"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://github.com/crossbario/txaio")
    (synopsis "Compatibility layer between Python asyncio and Twisted")
    (description
     "Txaio provides a compatibility layer between the Python @code{asyncio}
 bsmodule and @code{Twisted}.")
    (license license:expat)))

;; XXX: Potentially abandonware since 2017, consider to remove when nothing
;; depends on it or fails to build.
(define-public python-txamqp
  (package
    (name "python-txamqp")
    (version "0.8.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "txAMQP" version))
       (sha256
        (base32 "0jd9864k3csc06kipiwzjlk9mq4054s8kzk5q1cfnxj8572s4iv4"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;all tests failed
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-six python-twisted))
    (home-page "https://github.com/txamqp/txamqp")
    (synopsis "Communicate with AMQP peers and brokers using Twisted")
    (description
     "This package provides a Python library for communicating with AMQP peers
and brokers using the asynchronous networking framework Twisted.  It contains
all the necessary code to connect, send and receive messages to/from an
AMQP-compliant peer or broker (Qpid, OpenAMQ, RabbitMQ) using Twisted.  It
also includes support for using Thrift RPC over AMQP in Twisted
applications.")
    (license license:asl2.0)))

(define-public python-txsni
  (package
    (name "python-txsni")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/glyph/txsni")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1fl8xi7vl24hwbva5v41l6nsrbkj2l2mlsgcvdjxgph61aznwywq"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'custom
           #:test-flags #~(list "-m" "twisted.trial"
                                "--temp-directory=/tmp/_trial_temp"
                                "txsni")))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-pyopenssl
           python-service-identity
           python-twisted))
    (home-page "https://github.com/glyph/txsni")
    (synopsis "Run TLS servers with Twisted")
    (description
     "This package provides an easy-to-use SNI endpoint for use with the
Twisted web framework.")
    (license license:expat)))

(define-public python-txtorcon
  (package
    (name "python-txtorcon")
    (version "24.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "txtorcon" version))
       (sha256
        (base32 "1l4ajw4h7nay4vmllh6cs7zh3hnh8vj4yvgfnq3m734wil9ikzmy"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (inputs
     (list lsof))
    (propagated-inputs
     (list python-automat
           python-idna
           python-incremental
           python-pyopenssl
           python-service-identity
           python-twisted
           python-zope-interface))
    (home-page "https://github.com/meejah/txtorcon")
    (synopsis "Twisted-based Tor controller client")
    (description
     "This package provides a Twisted-based Tor controller client,with
state-tracking and configuration abstractions.")
    (license license:expat)))

(define-public python-url-normalize
  (package
    (name "python-url-normalize")
    (version "2.2.1")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
              (url "https://github.com/niksite/url-normalize")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yhsf4sk6l6nznpnqigisbfz690a4g342dsk2n6dggh7q4l3amk4"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--ignore=tests/test_cli.py")))
    (native-inputs
     (list python-pytest python-pytest-socket python-setuptools))
    (propagated-inputs
     (list python-idna))
    (home-page "https://github.com/niksite/url-normalize")
    (synopsis "URL normalization for Python")
    (description
     "This package provides a URI Normalization function with following
features:
@itemize
@item take care of IDN domains
@item always provide the URI scheme in lowercase characters
@item always provide the host, if any, in lowercase characters
@item only perform percent-encoding where it is essential
@item always use uppercase A-through-F characters when percent-encoding
@item prevent dot-segments appearing in non-relative URI paths
@item for schemes that define a default authority, use an empty authority if
the default is desired
@item for schemes that define an empty path to be equivalent to a path of
@code{/}, use @code{/}
@item for schemes that define a port, use an empty port if the default is
desired
@item all portions of the URI must be utf-8 encoded NFC from Unicode strings
@end itemize")
    (license license:expat)))

(define-public python-waitress
  (package
    (name "python-waitress")
    (version "3.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "waitress" version))
       (sha256
        (base32
         "07y3xyx2006f2ni5d55byh3y7w4kcg9xww7vmfjasi0cmzralak8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; https://github.com/Pylons/waitress/issues/443
      #:test-flags #~(list "-k" "not test_service_port")))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/Pylons/waitress")
    (synopsis "Waitress WSGI server")
    (description
     "Waitress is meant to be a production-quality pure-Python WSGI server
with very acceptable performance.")
    (license license:zpl2.1)))

(define-public python-weasel
  (package
    (name "python-weasel")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/explosion/weasel/")
             (commit (string-append "release-v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14y79y87i811bj750zyydji2r95mg5zqqzciwdf7gy7sxxi8yca0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; Network access is required.
         #$@(map (lambda (test) (string-append "--deselect="
                                          "weasel/tests/cli/"
                                          test))
                 (list "test_cli.py::test_project_git_dir_asset"
                       "test_cli.py::test_project_git_file_asset"
                       "test_cli_app.py::test_project_assets")))))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-cloudpathlib
           python-confection
           python-httpx
           python-packaging
           python-pydantic
           python-smart-open
           python-srsly
           python-typer
           python-wasabi))
    (home-page "https://github.com/explosion/weasel/")
    (synopsis "Small and easy workflow system")
    (description
     "This package provides a minimalistic  workflow system to manage and
share end-to-end workflows for different use cases and domains.")
    (license license:expat)))

(define-public python-webencodings
  (package
    (name "python-webencodings")
    (version "0.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "webencodings" version))
       (sha256
        (base32 "08qrgrc4hrximb2gqnl69g01s93rhf2842jfxdjljc1dbwj1qsmk"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags #~(list "webencodings/tests.py")))
    (native-inputs
     (list python-pytest python-setuptools))
    (home-page "https://github.com/SimonSapin/python-webencodings")
    (synopsis "Character encoding aliases for legacy web content")
    (description
     "In order to be compatible with legacy web content when interpreting
something like @code{Content-Type: text/html; charset=latin1}, tools need to
use a particular set of aliases for encoding labels as well as some overriding
rules.  For example, @code{US-ASCII} and @code{iso-8859-1} on the web are
actually aliases for @code{windows-1252}, and a @code{UTF-8} or @code{UTF-16}
BOM takes precedence over any other encoding declaration.  The WHATWG
@url{https://encoding.spec.whatwg.org/,Encoding} standard defines all such
details so that implementations do not have to reverse-engineer each other.

This module implements the Encoding standard and has encoding labels and BOM
detection, but the actual implementation for encoders and decoders is
Python’s.")
    (license license:bsd-3)))

(define-public python-omnipath
  (package
    (name "python-omnipath")
    (version "1.0.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/saezlab/omnipath/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jnc7nsn6n5hqx5wlk928b7xmg0mpfqy8al9w2p707ihcwh4s1rf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags '(list "-k"
                          (string-append
                           ;; These require internet access
                           "not test_download_homologene"
                           " and not test_complex_genes"
                           ;; These tests are not compatible with pandas 3
                           " and not test_no_dtype_conversion"
                           " and not test_strip_resource_label_no_func"
                           " and not test_split_unique_join_no_func"
                           " and not test_auto_dtype"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))))
    (propagated-inputs (list python-attrs
                             python-docrep
                             python-inflect
                             python-networkx
                             python-packaging
                             python-pandas
                             python-requests
                             python-tqdm
                             python-typing-extensions
                             python-urllib3
                             python-wrapt))
    (native-inputs (list nss-certs-for-test
                         python-bump2version
                         python-hatchling
                         python-pytest
                         python-pytest-mock
                         python-pytest-socket
                         python-requests-mock))
    (home-page "https://omnipathdb.org/")
    (synopsis "Python client for the OmniPath web service")
    (description "This package provides a Python client for the OmniPath web
service.")
    (license license:expat)))

(define-public python-openai
  (package
    (name "python-openai")
    (version "2.42.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/openai/openai-python")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1p0vzy34cx2gfkhsqg2kxzam51cjlpa99q0skzj4426sx2hsw3g6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; These require internet access and an openai API key.
      #~(list "--ignore=openai/tests/asyncio/test_endpoints.py"
              "--ignore=openai/tests/test_endpoints.py"
              "--ignore-glob=tests/api_resources/*")))
    (propagated-inputs
     (list python-aiohttp
           python-distro
           python-httpx
           python-jiter
           python-pydantic
           python-requests
           python-tqdm
           python-typing-extensions))
    (native-inputs
     (list nss-certs-for-test
           python-dirty-equals
           python-hatchling
           python-hatch-fancy-pypi-readme
           python-inline-snapshot
           python-pytest
           python-pytest-asyncio
           python-pytest-mock
           python-pytest-xdist
           python-respx
           python-rich
           python-setuptools))
    (home-page "https://github.com/openai/openai-python")
    (synopsis "Python client library for the OpenAI API")
    (description "This package provides a Python client library for the
OpenAI API.")
    (license license:expat)))

(define-public python-openapi-schema-validator
  (package
    (name "python-openapi-schema-validator")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/p1c2u/openapi-schema-validator")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10lbhnbyql9x4bmaszq8b9hm4fhqkry5j2rdzk3p7c2rv5and9by"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-poetry-core python-pytest))
    (propagated-inputs
     (list python-jsonschema
           python-jsonschema-specifications
           python-pydantic
           python-pydantic-settings
           python-referencing
           python-rfc3339-validator
           python-strict-rfc3339))
    (home-page "https://github.com/p1c2u/openapi-schema-validator")
    (synopsis "OpenAPI schema validation library for Python")
    (description "Openapi-schema-validator is a Python library that validates
a schema against:
@itemize
@item OpenAPI Schema Specification v3.0 which is an extended subset of the
JSON Schema Specification Wright Draft 00.
@item OpenAPI Schema Specification v3.1 which is an extended superset of the
JSON Schema Specification Draft 2020-12.
@end itemize")
    (license license:bsd-3)))

(define-public python-openapi-spec-validator
  (package
    (name "python-openapi-spec-validator")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/p1c2u/openapi-spec-validator")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1f96n1c12rdflp0wizl7b6id8g8r7ikylz3wlna1k1z5fm4jhiya"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 71 passed
      #:test-flags
      ;; Network access is required.
      #~(list "--ignore=tests/integration/test_shortcuts.py"
              "--ignore=tests/integration/validation/test_validators.py")))
    (native-inputs
     (list python-poetry-core
           python-pytest))
    (propagated-inputs
     (list python-jsonschema
           python-jsonschema-path
           python-lazy-object-proxy
           python-openapi-schema-validator
           python-pydantic
           python-pydantic-settings
           python-pyyaml))
    (home-page "https://github.com/p1c2u/openapi-spec-validator")
    (synopsis "OpenAPI spec validator")
    (description "OpenAPI Spec Validator is a Python library that validates an
OpenAPI specification against the OpenAPI 2.0 (also known as Swagger), OpenAPI
3.0 and OpenAPI 3.1 specifications.  The validator aims to check for full
compliance with the specification.")
    (license license:asl2.0)))

(define-public python-openapi-core
  (package
    (name "python-openapi-core")
    (version "0.23.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/p1c2u/openapi-core")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18qqv3zk0jqzlkk1hhljmpmn51qzfl40w0i8xzncpah4wb3r2rn0"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 1429 passed, 20 xfailed
      #:test-flags
      #~(list "--ignore=tests/integration/contrib/aiohttp/"
              "--ignore=tests/integration/contrib/flask/"
              "--ignore=tests/unit/contrib/aiohttp/"
              "--ignore=tests/unit/contrib/flask/"
              ;; Requires rest_framework.
              "--ignore=tests/integration/contrib/django/test_django_project.py"
              ;; Struggles to compare JSON diffs.
              "--ignore=tests/unit/templating/test_paths_finders.py")))
    (native-inputs
     (list python-aioitertools
           python-mock
           python-multidict
           python-poetry-core
           python-pytest
           python-pytest-asyncio
           python-responses
           ;; Test with minimal variants of Web frameworks.
           python-django-minimal
           python-falcon-minimal
           python-fastapi-minimal
           python-httpx2-minimal
           python-starlette-minimal))
    (propagated-inputs
     (list python-isodate
           python-jsonschema
           python-jsonschema-path
           python-more-itertools
           python-openapi-schema-validator
           python-openapi-spec-validator
           python-typing-extensions
           python-werkzeug))
    (home-page "https://github.com/p1c2u/openapi-core")
    (synopsis "OpenAPI core library")
    (description "Openapi-core is a Python library that adds client-side and
server-side support for the OpenAPI Specification v3.  It has features such
as:
@itemize
@item Validation of requests and responses
@item Schema casting and unmarshalling
@item Media type and parameters deserialization
@item Security providers (API keys, Cookie, Basic and Bearer HTTP
authentications)
@item Custom deserializers and formats
@item Integration with libraries and frameworks.
@end itemize")
    (license license:bsd-3)))

(define-public python-openid
  (package
    (name "python-openid")
    (version "3.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/necaris/python3-openid")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b50wmwb7k5k61zlc7d2b982i20410vp472zgl2yx8gxdnfvn8g1"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'unittest
           #:test-flags #~(list "openid.test.test_suite")))
    (propagated-inputs
     (list python-defusedxml))
    (native-inputs
     (list python-psycopg2 python-django python-setuptools))
    (home-page "https://github.com/necaris/python3-openid")
    (synopsis "OpenID support for servers and consumers")
    (description "This library provides OpenID authentication for Python, both
for clients and servers.")
    (license license:asl2.0)))

(define-public python-priority
  (package
    (name "python-priority")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "priority" version))
       (sha256
        (base32 "1h0qpa949bxx7za95v1apwnngkrngi695cwx8wchn3cd3d7xarf9"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (home-page "https://python-hyper.org/projects/priority/en/latest/")
    (synopsis "Pure-Python implementation of the HTTP/2 priority tree")
    (description
     "Priority is a pure-Python implementation of the priority logic for HTTP/2,
set out in RFC 7540 Section 5.3 (Stream Priority).")
    (license license:expat)))

(define-public python-weblate-language-data
  (package
    (name "python-weblate-language-data")
    (version "2025.8")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "weblate_language_data" version))
       (sha256
        (base32 "0byj1xl6xldam790b6wg62dk1b4i6qdlsp4lqzlv65wnp2klvrkf"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ;not tests, just data files
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-translate-toolkit))
    (home-page "https://github.com/WeblateOrg/language-data")
    (synopsis "Language definitions for Weblate")
    (description
     "This package provides language definitions used by
@url{https://weblate.org/, Weblate}i.")
    (license license:expat)))

(define-public python-wikidata
  (package
    (name "python-wikidata")
    (version "0.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/dahlia/wikidata")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06zg74h249phszn1znfcjdz6c3lz350fiabdzn7iqb2xg4xh69a5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools))
    (home-page "https://github.com/dahlia/wikidata")
    (synopsis "Wikidata client library")
    (description
     "This package provides a Python interface to @url{https://www.wikidata.org/,
Wikidata}.")
    (license license:gpl3+)))

(define-public python-wsproto
  (package
    (name "python-wsproto")
    (version "1.3.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/python-hyper/wsproto/")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1n67xnnq3mvnxp61r4d8730hh8hzrq8i9bdrv8jivhj369fhndn9"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-h11))
    (home-page "https://github.com/python-hyper/wsproto/")
    (synopsis "WebSockets state-machine based protocol implementation")
    (description
     "@code{wsproto} is a pure-Python implementation of a WebSocket protocol
stack.  It's written from the ground up to be embeddable in whatever program
you choose to use, ensuring that you can communicate via WebSockets, as
defined in RFC6455, regardless of your programming paradigm.")
    (license license:expat)))

(define-public hypercorn
  (package
    (name "hypercorn")
    (version "0.18.0")
    (source
     (origin
       (method git-fetch) ;PyPI does not have tests
       (uri (git-reference
             (url "https://github.com/pgjones/hypercorn")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jdi05n5isxn0rysq242p198lz03gbwsnizzb9yp6rxr7ajapns4"))))
    (build-system pyproject-build-system)
    ;; Propagate because Hypercorn also exposes functionality over a module.
    (propagated-inputs (list python-h11
                             python-h2
                             python-priority
                             python-tomli
                             python-wsproto))
    (native-inputs (list nss-certs-for-test
                         python-httpx
                         python-pdm-backend
                         python-poetry-core
                         python-pytest
                         python-pytest-asyncio
                         python-pytest-trio
                         python-trio))
    (home-page "https://gitlab.com/pgjones/hypercorn/")
    (synopsis "ASGI Server based on Hyper libraries")
    (description
     "Hypercorn is an ASGI web server based on the sans-io hyper, h11, h2, and
wsproto libraries and inspired by Gunicorn.  It supports HTTP/1, HTTP/2,
WebSockets (over HTTP/1 and HTTP/2), ASGI/2, and ASGI/3 specifications.  It
can utilise asyncio, uvloop, or trio worker types.")
    (license license:expat)))

(define-public python-querystring-parser
  (package
    (name "python-querystring-parser")
    (version "1.2.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/bernii/querystring-parser")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15n89bf1x9dgp1vi697pa238nvn0vbqp3ghf0xrcyqqa9gn1l6fb"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'custom
      #:test-flags #~(list "querystring_parser/tests.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-python-incompatibilities
            (lambda _
              (substitute* "querystring_parser/tests.py"
                ;; XXX FIXME: This test is broken with Python 3.7:
                ;; https://github.com/bernii/querystring-parser/issues/35
                (("self\\.assertEqual\\(self\\.knownValuesNormalized, result\\)")
                 "True")
                ;; Removed in Python 3.12.
                (("assertEquals")
                 "assertEqual")))))))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-six))
    (home-page "https://github.com/bernii/querystring-parser")
    (synopsis "QueryString parser that correctly handles nested dictionaries")
    (description
     "This package provides a query string parser for Python and Django
projects that correctly creates nested dictionaries from sent form/querystring
data.")
    (license license:expat)))

(define-public python-tornado
  (package
    (name "python-tornado")
    (version "6.4.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "tornado" version))
       (sha256
        (base32 "02v2mlvr58xg0l0gh08nswl53z73wkf23sziggypk63ffjsdbflj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; AttributeError: 'TestIOStreamWebMixin' object has no attribute 'io_loop'
      #~(list "--ignore=tornado/test/iostream_test.py")))
    (native-inputs
     (list python-certifi
           python-pytest
           python-setuptools))
    (home-page "https://www.tornadoweb.org/")
    (synopsis "Python web framework and asynchronous networking library")
    (description
     "Tornado is a Python web framework and asynchronous networking library,
originally developed at FriendFeed.  By using non-blocking network I/O,
Tornado can scale to tens of thousands of open connections, making it ideal
for long polling, WebSockets, and other applications that require a long-lived
connection to each user.")
    (license license:asl2.0)))

(define-public python-tornado-http-auth
  (package
    (name "python-tornado-http-auth")
    (version "1.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gvalkov/tornado-http-auth")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1v9sin1zlck9wvkwx0ldqb1b271xlkq63562w8g1yb7v6qka9q4f"))))
    (build-system pyproject-build-system)
    ;; XXX: This version is incompatible with current tornado.testing.
    (arguments (list #:tests? #f))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-tornado))
    (home-page "https://github.com/gvalkov/tornado-http-auth")
    (synopsis "Digest and basic authentication module for Tornado")
    (description
     "Provides support for adding authentication to services using the Tornado
web framework, either via the basic or digest authentication schemes.")
    (license license:asl2.0)))

(define-public python-wsgi-intercept
  (package
    (name "python-wsgi-intercept")
    (version "1.13.1")
    (source (origin
             (method url-fetch)
             (uri (pypi-uri "wsgi_intercept" version))
             (sha256
              (base32
               "1h94dj7h7n7zdj3ll4imqjhq5vk21yidk2niwnmpw7xik9inrgbr"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: tests required internet access
      #:tests? #f))
    (propagated-inputs
     (list python-six))
    (native-inputs
     (list python-httplib2
           python-pytest
           python-requests
           python-setuptools
           python-urllib3
           python-wheel))
    (synopsis "Puts a WSGI application in place of a real URI for testing")
    (description "Wsgi_intercept installs a WSGI application in place of a real
URI for testing.  Testing a WSGI application normally involves starting a
server at a local host and port, then pointing your test code to that address.
Instead, this library lets you intercept calls to any specific host/port
combination and redirect them into a WSGI application importable by your test
program.  Thus, you can avoid spawning multiple processes or threads to test
your Web app.")
    (home-page "https://github.com/cdent/wsgi-intercept")
    (license license:expat)))

(define-public python-webob
  (package
    (name "python-webob")
    (version "1.8.10")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "webob" version))
       (sha256
        (base32
          "0avwfsqqva46aix1p61jbwjsw7kh6zkxvfds9xi3zg07yc8km5hw"))))
    (build-system pyproject-build-system)
    ;; tests: 2394 passed, 9 skipped, 1 xfailed, 35 warnings
    (native-inputs
      (list python-pytest
            python-setuptools))
    (home-page "https://webob.org/")
    (synopsis "WSGI request and response object")
    (description
      "WebOb provides wrappers around the WSGI request environment, and an
object to help create WSGI responses.")
    (license license:expat)))

(define-public python-yewtube-search
  (package
    (name "python-yewtube-search")
    ;; Original repository for python-youtube-search package is archived, see:
    ;; <https://github.com/alexmercerind/youtube-search-python/issues/189>.
    ;; The most promising fork was
    ;; <https://github.com/ahmedayyad-dev/youtube-search-python-fork> which is
    ;; archived since <2026-04-04>. This is another fork with a different PyPI
    ;; name for python-yewtube.
    (version "1.6.7")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "yewtube_search_python" version))
       (sha256
        (base32 "0vjh4wrlqx4lv9qi6572jx2d0rsp6gkvaqf0f2ar4npdz0ldgl47"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f)) ;no tests in repository
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-httpx))
    (home-page "https://github.com/iamtalhaasghar/youtube-search-python")
    (synopsis "Search for YouTube videos, channels & playlists")
    (description
     "This package provides tools to search for @code{YouTube} videos,
channels and playlists; as well as getting video metadata from links.  This
package does not rely on the @code{YouTube} Data API v3.")
    (license license:expat)))

(define-public python-zc-lockfile
  (package
    (name "python-zc-lockfile")
    (version "4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zc.lockfile")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0b1kkwx2d4wf392sd3bfjvzgkdrknwsxg9mby121mq8zl7c490gg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-zope-testing python-zope-testrunner
                         python-setuptools))
    (home-page "https://github.com/zopefoundation/zc.lockfile")
    (synopsis "Interprocess locks using lock files")
    (description
     "This package provides an implementation of interprocess locks using lock
files.  These locks can also be used to mediate access to other files.")
    (license license:zpl2.1)))

(define-public python-zconfig
  (package
    (name "python-zconfig")
    (version "4.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/ZConfig/")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06c4vffk51fw03q87r31s81b0xbxg2qqvjfmcl2z4hg21fr088c2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (begin
                    ;; This test assumes we still have setup.py in the
                    ;; directory from which we import zconfig, which
                    ;; does not work after installing the package.
                    (delete-file-recursively
                     "src/ZConfig/tests/test_readme.py")
                    (invoke "zope-testrunner" "-vv" "--test-path=src" "--all"))
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-docutils python-manuel python-zope-exceptions
                         python-zope-testrunner python-setuptools))
    (home-page "https://github.com/zopefoundation/ZConfig/")
    (synopsis "Structured configuration library intended for general use")
    (description
     "@code{zconfig} is a configuration library intended for general use.  It
supports a hierarchical schema-driven configuration model that allows a schema
to specify data conversion routines written in Python.  Its model is very
different from the model supported by the @code{configparser} module found in
Python's standard library, and is more suitable to configuration-intensive
applications.")
    (license license:zpl2.1)))

(define-public python-zodb
  (package
    (name "python-zodb")
    (version "6.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "zodb" version))
       (sha256
        (base32 "02cmvf8j2nin5z26wvy2vq2k9mj12hqrr4276lj3w4jj32p0zxw9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (begin
                    ;; This test does not work after installing the
                    ;; package, since it expects the ZODB source code
                    ;; to reside in the src/ directory.
                    (delete-file-recursively
                     "src/ZODB/tests/testdocumentation.py")
                    (invoke "zope-testrunner" "-vv" "--test-path=src"
                            "--all"))
                  (format #t "test suite not run~%")))))))
    (native-inputs
     (list python-manuel
           python-wheel
           python-zope-testing
           python-zope-testrunner))
    (propagated-inputs
     (list python-btrees
           python-persistent
           python-transaction
           python-zc-lockfile
           python-zconfig
           python-zodbpickle
           python-zope-interface))
    (home-page "http://zodb-docs.readthedocs.io")
    (synopsis "Object-oriented database for Python")
    (description
     "@code{ZODB} provides an object-oriented and @acronym{ACID,
Atomicity Consistency Isolation Durability} compliant database for Python with
a high degree of transparency.  @code{ZODB} is an object-oriented database,
not an object-relational mapping.  This comes with several advantaged:

@itemize
@item no separate language for database operations
@item very little impact on your code to make objects persistent
@item no database mapper that partially hides the database.
@item almost no seam between code and database.
@end itemize")
    (license license:zpl2.1)))

(define-public python-zodbpickle
  (package
    (name "python-zodbpickle")
    (version "3.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "zodbpickle" version))
       (sha256
        (base32 "035bjrksl4h92mvjkx6id4gjcpc1k4mbci8ryjl6l9mki7ihx77b"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:phases (modify-phases %standard-phases
                  (replace 'check
                    (lambda* (#:key tests? #:allow-other-keys)
                      (if tests?
                          (invoke "zope-testrunner" "-vv" "--test-path=src"
                                  "--all")
                          (format #t "test suite not run~%")))))))
    (native-inputs (list python-zope-testrunner python-setuptools python-wheel))
    (home-page "https://github.com/zopefoundation/zodbpickle")
    (synopsis "Uniform pickling interface for @code{zodb}")
    (description
     "This package is a fork of the @code{pickle} module (and the
supporting C extension) from both Python 3.2 and Python 3.3.  The fork adds
support for the @code{noload} operations used by @code{zodb}.")
    (license (list license:psfl license:zpl2.1))))

(define-public python-zope-dottedname
  (package
    (name "python-zope-dottedname")
    (version "7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.dottedname")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0h7a637zsl1a3f0rpb2nw41mzxv0pqyj8ahn6h60n2c1px912rbd"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'custom
           #:test-flags #~(list "src/zope/dottedname/tests.py")))
    (native-inputs (list python-setuptools))
    (home-page "https://zopedottedname.readthedocs.io")
    (synopsis "Resolver for Python dotted names")
    (description
     "This package provides a @code{resolve()} function that resolves strings
containing dotted names into the appropriate Python object.")
    (license license:zpl2.1)))

(define-public python-zope-event
  (package
    (name "python-zope-event")
    (version "6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.event")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0la3q47c59aq50s036q468bhnmzgs71f1cygv89w6qkk1hkn35ym"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "src/zope/event/tests.py")))
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://zopeevent.readthedocs.io/en/latest/")
    (synopsis "Event publishing system for Python")
    (description
     "Zope.event provides an event publishing API, intended for use by
applications which are unaware of any subscribers to their events.  It is a
simple event-dispatching system on which more sophisticated event dispatching
systems can be built.")
    (license license:zpl2.1)))

(define-public python-zope-interface
  (package
    (name "python-zope-interface")
    (version "7.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.interface")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01snm1lbqhx3ird4m76nciaqasxvf8dd6817zm35v684g5hbzd2s"))))
    (build-system pyproject-build-system)
    (arguments
     ;; XXX: test suite can't find python-zope-testing
     (list #:tests? #f))
    (native-inputs (list python-setuptools))
    (home-page "https://zopeinterface.readthedocs.io")
    (synopsis "\"Design by contract\" methodology in Python")
    (description
     "Zope.interface provides an implementation of \"object interfaces\" for
Python.  Interfaces are a mechanism for labeling objects as conforming to a
given API or contract.")
    (license license:zpl2.1)))

(define-public python-zope-exceptions
  (package
    (name "python-zope-exceptions")
    (version "6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.exceptions")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fmsw2j8islaiv6zf2mxh2s43y7virqny6s8gk8v2zkcxpy95cic"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-setuptools python-zope-testrunner-bootstrap))
    (propagated-inputs (list python-zope-interface))
    (home-page "https://github.com/zopefoundation/zope.exceptions")
    (synopsis "Zope exceptions")
    (description
     "Zope.exceptions provides general-purpose exception types that have uses
outside of the Zope framework.")
    (license license:zpl2.1)))

(define (python-zope-bootstrap-package orig)
  (package
    (inherit orig)
    (name (string-append (package-name orig) "-bootstrap"))
    (arguments
     (if (null? (package-arguments orig))
         (list
          #:tests? #f
          #:phases #~(modify-phases %standard-phases
                       (delete 'sanity-check)))
         (substitute-keyword-arguments arguments
           ((#:tests? _ #f) #f)
           ((#:phases phases '%standard-phases)
            #~(modify-phases #$phases
                (delete 'sanity-check))))))
    (propagated-inputs `())
    (native-inputs (list python-setuptools))
    (properties `((hidden? . #t)))))

(define-public python-zope-exceptions-bootstrap
  (python-zope-bootstrap-package python-zope-exceptions))

(define-public python-zope-testing
  (package
    (name "python-zope-testing")
    (version "6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.testing")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zqipsgv7qj7f8hrd3x6xpqwszdiac8vpjdm8ak5kljl5napw7d7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-setuptools
                         python-zope-interface
                         python-zope-testrunner-bootstrap))
    (home-page "https://zopetesting.readthedocs.io/")
    (synopsis "Zope testing helpers")
    (description
     "Zope.testing provides a number of testing utilities for HTML forms, HTTP
servers, regular expressions, and more.")
    (license license:zpl2.1)))

(define-public python-zope-testrunner
  (package
    (name "python-zope-testrunner")
    (version "7.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.testrunner")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gd5rnzw6vzbx766jxqr4zc6qx7gk75r2c0nqqvhkb12hzk5ca2g"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-problematic-test
            (lambda _
              ;; This test contains invalid syntax, which breaks bytecode
              ;; compilation.  For simplicity just remove it.
              (delete-file
               "src/zope/testrunner/tests/testrunner-ex/sample2/badsyntax.py")))
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-setuptools python-zope-testing))
    (propagated-inputs (list python-zope-exceptions python-zope-interface))
    (home-page "https://zopetestrunner.readthedocs.io")
    (synopsis "Zope testrunner script")
    (description "This package provides a script for running Python tests.")
    (license license:zpl2.1)))

(define-public python-zope-testrunner-bootstrap
  (package
    (inherit (python-zope-bootstrap-package python-zope-testrunner))
    (propagated-inputs
     (list python-six python-zope-exceptions-bootstrap))
    (properties `((hidden? . #t)))))

(define-public python-zope-i18nmessageid
  (package
    (name "python-zope-i18nmessageid")
    (version "7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.i18nmessageid")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "192ixj8r9n467avbxrmhakmqiaflc1vw37k08z096ajcjgbfrm5d"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-setuptools python-zope-testrunner))
    (home-page "https://zopei18nmessageid.readthedocs.io")
    (synopsis "Message identifiers for internationalization")
    (description "Zope.i18nmessageid provides facilities for declaring
internationalized messages within program source text.")
    (license license:zpl2.1)))

(define-public python-zope-schema
  (package
    (name "python-zope-schema")
    (version "7.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.schema")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hj6j0gqgvv9a5pyaz54wbn8n7wf9lyg4njb2cfs980z0d5faj39"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key inputs outputs tests? #:allow-other-keys)
              (add-installed-pythonpath inputs outputs)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run.~%")))))))
    (propagated-inputs (list python-zope-event python-zope-interface))
    (native-inputs (list python-zope-i18nmessageid python-zope-testing
                         python-zope-testrunner python-setuptools))
    (home-page "https://zopeschema.readthedocs.io")
    (synopsis "Zope data schemas")
    (description "Zope.scheme provides extensions to zope.interface for
defining data schemas.")
    (license license:zpl2.1)))

(define-public python-zope-sqlalchemy
  (package
    (name "python-zope-sqlalchemy")
    (version "4.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.sqlalchemy")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0p4v28mxg3b96nkaf68f6fxismjxcvd57j2pbnxs5ss57fb7bihk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (propagated-inputs (list python-sqlalchemy python-transaction
                             python-zope-interface))
    (native-inputs (list python-zope-testing python-zope-testrunner
                         python-setuptools))
    (home-page "https://github.com/zopefoundation/zope.sqlalchemy")
    (synopsis "Minimal SQLAlchemy transaction integration for Zope")
    (description
     "The aim of this package is to unify the plethora of existing packages
integrating SQLAlchemy with Zope's transaction management.  As such,it only
provides a data manager and makes no attempt to define a @i{zopeish} way to
configure engines.")
    (license license:zpl2.1)))

(define-public python-zope-configuration
  (package
    (name "python-zope-configuration")
    (version "7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.configuration")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11lr6z3jpz9835a1if89g3x7k31sviq2d0xvvic5xi4c980dbkhv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-manuel python-setuptools python-zope-testing
                         python-zope-testrunner))
    (propagated-inputs (list python-zope-i18nmessageid python-zope-interface
                             python-zope-schema))
    (home-page "https://zopeconfiguration.readthedocs.io")
    (synopsis "Zope Configuration Markup Language")
    (description "Zope.configuration implements ZCML, the Zope Configuration
Markup Language.")
    (license license:zpl2.1)))

(define-public python-zope-configuration-bootstrap
  (python-zope-bootstrap-package python-zope-configuration))

(define-public python-zope-copy
  (package
    (name "python-zope-copy")
    (version "6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.copy")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ym82p9scpfi3rflxnlv55v0a7hra3rq4rrlw759maq05i8qp1w5"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (propagated-inputs (list python-zope-interface))
    (native-inputs
     (list python-zodbpickle
           python-zope-component-bootstrap
           python-zope-location-bootstrap
           python-zope-proxy
           python-zope-schema
           python-zope-testing
           python-zope-testrunner
           python-setuptools))
    (home-page "https://zopecopy.readthedocs.io")
    (synopsis "Pluggable object copying mechanism")
    (description
     "This package provides a pluggable mechanism for copying persistent objects.")
    (license license:zpl2.1)))

(define-public python-zope-proxy
  (package
    (name "python-zope-proxy")
    (version "7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.proxy")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00r9f4n0cl3fyc5gyf5l43zh95cmzx1gz6wr04k17d7wm2gmivyn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs
     (list python-zope-location-bootstrap
           python-zope-security-bootstrap
           python-zope-testrunner
           python-setuptools))
    (propagated-inputs (list python-zope-interface))
    (home-page "https://zopeproxy.readthedocs.io")
    (synopsis "Generic, transparent proxies")
    (description
     "Zope.proxy provides generic, transparent proxies for Python. Proxies are
special objects which serve as mostly-transparent wrappers around another
object, intervening in the apparent behavior of the wrapped object only when
necessary to apply the policy (e.g., access checking, location brokering,
etc.) for which the proxy is responsible.")
    (license license:zpl2.1)))

(define-public python-zope-proxy-bootstrap
  (python-zope-bootstrap-package python-zope-proxy))

(define-public python-zope-hookable
  (package
    (name "python-zope-hookable")
    (version "7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.hookable")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1l94xzzpyslpgv2ghvl5qzpfcsq02kp04fmvl95d6jcmivmmr4m8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-zope-testing python-zope-testrunner
                         python-setuptools))
    (home-page "https://zopehookable.readthedocs.io")
    (synopsis "Zope hookable")
    (description
     "This package supports the efficient creation of hookable objects, which
are callable objects that are meant to be optionally replaced. The idea is
that you create a function that does some default thing and make i hookable.
Later, someone can modify what it does by calling its sethook method and
changing its implementation.  All users of the function, including those that
imported it, will see the change.")
    (license license:zpl2.1)))

(define-public python-zope-location
  (package
    (name "python-zope-location")
    (version "6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.location")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jfsmbxj6hz7kmk5b0351b63ssm7qfkgqmz9v7xb7wwlmxsxkcdk"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs (list python-zope-testrunner python-setuptools))
    (propagated-inputs (list python-zope-interface python-zope-proxy
                             python-zope-schema))
    (home-page "https://zopelocation.readthedocs.io")
    (synopsis "Zope location library")
    (description
     "Zope.location implements the concept of \"locations\" in Zope3, which
are are special objects that have a structural location.")
    (license license:zpl2.1)))

(define-public python-zope-location-bootstrap
  (python-zope-bootstrap-package python-zope-location))

(define-public python-zope-security
  (package
    (name "python-zope-security")
    (version "7.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.security")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06x6qcls2mdl05xnsyy5h70mbgij8xb6ksxbawzrc23cq04nkvx7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (propagated-inputs
     (list python-zope-component
           python-zope-i18nmessageid
           python-zope-interface
           python-zope-location
           python-zope-proxy
           python-zope-schema))
    (native-inputs
     (list python-btrees
           python-zope-component-bootstrap
           python-zope-configuration-bootstrap
           python-zope-location-bootstrap
           python-zope-testing
           python-zope-testrunner
           python-setuptools))
    (home-page "https://zopesecurity.readthedocs.io")
    (synopsis "Zope security framework")
    (description "Zope.security provides a generic mechanism to implement
security policies on Python objects.")
    (license license:zpl2.1)))

(define-public python-zope-security-bootstrap
  (package
    (inherit (python-zope-bootstrap-package python-zope-security))
    (propagated-inputs
     (list python-zope-i18nmessageid
           python-zope-interface
           python-zope-proxy-bootstrap
           python-zope-schema))))

(define-public python-zope-component
  (package
    (name "python-zope-component")
    (version "7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.component")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jygzhcg9rppsrd8cwvm0944naq1ldjf0vcpgsz0glwcdnr7cyfw"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs
     (list python-persistent
           python-zope-configuration-bootstrap
           python-zope-i18nmessageid
           python-zope-location-bootstrap
           python-zope-proxy-bootstrap
           python-zope-security-bootstrap
           python-zope-testing
           python-zope-testrunner
           python-setuptools))
    (propagated-inputs
     (list python-zope-deferredimport python-zope-deprecation
           python-zope-event python-zope-hookable python-zope-interface))
    (home-page "https://zopecomponent.readthedocs.io")
    (synopsis "Zope Component Architecture")
    (description
     "Zope.component represents the core of the Zope Component Architecture.
Together with the zope.interface package, it provides facilities for defining,
registering and looking up components.")
    (license license:zpl2.1)))

(define-public python-zope-component-bootstrap
  (python-zope-bootstrap-package python-zope-component))

(define-public python-zope-deferredimport
  (package
    (name "python-zope-deferredimport")
    (version "6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/zope.deferredimport")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08j728nn1la570nny1xz1xvxcm9hf2mcc3im1bzcxxrrxh4kw3zd"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (propagated-inputs (list python-zope-proxy))
    (native-inputs (list python-zope-testrunner python-setuptools))
    (home-page "https://zopedeferredimport.readthedocs.io")
    (synopsis "Defer imports until used by code")
    (description
     "Often, especially for package modules, you want to import names for
convenience, but not actually perform the imports until necessary.  The
@code{zope.deferredimport} package provided facilities for defining names in
modules that will be imported from somewhere else when used.  You can also cause
deprecation warnings to be issued when a variable is used.")
    (license license:zpl2.1)))

(define-public python-ndg-httpsclient
  (package
    (name "python-ndg-httpsclient")
    (version "0.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/cedadev/ndg_httpsclient/")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lhsgs4am4xyjssng5p0vkfwqncczj1dpa0vss4lrhzq86mnn5rz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f)) ;Tests appear to require networking.
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-pyasn1 python-pyopenssl))
    (synopsis "HTTPS support for Python's httplib and urllib2")
    (description
     "This is a HTTPS client implementation for httplib and urllib2 based on
PyOpenSSL.  PyOpenSSL provides a more fully-featured SSL implementation over
the default provided with Python and, importantly, enables full verification
of the SSL peer.")
    (home-page "https://github.com/cedadev/ndg_httpsclient/")
    (license license:bsd-3)))

(define-public python-netaddr
  (package
    (name "python-netaddr")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "netaddr" version))
       (sha256
        (base32 "12p4ysgawhgkka0sz1dkwgwc2za80dxdp9wvfxivfldmjnc3sg2w"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-poetry-core
                         python-pytest
                         python-setuptools
                         python-wheel))
    (home-page "https://netaddr.readthedocs.io")
    (synopsis "Pythonic manipulation of network addresses")
    (description
      "A Python library for representing and manipulating IPv4, IPv6, CIDR, EUI
and MAC network addresses.")
    (license license:bsd-3)))

(define-public python-nh3
  (package
    (name "python-nh3")
    (version "0.2.20")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "nh3" version))
       (sha256
        (base32 "1mcf3y5294glji9lhzh57wymw4srbvzdg0kcakm0p2pqgwnw81cp"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:imported-modules `(,@%cargo-build-system-modules
                           ,@%pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'prepare-cargo-build-system
            (lambda args
              (for-each
               (lambda (phase)
                 (format #t "Running cargo phase: ~a~%" phase)
                 (apply (assoc-ref cargo:%standard-phases phase)
                        #:cargo-target #$(cargo-triplet)
                        args))
               '(unpack-rust-crates
                 configure
                 check-for-pregenerated-files
                 patch-cargo-checksums)))))))
    (native-inputs
     (append
      (list maturin python-pytest rust `(,rust "cargo"))
      (or (and=> (%current-target-system)
                 (compose list make-rust-sysroot))
          '())))
    (inputs (cargo-inputs 'python-nh3))
    (home-page "https://nh3.readthedocs.io")
    (synopsis "Python bindings to Ammonia HTML sanitization library")
    (description "This package provides Python bindings to Ammonia HTML
sanitizer Rust crate.")
    (license license:expat)))

(define-public python-noiseprotocol
  (package
    (name "python-noiseprotocol")
    (version "0.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/plizonczyk/noiseprotocol")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1mk0rqpjifdv3v1cjwkdnjbrfmzzjm9f3qqs1r8vii4j2wvhm6am"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-cryptography))
    (native-inputs (list python-setuptools python-pytest))
    (home-page "https://github.com/plizonczyk/noiseprotocol")
    (synopsis "Implementation of Noise Protocol Framework")
    (description
     "This package provides an implementation of Noise Protocol Framework.")
    (license license:expat)))

(define-public python-webrtcvad-wheels
  (package
    (name "python-webrtcvad-wheels")
    (version "2.0.14")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/daanzu/py-webrtcvad-wheels")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sqgg8jmg2j14f4h96h0rs42kr460v65lhanps6lhdvj5zp81cbh"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-psutil python-pytest python-setuptools))
    (home-page "https://github.com/daanzu/py-webrtcvad-wheels")
    (synopsis "Python interface to the WebRTC Voice Activity Detector (VAD)")
    (description
     "This package provides a Python interface to the Google
@url{https://webrtc.org/, WebRTC} @acronym{VAD, Voice Activity Detector}.")
    (license license:expat)))

(define-public python-websocket-client
  (package
    (name "python-websocket-client")
    (version "1.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "websocket_client" version))
       (sha256
        (base32 "1nn3qi5g59j55wfy2z02j6lq2cm281fq0wi406b2yqys8jgxyf9j"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; This test requires networking.
      '(list "-k" "not testConnect")))
    (native-inputs
     (list python-pysocks
           python-pytest
           python-setuptools
           python-websockets
           python-wheel))
    (home-page "https://github.com/websocket-client/websocket-client")
    (synopsis "WebSocket client for Python")
    (description "The Websocket-client module provides the low level APIs for
WebSocket usage in Python programs.")
    (license license:lgpl2.1+)))

(define-public python-websocket-client-0.59
  (package
    (inherit python-websocket-client)
    (version "0.59.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "websocket-client" version))
       (sha256
        (base32 "0p0cz2mdissq7iw1n7jrmsfir0jfmgs1dvnpnrx477ffx9hbsxnk"))))
    (native-inputs
     (modify-inputs native-inputs
       (append python-six)))))

(define-public python-purl
  (package
    (name "python-purl")
    (version "1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/codeinthehole/purl")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "01zngf0s0qfsrsk0skn57frbzyscwv8467pfjk6hxdfgdx2wkg95"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "--pyargs" "./tests")))
    (native-inputs (list python-pytest python-setuptools))
    (propagated-inputs (list python-six))
    (home-page "https://github.com/codeinthehole/purl")
    (synopsis "Python package for URL manipulation")
    (description "Purl is a Python package for handling URLs.")
    (license license:expat)))

(define-public python-requests
  (package
    (name "python-requests")
    (version "2.34.2")
    (source (origin
             (method url-fetch)
             (uri (pypi-uri "requests" version))
             (sha256
              (base32
               "1vdrc3lq9x848760n7mdhn8whsfslk30pmnnk0v4caafmr69527j"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags
           ;; These require internet access
           '(list "--ignore=tests/test_requests.py"
                  "-k" (string-append "not test_use_proxy_from_environment"
                                      " and not requests.sessions.Session"
                                      " and not requests.models.PreparedRequest"
                                      " and not requests.api.request")
                  "tests/")))
    (propagated-inputs
     (list python-certifi
           python-charset-normalizer
           python-idna
           python-urllib3))
    (native-inputs
     (list python-pytest
           python-pytest-mock
           python-setuptools))
    (home-page "https://requests.readthedocs.io/")
    (synopsis "Python HTTP library")
    (description
     "Requests is a Python HTTP client library.  It aims to be easier to use
than Python’s urllib2 library.")
    (license license:asl2.0)))

(define-public python-requests-kerberos
  (package
    (name "python-requests-kerberos")
    (version "0.14.0")
    ;; No tests in the PyPI tarball.
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/requests/requests-kerberos")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s30pcnlir3j2jmf7yh065f294cf3x0x5i3ldskn8mm0a3657mv3"))))
    (build-system pyproject-build-system)
     (propagated-inputs (list python-cryptography
                              python-pyspnego
                              python-requests))
    (native-inputs (list python-pytest python-pytest-mock python-setuptools
                         python-wheel))
    (home-page "https://github.com/requests/requests-kerberos")
    (synopsis "Kerberos authentication handler for python-requests")
    (description "This package provides a Kerberos authentication handler for
python-requests.")
    (license license:isc)))

(define-public python-requests-unixsocket2
  (package
    (name "python-requests-unixsocket2")
    (version "1.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/thelabnyc/requests-unixsocket2")
             (commit (string-append "v" version))))
       (sha256
        (base32 "0wb8ckagal9d6lfyl3pf9m45xn1krq6vg8kzciwv12chq9wwh0ra"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list nss-certs-for-test
           python-hatchling
           python-pytest
           python-waitress))
    (propagated-inputs
     (list python-requests
           python-urllib3))
    (home-page "https://gitlab.com/thelabnyc/requests-unixsocket2")
    (synopsis "Talk HTTP via a UNIX domain socket")
    (description
     "This Python package lets you use the @code{requests} library to talk
HTTP via a UNIX domain socket.")
    (license license:asl2.0)))

(define-public python-requests-ntlm
  (package
    (name "python-requests-ntlm")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/requests/requests-ntlm")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0snsk66zdihdlyfjz2zgpyfgdyjg814m3cc4g3my09hdnb5xvagv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: Connection refused.
      #~(list "-k" (string-join
                    (list "not test_ntlm_http_with_cbt"
                          "test_ntlm_http_without_cbt"
                          "test_ntlm_https_with_cbt"
                          "test_ntlm_https_without_cbt")
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'check 'spawn-test-server
            (lambda _
              ;; Taken from .github/workflows/ci.yml.
              (spawn "python"
                     (list "python" "-m" "tests.test_server")))))))
    (propagated-inputs
     (list python-cryptography python-pyspnego python-requests))
    (native-inputs (list python-flask python-pytest python-setuptools))
    (home-page "https://github.com/requests/requests-ntlm")
    (synopsis "NTLM authentication support for Requests")
    (description
     "This package allows for HTTP NTLM authentication using the requests
library.")
    (license license:isc)))

(define-public python-requests-mock
  (package
    (name "python-requests-mock")
    (version "1.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "requests-mock" version))
       (sha256
        (base32 "008l6xysgs6ax56lairg1li5i4bb04i2z19w5bl5claj7crjxqg9"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-purl
           python-pytest
           python-requests-futures
           python-setuptools
           python-setuptools-scm
           python-testtools))
    (propagated-inputs
     (list python-requests))
    (home-page "https://requests-mock.readthedocs.org/")
    (synopsis "Mock out responses from the requests package")
    (description
      "This module provides a building block to stub out the HTTP requests
portions of your testing code.")
    (license license:asl2.0)))

(define-public python-requests-toolbelt
  (package
    (name "python-requests-toolbelt")
    (version "1.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "requests-toolbelt" version))
       (sha256
        (base32 "1ijvip427ki177ycrblcn1mfgsq7ixzpvqqfvidjn0a7s2is10bn"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Requiring networking or fail due not valid certs: AttributeError:
      ;; 'MockHTTPResponse' object has no attribute 'close'
      #~(list "-k" (string-append "not test_dump_all"
                                  " and not test_dump_response"
                                  " and not test_prepared_request_override_base"
                                  " and not test_prepared_request_with_base"
                                  " and not test_request_override_base"
                                  " and not test_request_with_base"))))
    (native-inputs
     (list python-betamax
           python-mock
           python-pyopenssl
           python-pytest
           python-setuptools
           python-trustme
           python-wheel))
    (propagated-inputs
     (list python-requests))
    (synopsis "Extensions to python-requests")
    (description "This is a toolbelt of useful classes and functions to be used
with python-requests.")
    (home-page "https://github.com/requests/toolbelt/")
    (license license:asl2.0)))

(define-public python-requests-ftp
  (package
    (name "python-requests-ftp")
    (version "0.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Lukasa/requests-ftp")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1c7xbz2fxb12ldaw2pkfg5qd29g6slf4a2gavhqvz26cd1r82ny7"))))
    (build-system pyproject-build-system)
    (arguments
     ;; XXX: No connection adapters found.
     (list #:test-flags #~(list "--ignore=tests/test_ftp_proxy.py")))
    (native-inputs
     (list python-pyftpdlib python-pytest python-setuptools python-six))
    (propagated-inputs (list python-requests))
    (home-page "https://github.com/Lukasa/requests-ftp")
    (synopsis "FTP Transport Adapter for Requests")
    (description "Requests-FTP is an implementation of a simple FTP transport
adapter for use with the Requests library.")
    (license license:asl2.0)))

(define-public python-mohawk
  (let ((commit "b7899166880e890f01cf2531b5686094ba08df8f")
        (revision "0"))
    (package
      (name "python-mohawk")
      (version (git-version "1.1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/kumar303/mohawk")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "00y9fimcj851rk2770wqk61fac9pnxfnzca4fvsci57zw18i50m6"))
         (patches
          (search-patches "python-mohawk-pytest.patch"))))
      (build-system pyproject-build-system)
      (arguments
       (list #:test-flags #~(list "mohawk/tests.py")))
      (native-inputs (list python-pytest python-setuptools))
      (propagated-inputs (list python-six)) ;TODO: remove python-mohawk when
                                            ;python-six is removed?
      (home-page "https://github.com/kumar303/mohawk")
      (synopsis "Library for Hawk HTTP authorization")
      (description
       "Mohawk is an alternate Python implementation of the Hawk HTTP
authorization scheme.")
      (license license:bsd-3))))

(define-public python-msal
  (package
    (name "python-msal")
    (version "1.34.0")
    (home-page
     "https://github.com/AzureAD/microsoft-authentication-library-for-python")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1xcyiv742ihnzypjw7syamnhqffdy6wsvvv0f5jcl3pap0apbk0z"))
       (patches (search-patches "python-msal-requests.patch"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         "--ignore=tests/test_benchmark.py"
         ;; XXX: Ignoring cryptography version scheme tests.
         "-k"
         "not test_ceiling_should_be_latest_cryptography_version_plus_three"
         ;; XXX: These tests try to access the network.
         "--ignore=tests/test_application.py"
         "--ignore=tests/test_ccs.py"
         ;; XXX: These tests assume they are run on Windows.
         "--ignore=tests/test_mi.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'set-cryptography-version
            (lambda _
              (substitute* "tests/test_cryptography.py"
                (("^latest_cryptography_version = @version@")
                 (format #f "latest_cryptography_version = ~s"
                         #$(package-version
                            (this-package-input "python-cryptography")))))))
          (add-before 'check 'configure-tests
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (setenv "TRAVIS_TAG" "1")))))))
    (native-inputs
     (list nss-certs-for-test python-mock python-pytest python-setuptools))
    (propagated-inputs (list python-cryptography python-pyjwt python-requests))
    (synopsis "Microsoft Authentication Library (MSAL) for Python")
    (description
     "The Microsoft Authentication Library for Python enables applications to
integrate with the Microsoft identity platform.  It allows you to sign in
users or apps with Microsoft identities (Azure AD, Microsoft Accounts and
Azure AD B2C accounts) and obtain tokens to call Microsoft APIs such as
Microsoft Graph or your own APIs registered with the Microsoft identity
platform.  It is built using industry standard OAuth2 and OpenID Connect
protocols.")
    (license license:expat)))

(define-public python-oauthlib
  (package
    (name "python-oauthlib")
    (version "3.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/oauthlib/oauthlib")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0aa38lpa6s1k56v7w7kw2w4l159kaz4gn03m698a8hfdjkx92fb5"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-mock python-setuptools))
    (propagated-inputs (list python-cryptography python-pyjwt python-blinker))
    (home-page "https://github.com/oauthlib/oauthlib")
    (synopsis "OAuth implementation for Python")
    (description
     "Oauthlib is a generic, spec-compliant, thorough implementation of the
OAuth request-signing logic.")
    (license license:bsd-3)))

(define-public python-urllib3
  (package
    (name "python-urllib3")
    (version "2.7.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "urllib3" version))
       (sha256
        (base32
         "0k2za0kdl4y8mdhay0wbnf6522n4ybr61gk7gik19srwnv1hw7i3"))))
    (build-system pyproject-build-system)
    (arguments `(#:tests? #f))
    (native-inputs
     (list python-hatch-vcs
           python-hatchling
           python-setuptools-scm))
    (propagated-inputs
     (append
      ;; These 5 inputs are used to build urrlib3[secure]
      (list python-certifi
            python-idna
            python-pysocks)
      (if (member (%current-system)
                  (package-transitive-supported-systems python-cryptography))
          (list python-cryptography)
          '())
      (if (member (%current-system)
                  (package-transitive-supported-systems python-pyopenssl))
          (list python-pyopenssl)
          '())))
    (home-page "https://urllib3.readthedocs.io/")
    (synopsis "HTTP library with thread-safe connection pooling")
    (description
     "Urllib3 supports features left out of urllib and urllib2 libraries.  It
can reuse the same socket connection for multiple requests, it can POST files,
supports url redirection and retries, and also gzip and deflate decoding.")
    (license license:expat)))

(define-public python-urllib3-1.26
  (package
    (inherit python-urllib3)
    (version "1.26.17")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "urllib3" version))
        (sha256
         (base32
          "08fzhaf77kbjj5abpl9xag6fpfxkdp1k5s7sqd3ayacdq91a5mi4"))))
    (native-inputs
     (list python-setuptools
           python-wheel))))

(define-public python-wsgiproxy2
  (package
    (name "python-wsgiproxy2")
    (version "0.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gawel/WSGIProxy2/")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0aw9ibla2cqzlbm3vzyk1yk3d8pccpbpdkqx99q30hq1fz1izsm2"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-webtest python-setuptools))
    (propagated-inputs (list python-requests python-six python-urllib3
                             python-webob))
    (home-page "https://github.com/gawel/WSGIProxy2/")
    (synopsis "WSGI Proxy with various http client backends")
    (description
     "WSGI turns HTTP requests into WSGI function calls.  WSGIProxy turns WSGI
function calls into HTTP requests.  It also includes code to sign requests and
pass private data, and to spawn subprocesses to handle requests.")
    (license license:expat)))

(define-public python-pastedeploy
  (package
    (name "python-pastedeploy")
    (version "3.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "PasteDeploy" version))
       (sha256
        (base32 "15as15mgz9xn33abwrp0x0mbj537ib3q47z8ky5475c05wasznwx"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://pylonsproject.org/")
    (synopsis "Load, configure, and compose WSGI applications and servers")
    (description
     "This tool provides code to load WSGI applications and servers from URIs;
these URIs can refer to Python Eggs for INI-style configuration files.  Paste
Script provides commands to serve applications based on this configuration
file.")
    (license license:expat)))

(define-public python-webtest
  (package
    (name "python-webtest")
    (version "3.0.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "webtest" version))
       (sha256
        (base32 "0jwl8i9xvm5xim1h2jrwfbqac1g3fpiazfdwfp2md3s4899gsmj2"))))
    (build-system pyproject-build-system)
    (arguments
     ;; Tests require python-pyquery, which creates a circular dependency.
     `(#:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-beautifulsoup4
           python-waitress
           python-webob))
    (home-page "https://docs.pylonsproject.org/projects/webtest/")
    (synopsis "Helper to test WSGI applications")
    (description
     "Webtest allows you to test your Python web applications without
starting an HTTP server.  It supports anything that supports the minimum of
WSGI.")
    (license license:expat)))

(define-public python-responses
  (package
    (name "python-responses")
    (version "0.25.3")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "responses" version))
              (sha256
               (base32
                "1fld6lsa143md4lxccwxq9iyqm9d8a05i9sp7lqjibnrmd3r4yv1"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-pytest-httpserver
           python-setuptools
           python-tomli
           python-tomli-w
           python-wheel))
    (propagated-inputs
     (list python-requests
           python-pyyaml
           python-urllib3))
    (home-page "https://github.com/getsentry/responses")
    (synopsis "Utility for mocking out the `requests` Python library")
    (description "A utility library for mocking out the `requests` Python
library.")
    (license license:asl2.0)))

(define-public python-requests-oauthlib
  (package
    (name "python-requests-oauthlib")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference (url
                            "https://github.com/requests/requests-oauthlib")
                           (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256 (base32 "0i0vnanxqilnf2rgng7n96rl8fzq0dbcl3rpl7zkxj50kv66nqwl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         "--ignore=tests/test_core.py"  ; requires network access.
         "--ignore=tests/examples/test_native_spa_pkce_auth0.py"
         "-k" "not test_fetch_access_token"))) ; flaky tests.
    (native-inputs
     (list python-requests-mock python-pytest python-setuptools))
    (propagated-inputs
     (list python-oauthlib python-requests))
    (home-page "https://github.com/requests/requests-oauthlib")
    (synopsis "OAuthlib authentication support for Requests")
    (description
     "Requests-OAuthlib uses the Python Requests and OAuthlib libraries to
provide an easy-to-use Python interface for building OAuth1 and OAuth2 clients.")
    (license license:isc)))

(define-public python-s3fs
  (package
    (name "python-s3fs")
    (version "2026.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "s3fs" version))
       (sha256
        (base32 "17fhx4qnpcwhrfckn27wdjvlxink1kcpaiganxij4fjmp7gm58xp"))))
    (build-system pyproject-build-system)
    ;; TODO: Many tests fail with "No such file or directory" raised by the
    ;; HTTP client.
    (arguments (list #:tests? #false))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-aiobotocore
           python-aiohttp
           python-fsspec))
    (home-page "https://github.com/fsspec/s3fs/")
    (synopsis "Convenient filesystem interface over S3")
    (description "This package provides a convenient filesystem interface over
S3.")
    (license license:bsd-3)))

(define-public python-s3transfer
  (package
    (name "python-s3transfer")
    (version "0.16.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "s3transfer" version))
       (sha256
        (base32 "087rmdwsn9drkh5rwwbfym5p8qvirc8gllnd54i7j9c04q9hz6cf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 630 passed, 51 skipped
      #:test-flags
      #~(list "--numprocesses" (number->string (min 8 (parallel-job-count)))
              ;; Tests require networking.
              "--ignore" "tests/integration")))
    (native-inputs
     (list python-pytest
           python-pytest-xdist
           python-setuptools))
    (propagated-inputs
     (list python-botocore))
    (home-page "https://github.com/boto/s3transfer")
    (synopsis "Amazon S3 Transfer Manager")
    (description
     "S3transfer is a Python library for managing Amazon S3 transfers.")
    (license license:asl2.0)))

(define-public python-htmlmin
  (package
    (name "python-htmlmin")
    (version "0.1.12")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "htmlmin" version))
       (sha256
        (base32
         "0y51xhabw6x8jk8k93xl8vznshpz3jb6l28075r5sjip613fzhah"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))                    ; no tests
    (native-inputs (list python-setuptools))
    (home-page "https://htmlmin.readthedocs.org/en/latest/")
    (synopsis "HTML minifier")
    (description "@code{htmlmin} is an HTML minifier that just works.
It comes with safe defaults and easily configurable options.")
    (license license:bsd-3)))

;; XXX: Forked renamed and updated version.
(define-public python-htmlmin2
  (package/inherit python-htmlmin
    (name "python-htmlmin2")
    (version "0.1.13")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/wilhelmer/htmlmin")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1y7mcx8d451hwa1wrg2lffg7ccdy3w5m7xwb5xqp8h2852pypfh2"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/wilhelmer/htmlmin")
    (description
     "@code{htmlmin2} is an HTML minifier that just works.  It comes with safe
defaults and easily configurable options.  This variant is an updated fork of
the original @code{python-htmlmin}.")
    (license license:bsd-3)))

(define-public python-jsmin
  (package
    (name "python-jsmin")
    (version "3.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "jsmin" version))
       (sha256
        (base32
         "1z1brjsvni0260bypldkl8a05sgp0qk18x560zl44igr3q99m5f0"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs
     (list python-setuptools))
    (home-page "https://github.com/tikitu/jsmin/")
    (synopsis "Python JavaScript minifier")
    (description
     "@code{jsmin} is a JavaScript minifier, usable from both Python code and
on the command line.")
    (license license:expat)))

(define-public python-oauth2client
  (package
    (name "python-oauth2client")
    (version "4.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/google/oauth2client/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xm19dv5kmi82zzrx3d4mp326irr3x37q818hlspz514dzjq2ad1"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-httplib2
           python-pyasn1
           python-pyasn1-modules
           python-pyparsing
           python-rsa
           python-six))
    (home-page "https://github.com/google/oauth2client/")
    (synopsis "OAuth 2.0 client library")
    (description "@code{python-oauth2client} provides an OAuth 2.0 client
library for Python")
    (license license:asl2.0)))

(define-public python-webassets
  (package
    (name "python-webassets")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/miracle2k/webassets")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11hxvdqw86q6r665iryjzwx21ys8jh2c63mw016ldr6j49l0zyyh"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-pyyaml python-zope-dottedname))
    (native-inputs (list python-hatchling python-pytest))
    (home-page "https://github.com/miracle2k/webassets")
    (synopsis "Media asset management")
    (description
     "This package provides utilities to merge, minify and compress Javascript
and CSS files,supporting a variety of different filters, including YUI, jsmin,
jspacker or CSS tidy.  It also supports URL rewriting in CSS files.")
    (license license:bsd-2)))

(define-public python-uritemplate
  (package
    (name "python-uritemplate")
    (version "4.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "uritemplate" version))
       (sha256
        (base32
         "03lxxkk0kjn6z7z1f9hqvsaqfrny1qds7vi36f35b2c7h38jw328"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://uritemplate.readthedocs.io/")
    (synopsis "Library to deal with URI Templates")
    (description "@code{uritemplate} provides Python library to deal with URI
Templates.")
    ;; The software is made available under the terms of *either* of the
    ;; licenses found in LICENSE.APACHE or LICENSE.BSD.  Contributions
    ;; are made under *both* licenses (excerpt from the LICENSE file).
    (license (list license:bsd-2 license:asl2.0))))

(define-public python-uritemplate-3
  (package
    (inherit python-uritemplate)
    (name "python-uritemplate")
    (version "3.0.1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "uritemplate" version))
              (sha256
               (base32 "1bkwmgr0ia9gcn4bszs2xlvml79f0bi2s4a87xg22ky9rq8avy2s"))))))

(define-public python-publicsuffix2
  (package
    (name "python-publicsuffix2")
    (version "2.2019-12-21")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pombredanne/python-publicsuffix2")
             (commit (string-append "release-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dkvfvl0izq9hqzilnw8ipkbgjs9xyad9p21i3864hzinbh0wp9r"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f ;the test suite requires network access
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'ignore-maintainer-inputs
            (lambda _
              ;; Comment out a demand for python-requests, which is used only by
              ;; the unused ‘update_psl’ helper command.
              (substitute* "setup.py"
                (("'requests " match)
                 (format #f "# ~a" match))))))))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/pombredanne/python-publicsuffix2")
    (synopsis
     "Get a public suffix for a domain name using the Public Suffix List")
    (description
     "Get a public suffix for a domain name using the Public Suffix List.
Forked from and using the same API as the publicsuffix package.")
    (license (list license:expat license:mpl2.0))))

(define-public python-werkzeug
  (package
    (name "python-werkzeug")
    (version "3.1.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pallets/werkzeug")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jwrrjv50n5rcfzax4qf0237znkcpcafd17hx0r77f997yv3ghlv"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "-m" "not dev_server")))
    (native-inputs
     (list python-ephemeral-port-reserve
           python-flit-core
           python-pytest
           python-pytest-timeout
           python-watchdog))
    (propagated-inputs
     (list python-markupsafe))
    (home-page "https://palletsprojects.com/p/werkzeug/")
    (synopsis "Utilities for WSGI applications")
    (description "One of the most advanced WSGI utility modules.  It includes a
powerful debugger, full-featured request and response objects, HTTP utilities to
handle entity tags, cache control headers, HTTP dates, cookie handling, file
uploads, a powerful URL routing system and a bunch of community-contributed
addon modules.")
    (license license:x11)))

(define-public python-werkzeug-1.0
  (package
    (inherit python-werkzeug)
    (version "1.0.1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "Werkzeug" version))
              (sha256
               (base32
                "0z74sa1xw5h20yin9faj0vvdbq713cgbj84klc72jr9nmpjv303c"))
              (patches (search-patches "python-werkzeug-tests.patch"))))
    (arguments
     (list
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'ignore-warnings
           (lambda _
             (substitute* "setup.cfg"
               (("	error.*") "")))))))
    (propagated-inputs
     (list python-requests))
    (native-inputs
     (list python-pytest python-pytest-timeout python-setuptools
           python-wheel))))

(define-public python-wtforms
  (package
    (name "python-wtforms")
    (version "3.2.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "wtforms" version))
       (sha256
        (base32 "14qbayp2gfmahaqn5migwyz2h1cq3gcdr4q2vd75vwvhhqzwf03v"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-babel
           python-email-validator
           python-hatchling
           python-pytest
           python-setuptools))
    (propagated-inputs (list python-markupsafe))
    (home-page "https://wtforms.readthedocs.io/")
    (synopsis
     "Form validation and rendering library for Python web development")
    (description
     "WTForms is a flexible forms validation and rendering library
for Python web development.  It is very similar to the web form API
available in Django, but is a standalone package.")
    (license license:bsd-3)))

(define-public python-wtforms-sqlalchemy
  (package
    (name "python-wtforms-sqlalchemy")
    (version "0.4.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "WTForms-SQLAlchemy" version))
       (sha256
        (base32 "1nx4x0ifanlbrzh3f9ns8ihnchlkzf54ilvqmgcgcz2j72vm43rp"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools python-wheel))
    (propagated-inputs (list python-sqlalchemy python-wtforms))
    (home-page "https://github.com/wtforms/wtforms-sqlalchemy/")
    (synopsis "SQLAlchemy tools for WTForms")
    (description
     "WTForms-SQLAlchemy is a fork of the @code{wtforms.ext.sqlalchemy}
package from WTForms.  The package has been renamed to
@code{wtforms_sqlalchemy} but otherwise should function the same as
@code{wtforms.ext.sqlalchemy} did.")
    (license license:bsd-3)))

(define-public python-pycares
  (package
    (name "python-pycares")
    (version "4.11.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/saghul/pycares")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18syxp9bpm70zfiw427p7cpp6wg0ybrw6b32c1zvdp2i8jgd82xl"))
       (snippet #~(begin
                    (rmdir "deps/c-ares")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Half of the tests require internet access
      ;; There is currently no markers to avoid running them.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'configure-system-lib
            (lambda _
              (setenv "PYCARES_USE_SYSTEM_LIB" "1"))))))
    (native-inputs (list python-pytest python-setuptools))
    (inputs (list c-ares))
    (propagated-inputs (list python-cffi))
    (home-page "https://github.com/saghul/pycares")
    (synopsis "Python interface for @code{c-ares}")
    (description
     "@code{pycares} is a Python module which provides an interface to
@code{c-ares}, a C library that performs DNS requests and name resolutions
asynchronously.")
    (license license:expat)))

(define-public python-yarl
  (package
    (name "python-yarl")
    (version "1.25.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/aio-libs/yarl/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1m97ma50il0yrw79qbvskarm68aqbgwn0knybf8acfppaf11a2vi"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags '(list "--ignore-glob=tests/test_*_benchmarks.py")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-config
            (lambda _
              (delete-file "pytest.ini")))
         (add-before 'build 'patch-build-system
           (lambda _
             ;; XXX: Project wraps modified `setuptools.build_meta`.
             (substitute* "packaging/pep517_backend/_backend.py"
               (("default=False") "default=True")))))))
    (native-inputs
     (list python-cython
           python-expandvars
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-idna python-multidict python-propcache))
    (home-page "https://yarl.aio-libs.org/")
    (synopsis "Yet another URL library")
    (description "@code{yarl} module provides handy @code{URL} class
for URL parsing and changing.")
    (license license:asl2.0)))

(define-public whoogle-search
  (package
    (name "whoogle-search")
    (version "0.8.4")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "whoogle-search" version))
              (sha256
               (base32
                "0hsy4l98nzj6i1lf63wvqd0yharkaz44zsxh863ymy47rxnwimz7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; The tests need network access
      #:tests? #f))
    (propagated-inputs
     (list python-beautifulsoup4
           python-brotli
           python-cryptography
           python-cssutils
           python-defusedxml
           python-flask
           python-dotenv
           python-requests
           python-stem
           python-validators
           python-waitress))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/benbusby/whoogle-search")
    (synopsis "Self-hosted, ad-free, privacy-respecting metasearch engine")
    (description
     "Get Google results, but without any ads, javascript, AMP links,
cookies, or IP address tracking.  Quick and simple to implement as a primary
search engine replacement on both desktop and mobile.")
    (license license:expat)))

(define-public python-hawkauthlib
  (package
    (name "python-hawkauthlib")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mozilla-services/hawkauthlib")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pdpk3fp87ngfsyp4lm2z7z8b203jxsmvbz59q6r6xgg9sp4cl3l"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'unittest
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-python-incompatibilities
            (lambda _
              (substitute* (find-files "hawkauthlib/tests" "\\.py$")
                (("assertEquals") "assertEqual")))))))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-requests python-webob))
    (home-page "https://github.com/mozilla-services/hawkauthlib")
    (synopsis "Hawk Access Authentication protocol")
    (description
     "This is a low-level Python library for implementing Hawk Access
Authentication, a simple HTTP request-signing scheme.")
    (license license:mpl2.0)))

(define-public python-pybrowserid
  (package
    (name "python-pybrowserid")
    (version "0.14.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mozilla/PyBrowserID")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0in0sbj56wrz5mlrj6wkd3h7rrp7714c5rkxvkfwp60s2hr6ynj6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'unittest
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'python-3.12-compatibility
            (lambda _
              (substitute* (find-files "browserid/tests" "\\.py")
                (("assertEquals") "assertEqual")))))))
    (propagated-inputs (list python-requests))
    (native-inputs (list python-mock python-setuptools))
    (home-page "https://github.com/mozilla/PyBrowserID")
    (synopsis "Python library for the BrowserID protocol")
    (description
     "This is a Python client library for the BrowserID protocol that
underlies Mozilla Persona.")
    (license license:mpl2.0)))

(define-public python-pyfxa
  (package
    (name "python-pyfxa")
    (version "0.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mozilla/PyFxA")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11iaw50x5ic9cqp3jwkvhk8mz00dhg8xhl1kkx45zrb8nnrfw2vs"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; These tests require network access
      #:test-flags #~(list "--ignore=fxa/tests/test_core.py")))
    (propagated-inputs
     (list python-cryptography
           python-pyjwt
           python-parameterized
           python-hawkauthlib
           python-requests))
    (native-inputs
     (list python-grequests
           python-hatchling
           python-mock
           python-pytest
           python-responses))
    (home-page "https://github.com/mozilla/PyFxA")
    (synopsis "Firefox Accounts client library for Python")
    (description
     "This is a Python library for interacting with the Firefox Accounts
ecosystem.")
    (license license:mpl2.0)))

(define-public python-hyperlink
  (package
    (name "python-hyperlink")
    (version "21.0.0")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "hyperlink" version))
        (sha256
         (base32
          "0sx50lkivsfjxx9zr4yh7l9gll2l9kvl0v0w8w4wk2x5v9bzjyj2"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (add-before 'check 'pretend-to-be-CI
                 (lambda _
                   ;; Pretend to be a CI system to skip flaky tests.
                   (setenv "CI" "true"))))))
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (propagated-inputs
     (list python-idna))
    (home-page "https://github.com/python-hyper/hyperlink")
    (synopsis "Python module to create immutable URLs according to spec")
    (description "This package provides a Python module to create immutable, and
correct URLs for Python according to RFCs 3986 and 3987.")
    (license license:expat)))

(define-public python-treq
  (package
    (name "python-treq")
    (version "24.9.1")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "treq" version))
        (sha256
         (base32
          "1a7yrq2m7hf77fia4fc0c6zanvwnykpgirdbs1cyvr7k0k27znhm"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-httpbin
           python-pytest
           python-service-identity
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-attrs
           python-hyperlink
           python-incremental
           python-requests
           python-twisted
           python-typing-extensions))
    (home-page "https://github.com/twisted/treq")
    (synopsis "Requests-like API built on top of twisted.web's Agent")
    (description "This package provides an HTTP library inspired by
@code{requests} but written on top of Twisted's @code{Agents}.  It offers a
high level API for making HTTP requests when using Twisted.")
    (license license:expat)))

(define-public python-ws4py
  (package
    (name "python-ws4py")
    (version "0.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Lawouach/WebSocket-for-Python")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "00y6s8gk20936njqbxr8vjliviiz7r7pqrlwg7xi8zzs6903xvv6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
         (add-after 'unpack 'remove-cherrypy-support
           (lambda _
             (delete-file "ws4py/server/cherrypyserver.py")
             (delete-file "test/test_cherrypy.py"))))))
    (native-inputs (list python-setuptools python-pytest))
    (propagated-inputs
     (list python-gevent python-tornado))
    (home-page "https://github.com/Lawouach/WebSocket-for-Python")
    (synopsis "WebSocket client and server library")
    (description
     "This package provides a WebSocket client and server library for Python.")
    (license license:bsd-3)))

(define-public python-slowapi
  (package
    (name "python-slowapi")
    (version "0.1.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/laurents/slowapi")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lc1n6lvh01dhhrc507qri9rz1w72l2riii03ixh7n7n1gwjpws7"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; These tests fail because the timestamp contains more decimal points
      ;; than expected, so a simple equality comparison fails.
      '(list "-k" (string-append "not test_headers_no_breach"
                                 " and not test_headers_breach"))))
    (propagated-inputs (list python-limits python-redis))
    (native-inputs
     (list python-fastapi
           python-hiro
           python-mock
           python-poetry-core
           python-pytest))
    (home-page "https://github.com/laurents/slowapi")
    (synopsis "Rate limiting extension for Starlette and Fastapi")
    (description
     "This package provides a rate limiting extension for Starlette and
Fastapi.")
    (license license:expat)))

(define-public python-slugify
  (package
    (name "python-slugify")
    (version "8.0.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/un33k/python-slugify")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0z83nwy7acc72mb2jv3516nfplah1wm61wkmnzl71dh8i4q985yd"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-unidecode python-text-unidecode))
    (home-page "https://github.com/un33k/python-slugify")
    (synopsis "Python Slugify application that handles Unicode")
    (description "This package provides a @command{slufigy} command and
library to create slugs from unicode strings while keeping it DRY.")
    (license license:expat)))

(define-public python-tinycss2
  (package
    (name "python-tinycss2")
    (version "1.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Kozea/tinycss2")
              (commit (string-append "v" version))
              (recursive? #true)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1ww5m8rmpva9mq04cz1h9rx76vg2h5nnijzi0vprf5wzp8g9snb5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-flit-core
           python-pytest))
    (propagated-inputs
     (list python-webencodings))
    (home-page "https://doc.courtbouillon.org/tinycss2/stable/")
    (synopsis "Low-level CSS parser for Python")
    (description "@code{tinycss2} can parse strings, return Python objects
representing tokens and blocks, and generate CSS strings corresponding to
these objects.

Based on the CSS Syntax Level 3 specification, @code{tinycss2} knows the
grammar of CSS but doesn’t know specific rules, properties or values supported
in various CSS modules.")
    (license license:bsd-3)))

(define-public python-tinyhtml5
  (package
    (name "python-tinyhtml5")
    (version "2.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/CourtBouillon/tinyhtml5")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1q8z2ym2q6083ky0f9vwf73k3gimffnbfwlpmd69bp6anc4fa81x"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-webencodings))
    (native-inputs
     (list python-flit-core
           python-pytest))
    (home-page "https://github.com/CourtBouillon/tinyhtml5")
    (synopsis "Small HTML parser based on the WHATWG HTML specification")
    (description "This Python module is a HTML5 parser that transforms a
possibly malformed HTML document into an ElementTree tree.  This module is a
simplified fork of html5lib.")
    (license license:expat)))

(define-public python-uvloop
  (package
    (name "python-uvloop")
    (version "0.22.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/MagicStack/uvloop")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qbykwwz4ac3f7472g22z4i5rrd5kcr8hmxn5kswmja57j1nxlpl"))
       (modules '((guix build utils)))
       (snippet
        '(begin
           (delete-file-recursively "vendor")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 470 passed, 32 skipped, 8 deselected, 5 warnings, 104 subtests passed
      #:test-flags
      ;; The tests are prone to get stuck. Use pytest-timeout’s --timeout flag
      ;; to get a meaningful idea about where.
      #~(list "--timeout=300"
              "--timeout-method=thread"
              "-k" (string-join
                    (list
                     ;; Timeout, because SIGINT cannot be sent to child.
                     "not test_signals_sigint_pycode_continue"
                     "test_signals_sigint_pycode_stop"
                     "test_signals_sigint_uvcode"
                     "test_signals_sigint_uvcode_two_loop_runs"
                     #$@(if (target-riscv64?)
                            `("test_renegotiation")
                            `()))
                    " and not "))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'preparations
            (lambda _
              ;; Use packaged libuv.
              (substitute* "setup.py" (("self.use_system_libuv = False")
                                       "self.use_system_libuv = True"))
              ;; Replace hardcoded shell command.
              (substitute* "uvloop/loop.pyx"
                (("b'/bin/sh'") (string-append "b'" (which "sh") "'")))
              (substitute* "tests/test_process.py"
                (("'env'") (string-append "'" (which "env") "'")))))
          #$@(if (target-riscv64?)
                 `((add-after 'unpack 'adjust-test-timeouts
                    (lambda _
                      (substitute* '("tests/test_tcp.py"
                                     "tests/test_unix.py")
                        (("SSL_HANDSHAKE_TIMEOUT = 15\\.0")
                         "SSL_HANDSHAKE_TIMEOUT = 30.0")))))
                 '())
          (add-before 'check 'pre-check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                ;; Remove Python module, which conflicts with the installed
                ;; version, but lacks the built C module.
                (delete-file-recursively "uvloop")))))))
    (native-inputs
     (list python-aiohttp
           python-cython
           python-psutil
           python-pyopenssl
           python-pytest
           python-pytest-timeout
           python-setuptools))
    (inputs
     (list libuv))
    (home-page "https://github.com/MagicStack/uvloop")
    (synopsis "Fast implementation of asyncio event loop on top of libuv")
    (description
     "@code{uvloop} is a fast, drop-in replacement of the built-in asyncio
event loop.  It is implemented in Cython and uses libuv under the hood.")
    (license license:expat)))

(define-public python-httptools
  (package
    (name "python-httptools")
    (version "0.7.1")
    (source
     (origin
       ;; PyPI tarball comes with a vendored http-parser and no tests.
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/MagicStack/httptools")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0j9c1av3y1smg6lgh0i031l07i9plzbvv14jj53vpzm35sy7kbl7"))
       (modules '((guix build utils)))
       (snippet
        #~(begin (delete-file-recursively "vendor")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; XXX: AssertionError: HttpParserError not raised.
      #~(list "-k" "not test_parser_response_leninent_headers_1")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'configure-build-ext
            (lambda _
              (with-output-to-file "setup.cfg"
                (lambda ()
                  (display "\
[build_ext]
use_system_llhttp = true
use_system_http_parser = true
cython_always = true"))))))))
    (native-inputs
     (list python-cython
           python-pytest
           python-setuptools))
    (inputs
     (list http-parser
           llhttp))
    (home-page "https://github.com/MagicStack/httptools")
    (synopsis "Collection of framework independent HTTP protocol utils")
    (description
     "@code{httptools} is a Python binding for the nodejs HTTP parser.")
    (license license:expat)))

(define-public python-uvicorn
  (package
    (name "python-uvicorn")
   ;; 0.49.0 (2026-06-03), release does not work with python-websockets 16.0,
   ;; see: <https://github.com/Kludex/uvicorn/pull/2985>.
    (properties '((commit . "e8a31bca03254b8457c4c89596e310282cc33edc")
                  (revision . "0")))
    (version (git-version "0.49.0"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/encode/uvicorn")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vd1680a1k3jcdgc3jd5p3a6zmhz4r8bgzb7v7zhpxrkkdsisrxj"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--ignore=tests/benchmarks"
              #$@(cond
                  ((or (target-aarch64?)
                       (target-riscv64?))
                   '("-k not test_send_binary_data_to_server_bigger_than_default_on_websockets"))
                  (#t '())))))
    (native-inputs
     (list nss-certs-for-test
           python-a2wsgi
           python-hatchling
           python-httpx-bootstrap
           python-pytest
           python-pytest-asyncio
           python-pytest-mock
           python-pytest-xdist
           python-requests
           python-trustme
           python-wsproto))
    (propagated-inputs
     (list python-a2wsgi
           python-click
           python-dotenv
           python-h11
           python-httptools
           python-pyyaml
           python-uvloop
           python-watchfiles
           python-websockets))
    (home-page "https://github.com/encode/uvicorn")
    (synopsis "Fast ASGI server implementation")
    (description
     "@code{uvicorn} is a fast ASGI server implementation, using @code{uvloop}
and @code{httptools}.  It currently supports HTTP/1.1 and WebSockets.  Support
for HTTP/2 is planned.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-uvicorn-minimal
  (package/inherit python-uvicorn
    (name "python-uvicorn-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-hatchling))
    (propagated-inputs
     (list python-click
           python-h11))))

(define-public python-translation-finder
  (package
    (name "python-translation-finder")
    (version "2.22")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "translation_finder" version))
       (sha256
        (base32 "1hav99ccijvk2w8wpvba2pc7ba1z150vja2wvaimd069mc08pjd2"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; AssertionError: 31 != 30 : Mismatched count of results
      #~(list "--deselect=translation_finder/test_api.py::APITest::test_discover_file")))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-charset-normalizer
           python-ruamel.yaml
           python-weblate-language-data))
    (home-page "https://weblate.org/")
    (synopsis "Translation file finder for Weblate")
    (description "This package provides a function to find translation file in
the source code of a project.  It supports many translation file formats and
is part of the Weblate translation platform.")
    (license license:gpl3+)))

(define-public python-path-and-address
  (package
    (name "python-path-and-address")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/joeyespo/path-and-address")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0b0afpsaim06mv3lhbpm8fmawcraggc11jhzr6h72kdj1cqjk5h6"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools))
    (home-page "https://github.com/joeyespo/path-and-address")
    (synopsis "Functions for command-line server tools used by humans")
    (description "Path-and-address resolves ambiguities of command-line
interfaces, inferring which argument is the path, and which is the address.")
    (license license:expat)))

(define-public python-port-for
  (package
    (name "python-port-for")
    (version "0.7.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "port_for" version))
       (sha256
        (base32 "13826s2d4hzzmv69wws6a7ryhminclv2bqaw6cpl929gnbki6xzw"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-urllib3))
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/kmike/port-for/")
    (synopsis "TCP localhost port finder and association manager")
    (description
     "This package provides a utility that helps with local TCP ports
management.  It can find an unused TCP localhost port and remember the
association.")
    (license license:expat)))

(define-public python-livereload
  (package
    (name "python-livereload")
    (version "2.7.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lepture/python-livereload")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19wkdd1grw6mcd4qi8iaw4jdr207h3m24951vgy69j7g904lynjq"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-django-minimal python-setuptools))
    (propagated-inputs (list python-tornado))
    (home-page "https://github.com/lepture/python-livereload")
    (synopsis "Python LiveReload")
    (description
     "Python LiveReload provides a command line utility, @command{livereload},
for starting a web server in a directory.  It can trigger arbitrary commands
and serve updated contents upon changes to the directory.")
    (license license:bsd-3)))

(define-public python-vf-1
  (package
    (name "python-vf-1")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.sr.ht/~solderpunk/VF-1")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1j8l4xivm6rs8jms1ixx0i9fz4yxr84hbz1pdc498jgkgzy1v8ih"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f)) ; No tests.
    (native-inputs (list python-setuptools))
    (home-page "https://git.sr.ht/~solderpunk/VF-1")
    (synopsis "Command line gopher client")
    (description "@code{VF-1} is a command line gopher client with
@acronym{TLS, Transport Layer Security} support.")
    (license license:bsd-2)))

(define-public python-httpcore
  (package
    (name "python-httpcore")
    (version "1.0.9")
    (source
     (origin
       ;; PyPI tarball does not contain tests.
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/encode/httpcore")
             (commit  version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yhm2n8qflpwjsjggyj757m0gw3n68al0my0ljybndwp933ipl32"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list nss-certs-for-test
           python-hatch-fancy-pypi-readme
           python-hatchling
           python-pytest
           python-pytest-asyncio
           python-pytest-httpbin
           python-pytest-trio
           python-uvicorn
           python-trustme))
    (propagated-inputs
     (list python-anyio
           python-certifi
           python-h11
           python-h2
           python-sniffio
           python-socksio
           python-trio
           python-trio-typing))
    (home-page "https://github.com/encode/httpcore")
    (synopsis "Minimal, low-level HTTP client")
    (description
     "HTTP Core provides a minimal and low-level HTTP client, which does one
thing only: send HTTP requests.

Some things HTTP Core does do:

@itemize
@item Sending HTTP requests.
@item Provides both sync and async interfaces.
@item Supports HTTP/1.1 and HTTP/2.
@item Async backend support for asyncio and trio.
@item Automatic connection pooling.
@item HTTP(S) proxy support.
@end itemize")
    (license license:bsd-3)))

;;; Variant used to break a cycle between python-httpx and python-uvicorn.
(define-public python-httpcore-bootstrap
  (hidden-package
   (package/inherit python-httpcore
     (name "python-httpcore-bootstrap")
     (arguments (list #:tests? #f))
     (native-inputs (list python-hatchling
                          python-hatch-fancy-pypi-readme)))))

(define-public python-httpx
  (package
    (name "python-httpx")
    (version "0.28.1")
    (source
     (origin
       ;; PyPI tarball does not contain tests.
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/encode/httpx")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "00d6rb21xwazwb0sj68zhra0qxxcwkd0vv7bg3k1jg94dmk2w7xl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; 1401 passed, 1 skipped, 5 deselected
      #:test-flags
      #~(list "-o" "asyncio_mode=auto"
              ;; CLI tests are broken.
              "--ignore=tests/test_main.py"
              "-k" (string-join
                    ;; These tests try to open an outgoing connection.
                    (list "not test_async_proxy_close"
                          "test_sync_proxy_clos"
                          "test_write_timeout")
                    " and not "))))
    (native-inputs
     (list nss-certs-for-test
           python-chardet
           python-cryptography
           python-hatch-fancy-pypi-readme
           python-hatchling
           python-pytest
           python-pytest-asyncio
           python-pytest-trio
           python-setuptools
           python-trio
           python-trustme
           python-uvicorn))
    (propagated-inputs
     (list python-anyio
           python-certifi
           python-httpcore
           python-idna
           ;; [brotli]
           python-brotli
           ;; [http2]
           python-h2
           ;; [socks]
           python-socksio
           ;; [zstd]
           python-zstandard
           ;; For trio, see:
           ;; <https://github.com/python-trio/trio/issues/2802>.
           python-sniffio))
    (home-page "https://www.python-httpx.org/")
    (synopsis "HTTP client for Python")
    (description
     "HTTPX is a fully featured HTTP client for Python 3, which provides sync
and async APIs, and support for both HTTP/1.1 and HTTP/2.

HTTPX builds on the well-established usability of requests, and gives you:

@itemize
@item A broadly requests-compatible API.
@item Standard synchronous interface, but with async support if you need it.
@item HTTP/1.1 and HTTP/2 support.
@item Ability to make requests directly to WSGI applications or ASGI applications.
@item Strict timeouts everywhere.
@item Fully type annotated.
@item 99% test coverage.
@end itemize

Plus all the standard features of requests:

@itemize
@item International Domains and URLs
@item Keep-Alive & Connection Pooling
@item Sessions with Cookie Persistence
@item Browser-style SSL Verification
@item Basic/Digest Authentication
@item Elegant Key/Value Cookies
@item Automatic Decompression
@item Automatic Content Decoding
@item Unicode Response Bodies
@item Multipart File Uploads
@item HTTP(S) Proxy Support
@item Connection Timeouts
@item Streaming Downloads
@item .netrc Support
@item Chunked Requests
@end itemize")
    (license license:bsd-3)))

;;; Variant used to break a cycle with python-uvicorn.
(define-public python-httpx-bootstrap
  (hidden-package
   (package/inherit python-httpx
     (name "python-httpx-bootstrap")
     (arguments (list #:tests? #f))
     (native-inputs
      (list python-hatchling
            python-hatch-fancy-pypi-readme))
     (propagated-inputs
      (modify-inputs propagated-inputs
        (replace "python-httpcore"  python-httpcore-bootstrap))))))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-httpx-minimal
  (package/inherit python-httpx
    (name "python-httpx-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-hatch-fancy-pypi-readme
           python-hatchling))
    (propagated-inputs
     (list python-anyio
           python-certifi
           python-httpcore
           python-idna))))

(define-public python-httpx-sse
  (package
    (name "python-httpx-sse")
    (version "0.4.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/florimondmanca/httpx-sse")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zliqd1rkvc0mjppscvqmg8j17hsiwvxn439yhn6qbjvk5ydncz8"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-setuptools
           python-setuptools-scm
           python-sse-starlette))
    (propagated-inputs (list python-httpx))
    (home-page "https://github.com/florimondmanca/httpx-sse")
    (synopsis "Consume Server-Sent Event (SSE) messages with HTTPX.")
    (description "Consume Server-Sent Event (SSE) messages with HTTPX.")
    (license license:expat)))

(define-public python-httpx-ws
  (package
    (name "python-httpx-ws")
    (version "0.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/frankie567/httpx-ws")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hin6fndvfnx3mjgy30x0ghgjalikxavyj24klcknnly9sqzg83v"))))
    (build-system pyproject-build-system)
    (propagated-inputs
     (list python-anyio
           python-httpcore
           python-httpx
           python-wsproto))
    (native-inputs
     (list nss-certs-for-test
           python-hatch-regex-commit
           python-hatchling
           python-pytest
           python-pytest-cov
           python-starlette
           python-uvicorn))
    (home-page "https://github.com/frankie567/httpx-ws")
    (synopsis "WebSockets support for HTTPX")
    (description "This package provides @code{WebSockets} support for HTTPX.")
    (license license:expat)))

(define-public python-wsgiprox
  (package
    (name "python-wsgiprox")
    (version "1.5.2")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "wsgiprox" version))
       (sha256
        (base32 "11fsm199pvwbmqx2lccznvws65aam1rqqv0w79gal8hispwgd5rs"))))
    (build-system pyproject-build-system)
    (arguments
     ;; The test suite hangs (see:
     ;; https://github.com/webrecorder/wsgiprox/issues/6).
     (list
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-pytest-argument
            (lambda _
              ;; See: https://github.com/webrecorder/wsgiprox/issues/7.
              (substitute* "setup.py"
                (("--doctest-module")
                 "--doctest-modules")))))))
    (propagated-inputs
     (list python-certauth
           python-gevent
           python-six
           python-websocket-client))
    (native-inputs
     (list python-mock python-waitress python-setuptools))
    (home-page "https://github.com/webrecorder/wsgiprox")
    (synopsis "HTTP/S proxy with WebSockets over WSGI")
    (description
     "@code{wsgiprox} is a Python WSGI (Web Server Gateway Interface)
middle-ware for adding HTTP and HTTPS proxy support to a WSGI application.
The library accepts HTTP and HTTPS proxy connections, and routes them to a
designated prefix.")
    (license license:asl2.0)))

(define-public python-warcio
  ;; The PyPI release is missing some test support files (see:
  ;; https://github.com/webrecorder/warcio/issues/132).
  (package
    (name "python-warcio")
    (version "1.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/webrecorder/warcio")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "19wwg7zmx33c942dbahdkng1byiwr4c9cd1ayrsh13f818n17zps"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags  ; These tests fail due to networking requirements.
      '(list "-k" (format #f "not ~a"
                          (string-join
                           '("test_post_chunked"
                             "test_remote"
                             "test_capture_http_proxy"
                             "test_capture_https_proxy"
                             "test_capture_https_proxy_same_session")
                           " and not "))
             ; The following test requires the hookdns package.
             "--ignore=test/test_capture_http_proxy.py")))
    (native-inputs
     (list python-httpbin
           python-pytest
           python-requests
           python-setuptools
           python-wsgiprox))
    (home-page "https://github.com/webrecorder/warcio")
    (synopsis "Streaming web archival archive (WARC) library")
    (description "warcio is a Python library to read and write the WARC format
commonly used in Web archives. It is designed for fast, low-level access to
web archival content, oriented around a stream of WARC records rather than
files.")
    (license license:asl2.0)))

(define-public python-websockets
  (package
    (name "python-websockets")
    (version "16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aaugustin/websockets")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1f71siwmjxn8b671x8lkkxx56q3xm99f2kmjqpzfcv3air9n94gg"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-backend #~'unittest
           #:phases
           #~(modify-phases %standard-phases
               (add-before 'check 'extend-test-timeout
                 (lambda _
                   ;; Some architectures need an even longer timeout.  Make it
                   ;; long enough that it should never fail due to timeout.
                   #$@(if (target-riscv64?)
                          #~((setenv "WEBSOCKETS_TESTS_TIMEOUT_FACTOR" "100"))
                          #~((setenv "WEBSOCKETS_TESTS_TIMEOUT_FACTOR" "10"))))))))
    (native-inputs
     (list python-setuptools))
    (home-page "https://github.com/aaugustin/websockets")
    (synopsis
     "Python implementation of the WebSocket Protocol (RFC 6455 & 7692)")
    (description
     "@code{websockets} is a library for building WebSocket servers and clients
in Python with a focus on correctness and simplicity.

Built on top of @code{asyncio}, Python's standard asynchronous I/O framework,
it provides an elegant coroutine-based API.")
    (license license:bsd-3)))

(define-public selenium-manager
  (package
    (name "selenium-manager")
    (version "4.34.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/SeleniumHQ/selenium")
              (commit (string-append "selenium-" version "-python"))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14fg8r4rm9d7169rlm29l5yn08wgllmqk1zc6six3dlrzzf5mxil"))))
    (build-system cargo-build-system)
    (arguments
     (list
      ;; XXX: Almost all tests require either browsers or network access.
      #:tests? #f
      #:install-source? #f              ; Most likely intended as a leaf.
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              (chdir "rust"))))))
    (native-inputs (list pkg-config))
    (inputs (cons* (list zstd "lib") xz
                   (cargo-inputs 'selenium-manager)))
    (home-page "https://www.selenium.dev")
    (synopsis "CLI tool to manager the browser test infrastructure")
    (description
     "Selenium simplifies web browser automation.  It specifically provides
infrastructure for the W3C WebDriver specification — a platform and
language-neutral coding interface compatible with all major web browsers.

Selenium Manager is a CLI tool that automatically manages the browser/driver
infrastructure required by Selenium.")
    (license license:asl2.0)))

(define-public python-selenium
  (package/inherit selenium-manager
    (name "python-selenium")
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Disable failing tests.
      #:test-flags
      #~(list "--ignore-glob=test/selenium/webdriver/*"
              ;; Probably requires those.
              "--ignore-glob=test/unit/selenium/webdriver/chrome/*"
              "--ignore-glob=test/unit/selenium/webdriver/firefox/*"
              ;; XXX: SSL certificates access.
              "--ignore=test/unit/selenium/webdriver/remote/remote_connection_tests.py"
              "-k" "not test_missing_cdp_devtools_version_falls_back")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'chdir
            (lambda _
              (chdir "py")))
          (add-after 'chdir 'inject-selenium-manager-binary
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "selenium/webdriver/common/selenium_manager.py"
                (("compiled_path = Path.*")
                 (format #f "return Path(~s)~%"
                         (search-input-file inputs "bin/selenium-manager"))))
              (substitute* "pyproject.toml"
                (("\\[\\[tool\\.setuptools-rust\\.bins\\]\\]")
                 "")
                (("target = \"selenium\\.webdriver\\.common.*\"")
                 ""))))
          (add-after 'chdir 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("\"(typing_extensions|trio|urllib3.*)~=.*\"," _ target)
                 (format #f "~s," target))))))))
    (propagated-inputs (list python-certifi
                             python-trio
                             python-trio-websocket
                             python-typing-extensions
                             python-urllib3
                             python-websocket-client))
    (inputs (list selenium-manager))
    (native-inputs (list python-filetype
                         python-pytest
                         python-pytest-mock
                         python-pytest-trio
                         python-setuptools
                         python-setuptools-rust))
    (synopsis "Python bindings for Selenium")
    (description
     "Selenium enables web browser automation.  It specifically provides
infrastructure for the W3C WebDriver specification — a platform and
language-neutral coding interface compatible with all major web browsers.")))

(define-public python-rapidjson
  (package
    (name "python-rapidjson")
    (version "1.23")
    (source
      (origin
        (method git-fetch)
        (uri (git-reference
              (url "https://github.com/python-rapidjson/python-rapidjson")
              (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "0ajf919gg3qmi68jb0m6v80al2n65cn2ac36qz46s0h6zh92cl86"))
        (modules '((guix build utils)))
        (snippet
         '(delete-file-recursively "rapidjson"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags '(list "tests")
      #:phases
      #~(modify-phases %standard-phases
          ;; We cannot seem to use #:configure-flags with the
          ;; pyproject-build-system to override rj_include_dir.
          (add-after 'unpack 'override-rapidjson-sources
            (lambda _
              (substitute* "setup.py"
                (("^rj_include_dir =.*")
                 (string-append "rj_include_dir = '"
                                #$(this-package-native-input "rapidjson")
                                "/include/rapidjson" "'"))
                (("if not os.path.isdir.*") "if False:")))))))
    (native-inputs
     (list rapidjson python-pytest python-pytz python-setuptools))
    (home-page "https://github.com/python-rapidjson/python-rapidjson")
    (synopsis "Python wrapper around rapidjson")
    (description "This package provides a python wrapper around rapidjson.")
    (license license:expat)))

(define-public python-venusian
  (package
    (name "python-venusian")
    (version "3.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "venusian" version))
       (sha256
        (base32 "0h8cdwx5x6i1ydc9s0hxwvy73l6iwlqijn2l77mq74k6anrv6ksk"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://docs.pylonsproject.org/projects/venusian")
    (synopsis "Library for deferring decorator actions")
    (description
     "Venusian is a library which allows framework authors to defer decorator
actions.  Instead of taking actions when a function (or class) decorator is
executed at import time, you can defer the action usually taken by the
decorator until a separate scan phase.")
    (license license:repoze)))

(define-public python-zope-deprecation
  (package
    (name "python-zope-deprecation")
    (version "6.0")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "zope_deprecation" version))
              (sha256
               (base32
                "0pzimp7xr8m0836bbsrx8wa9ybl58s5hwacas95nsfp6m2ypwwhq"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ;no tests in PyPI
    (native-inputs
     (list python-setuptools))
    (home-page "https://zopedeprecation.readthedocs.io/")
    (synopsis "Function for marking deprecations")
    (description "The @code{zope.deprecation} module provides a function for
marking modules, classes, functions, methods and properties as deprecated,
displaying warnings when usaged in application code.")
    (license license:zpl2.1)))

(define-public python-translationstring
  (package
    (name "python-translationstring")
    (version "1.4")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "translationstring" version))
              (sha256
               (base32
                "1wvncdzi1wj37x226qcf0yycz7js6l83na0pmc9blsbfsww7b55z"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://docs.pylonsproject.org/projects/translationstring")
    (synopsis "Internationalization tooling for the Pylons project")
    (description "This package provides a library used by various Pylons
project packages for internationalization (i18n) duties related to
translation.")
    (license license:repoze)))

(define-public python-plaster
  (package
    (name "python-plaster")
    (version "1.1.2")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "plaster" version))
              (sha256
               (base32
                "167gfh0ahdll9m96ypgasji6yry2hkn9f0ml1b0lf4ccpxagrgpq"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (home-page "https://docs.pylonsproject.org/projects/plaster/en/latest/")
    (synopsis "Configuration loader for multiple config file formats")
    (description
     "Plaster is a loader interface around multiple config file formats.  It
exists to define a common API for applications to use when they wish to load
configuration.  The library itself does not aim to handle anything except a
basic API that applications may use to find and load configuration settings.
Any specific constraints should be implemented in a pluggable loader which can
be registered via an entrypoint.")
    (license license:repoze)))

(define-public python-plaster-pastedeploy
  (package
    (name "python-plaster-pastedeploy")
    (version "1.0.1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "plaster_pastedeploy" version))
              (sha256
               (base32
                "04hl71p76wnwiy195p5w51bn3c6ba0lgx8nsfm42d9s15rnjw9my"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-plaster python-pastedeploy))
    (home-page "https://github.com/Pylons/plaster_pastedeploy")
    (synopsis "Plugin for python-plaster adding PasteDeploy syntax")
    (description
     "This plugin for @code{python-plaster} adds support for PasteDeploy
syntax, it provides a plaster @code{Loader} object that can parse ini files
according to the standard set by PasteDeploy")
    (license license:expat)))

(define-public python-hupper
  (package
    (name "python-hupper")
    (version "1.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "hupper" version))
       (sha256
        (base32 "1srj7sqxdgxr0nnhh9lw8jmp64chwgg8iwfm9b4g9v7l1wbm9gq6"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; RuntimeError: timeout waiting for change to
      ;; file=/tmp/guix-build-python-hupper-1.12.1.drv-0/tmpm9n4697p
      #:test-flags #~(list "--ignore=tests/test_it.py")))
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (propagated-inputs
     (list python-watchdog))
    (home-page "https://readthedocs.org/projects/hupper")
    (synopsis "Integrated process monitor tracking changes to imported Python files")
    (description
     "Hupper is an integrated process monitor that will track changes to any
imported Python files in sys.modules as well as custom paths.  When files are
changed the process is restarted.")
    (license license:expat)))

(define-public python-pyowm
  (package
    (name "python-pyowm")
    (version "3.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/csparpa/pyowm")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32
         "1ha4pp96y3jk33qnyir5851cnj4dc06q6wqn1b0w54l3fsds28vi"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-flags #~(list "tests/unit")))
    (native-inputs (list python-pytest python-setuptools python-wheel))
    (propagated-inputs
     (list python-geojson-for-pyowm
           python-pysocks
           python-requests))
    (home-page "https://github.com/csparpa/pyowm")
    (synopsis "Python wrapper around OpenWeatherMap web APIs")
    (description
     "This package provides a Python wrapper around OpenWeatherMap web APIs.")
    (license license:expat)))

(define-public python-pyramid
  (package
    (name "python-pyramid")
    (version "2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Pylons/pyramid")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0my03b81009w9zqx5cdn9qixh0jah49hr0379n98kx2j3b8cfk1p"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-webtest
           python-zope-component))
    (propagated-inputs
     (list python-hupper
           python-plaster
           python-plaster-pastedeploy
           python-translationstring
           python-venusian
           python-webob
           python-zope-deprecation
           python-zope-interface))
    (home-page "https://trypyramid.com/")
    (synopsis "Python web-framework suitable for small and large sites")
    (description
     "Pyramid makes it easy to write web applications.  From minimal
request/response web apps to larger, grown applications.")
    (license license:repoze)))

(define-public python-pyramid-chameleon
  ;; PyPI lacks a fresh release, use the latest commit associated with
  ;; unrleased version, see:
  ;; <https://github.com/Pylons/pyramid_chameleon/issues/27>
  (let ((commit "956c77ba37120c430e871c834d3cd4ed5ac8dccf")
        (revision "0"))
    (package
      (name "python-pyramid-chameleon")
      (version (git-version "0.4.dev0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/Pylons/pyramid_chameleon")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0rsb921xi7736h1xikc904bq2zzmrj1g8qgyimjw5wxdcd8927b1"))))
      (build-system pyproject-build-system)
      (native-inputs
       (list python-pytest
             python-setuptools))
      (propagated-inputs
       (list python-chameleon
             python-pyramid))
      (home-page "https://github.com/Pylons/pyramid_chameleon")
      (synopsis "Chameleon template compiler for pyramid")
      (description
       "These package provides bindings for the Chameleon templating system
 for the Pyramid web framework.")
      (license license:repoze))))

(define-public python-pyramid-debugtoolbar
  (package
    (name "python-pyramid-debugtoolbar")
    (version "4.12.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/Pylons/pyramid_debugtoolbar")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kalb5rsrlcz62zv9a39kp28mvwg9j6gymvzxbybdnvk51v9if56"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Large diff assertion not equal faileurs.
      #~(list #$@(map (lambda (test)
                        (string-append "--deselect=tests"
                                       "/test_panels/test_sqla.py::" test))
                      (list "TestSimpleSelect::test_panel"
                            "TestTransactionCommit::test_panel"
                            "TestTransactionRollback::test_panel")))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-webtest))
    (propagated-inputs
     (list python-pyramid
           python-pyramid-chameleon
           python-pyramid-jinja2
           python-pyramid-mako
           python-selenium
           python-sqlalchemy
           python-waitress))
    (home-page "https://github.com/Pylons/pyramid_debugtoolbar")
    (synopsis "Pyramid debug toolbar")
    (description
     "This package provides an interactive HTML debugger for Pyramid
application development.")
    (license license:bsd-3)))

(define-public python-pyramid-jinja2
  (package
    (name "python-pyramid-jinja2")
    (version "2.10.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyramid_jinja2" version))
       (sha256
        (base32 "0xqnqbqhx9bkrg2ic3blflsk8xc8kh7i2dm2kha9apqkbjrqql4c"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Two tests failed with assertion not equal.
      #~(list "-k" "not test_it_relative_to_package and not test_options")))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-webtest))
    (propagated-inputs
     (list python-jinja2
           python-markupsafe
           python-pyramid
           python-zope-deprecation))
    (home-page "https://github.com/Pylons/pyramid_jinja2")
    (synopsis "Jinja2 template bindings for the Pyramid web framework")
    (description "This package provides Jinja2 template bindings for the
Pyramid web framework.")
    (license license:repoze)))

(define-public python-pyramid-mako
  ;; 1.1.0 was released in 2019, there a lot of compatibility changes on
  ;; master, us the latest commit for now.
  (let ((commit "1a6f4c00c7134530d2975f34d904b64a41b28b21")
        (revision "0"))
    (package
      (name "python-pyramid-mako")
      (version (git-version "1.1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/Pylons/pyramid_mako")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0v0571z2gby4apsalkdk83gs0d5mw79d56518h3bwwxzbq32kkns"))))
      (build-system pyproject-build-system)
      (native-inputs
       (list python-pytest
             python-setuptools))
      (propagated-inputs
       (list python-mako
             python-pyramid))
      (home-page "https://github.com/Pylons/pyramid_mako")
      (synopsis "Mako template bindings for the Pyramid web framework")
      (description
       "This package provides Mako template bindings for the Pyramid web
framework.")
      (license license:repoze))))

(define-public python-pyramid-retry
  (package
    (name "python-pyramid-retry")
    (version "2.1.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyramid_retry" version))
       (sha256
        (base32 "1jf07v6zhli0abgm2qajzfwg68bl9zy4xygjwl4svawbwrm2ga5s"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-webtest))
    (propagated-inputs
     (list python-pyramid
           python-zope-interface))
    (home-page "https://github.com/Pylons/pyramid_retry")
    (synopsis "Pyramid execution policy supporting retrying failed requests")
    (description
     "@code{pyramid_retry} is an execution policy for Pyramid that wraps requests
and can retry them a configurable number of times under certain \"retryable\"
error conditions before indicating a failure to the client.")
    (license license:expat)))

(define-public python-pyramid-tm
  (package
    (name "python-pyramid-tm")
    (version "2.6")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyramid_tm" version))
       (sha256
        (base32 "173hg16hldfh5n3mn482xx64nldk308dzri31jd0qa4528cx4j41"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-webtest))
    (propagated-inputs
     (list python-pyramid
           python-transaction))
    (home-page "https://github.com/Pylons/pyramid_tm")
    (synopsis "Centralized transaction management for Pyramid")
    (description
     "@code{pyramid_tm} is a package which allows Pyramid requests to join the
active @url{https://pypi.org/project/transaction/, transaction} as provided by
the Python transaction package.")
      (license license:repoze)))

(define-public python-random-user-agent
  (package
    (name "python-random-user-agent")
    (version "1.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "random_user_agent" version))
       (sha256
        (base32 "04nhzdh2ki7ybhjrmghxci6hcm6i03vvin2q2ynj87fbr1pa534g"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))  ; No tests.
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/Luqman-Ud-Din/random_user_agent")
    (synopsis "List of user agents")
    (description
     "This package provides a list of user agents, from a collection of more
than 326,000 known user-agents.  Users can pick a random one, or select one
based on filters.")
    (license license:expat)))

(define-public python-rangehttpserver
  (package
    (name "python-rangehttpserver")
    (version "1.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/danvk/RangeHTTPServer")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dx533fsbq1mbz3by7qkm5bh2c253nwvm8214pqbwbfq07kqkwf2"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-requests
           python-setuptools))
    (home-page "https://github.com/danvk/RangeHTTPServer")
    (synopsis "SimpleHTTPServer with support for range requests")
    (description
     "This tool provides a simple HTTP server with support for Range
requests.")
    (license license:asl2.0)))

(define-public python-manuel
  (package
    (name "python-manuel")
    (version "1.13.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "manuel" version))
       (sha256
        (base32 "0nl8psji3fizbxw34gdg22dndlg9lf5f56mnh1vr4vgsx06i4qsx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; FIXME: Tests are broken, see: <https://github.com/benji-york/manuel/pull/32>.
      #:tests? #f))
    (propagated-inputs
     (list python-setuptools)) ;install requires
    (home-page "https://pypi.org/project/manuel/")
    (synopsis "Build tested documentation")
    (description
     "Manuel lets you mix and match traditional doctests with custom test syntax.")
    (license license:asl2.0)))

(define-public python-marshmallow-jsonapi
  (package
    (name "python-marshmallow-jsonapi")
    (version "0.26.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              ;; XXX: Deprecated upstream: This repository has been archived
              ;; by the owner on Jun 6, 2024. It is now read-only.
              ;; Using a maintained fork. The pypi name of this fork
              ;; is marshmallow-jsonapi-minfork.
             (url "https://github.com/tadams42/marshmallow-jsonapi")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "07sizh4m03rrk1139ci3psh5npk42cdsdfsdp574pz1fd5ncrq91"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-faker
           python-flask
           python-pytest
           python-setuptools))
    (propagated-inputs (list python-marshmallow))
    (home-page "https://github.com/marshmallow-code/marshmallow-jsonapi")
    (synopsis "JSON:API 1.0 formatting with Marshmallow")
    (description
     "The marshmallow-jsonapi package provides a simple way to produce
@uref{https://jsonapi.org, JSON:API}-compliant data in any Python Web
framework.  It includes optional utilities to integrate with Flask.  This is a
forked version whose pypi name is @code{marshmallow_jsonapi_minfork}.")
    (license license:expat)))

(define-public python-pecan
  (package
    (name "python-pecan")
    (version "1.8.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/pecan/pecan")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0w693jpnjy358992f3jrrlf31knkqn0jvz2jx0iz7ziikprc61p8"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags '(list "--pyargs" "pecan")))
    (native-inputs
     (list gunicorn-bootstrap
           python-genshi
           python-jinja2
           python-pytest
           python-sqlalchemy
           python-webtest
           python-setuptools))
    (propagated-inputs
     (list python-mako
           python-webob))
    (home-page "http://github.com/pecan/pecan")
    (synopsis "WSGI object-dispatching web framework")
    (description "This package provides a WSGI object-dispatching web
framework, designed to be lean and fast, with few dependencies.")
    (license license:bsd-3)))

(define-public python-persistent
  (package
    (name "python-persistent")
    (version "6.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/zopefoundation/persistent/")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "19qwqg49zql2c8l4vjxjb9haw0bzd6lk8p4v3hip2irch6a4578a"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src"
                          ;; XXX: Ignore doc tests.
                          "!persistent.tests.test_docs")
                  (format #t "test suite not run~%")))))))
    (propagated-inputs
     (list python-cffi
           python-zope-deferredimport
           python-zope-interface
           python-zope-testrunner))
    (native-inputs
     (list python-manuel python-zope-testrunner python-setuptools))
    (home-page "https://github.com/zopefoundation/persistent/")
    (synopsis "Translucent persistent objects")
    (description
     "This package contains a generic persistence implementation for Python.
It forms the core protocol for making objects interact \"transparently\" with
a database such as the ZODB.")
    (license license:zpl2.1)))

(define-public python-transaction
  (package
    (name "python-transaction")
    (version "5.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "transaction" version))
       (sha256
        (base32 "0x0i5graxb93aa8bwf5rmm9zq7d7r6q2b4pw358wph5whbbpnvhh"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-zope-interface))
    (home-page "https://github.com/zopefoundation/transaction")
    (synopsis "Transaction management for Python")
    (description "This package contains a generic transaction implementation
for Python.  It is mainly used by the ZODB.")
    (license license:zpl2.1)))

(define-public python-truststore
  (package
    (name "python-truststore")
    (version "0.10.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "truststore" version))
       (sha256
        (base32 "00f3xc7720rkddsn291yrw871kfnimi6d9xbwi75xbb3ci1vv4cx"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))        ;all tests require Internet access
    (native-inputs
     (list python-flit-core))
    (home-page "https://github.com/sethmlarson/truststore")
    (synopsis "Verify certificates using native system trust stores")
    (description
     "Truststore is a library which exposes native system certificate stores (ie
\"trust stores\") through an @code{ssl.SSLContext-like} API.  This means that
Python applications no longer need to rely on certifi as a root certificate
store.")
    (license license:expat)))

(define-public python-robot-detection
  (package
    (name "python-robot-detection")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rory/robot-detection")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1gxk13rn0gw5pfc4abhfnzg8qi05xa0ygs26pgkp0swygkzq6wsq"))))
    (build-system pyproject-build-system)
    (arguments (list #:test-backend #~'unittest))
    (native-inputs (list python-setuptools))
    (propagated-inputs (list python-six))
    (home-page "https://github.com/rory/robot-detection")
    (synopsis "Detect web crawlers")
    (description
     "@code{robot_detection} is a python module to detect if a given HTTP User
Agent is a web crawler.  It uses the list of registered robots from
@url{http://www.robotstxt.org}.")
    (license license:gpl3+)))

(define-public python-robotframework-requests
  (package
    (name "python-robotframework-requests")
    (version "0.9.7")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
             (url "https://github.com/MarketSquare/robotframework-requests")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "077j8p5k41v53slyv8h32fcmqfi7m6z3r4gmyqqaawm5szfmy61m"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-requests
           python-robotframework))
    (home-page "https://github.com/MarketSquare/robotframework-requests")
    (synopsis "Robot Framework keyword library wrapper around requests")
    (description
     "@code{RequestsLibrary} is a @url{https://robotframework.org/, Robot
Framework} library aimed to provide HTTP API testing functionalities by
wrapping the @code{requests} Python library.")
    (license license:expat)))

(define-public python-pysolr
  (package
    (name "python-pysolr")
    (version "3.10.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pysolr" version))
       (sha256
        (base32 "02gl1sma5cnpd7srpri1g68lpsg3s5n3lr462p5ll8v9s4nllyqj"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ; Tests require network access.
    (native-inputs
     (list python-setuptools
           python-setuptools-scm
           python-wheel))
    (propagated-inputs
     (list python-requests))
    (home-page "https://github.com/django-haystack/pysolr/")
    (synopsis "Lightweight python wrapper for Apache Solr")
    (description
     "This module provides an interface that queries the Apache Solr server
using a pure Python implementation.")
    (license license:bsd-3)))

(define-public python-pyjsparser
  ;; XXX: This project is potentially abandonware, consider to remove in next
  ;; refresh cycle, see:
  ;; <https://github.com/PiotrDabkowski/pyjsparser/issues/28>,
  ;; <https://github.com/PiotrDabkowski/pyjsparser/issues/39>, and
  ;; <https://github.com/PiotrDabkowski/pyjsparser/issues/40>.
  (package
    (name "python-pyjsparser")
    (version "2.7.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "pyjsparser" version))
       (sha256
        (base32 "0ycmf9fsvwliqmm1n6sfz7x71y7i2kbfgn39d8lsbiccfxmxlq5y"))))
    (build-system pyproject-build-system)
    (arguments
     '(#:tests? #f)) ;no tests in PyPI
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/PiotrDabkowski/pyjsparser")
    (synopsis "Fast JavaScript parser")
    (description
     "This package provides a fast JavaScript parser (based on esprima.js)")
    (license license:expat)))

(define-public python-js2py
  (package
    (name "python-js2py")
    (properties '((commit . "2e017b86e2f18a6c8a842293b1687f2ce7baa12e")
                  (revision . "0")))
    (version (git-version "0.74"
                          (assoc-ref properties 'revision)
                          (assoc-ref properties 'commit)))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/PiotrDabkowski/Js2Py")
              (commit (assoc-ref properties 'commit))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rsac03shkm0yxq91hzxdvhb96wy168bxdw8azi25bvlm8s3l27p"))
       (patches
        (list
         (origin
           (method url-fetch)
           (uri (string-append "https://github.com/PiotrDabkowski/Js2Py/commit"
                               "/fd7df4a91fb08060914c7b1d9e94583d18f3371b"
                               ".patch"))
           (file-name (string-append name "-" version "-pull-327.patch"))
           (sha256
            (base32 "14v89v8qqrsq0d63xbilkvx19l1rk59mlrbxvd4sj138lk7160ki")))))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; tests require Node
    (native-inputs
     (list python-setuptools))
    (propagated-inputs
     (list python-pyjsparser
           python-six
           python-tzlocal))
    (home-page "https://github.com/PiotrDabkowski/Js2Py")
    (synopsis "JavaScript to Python translator")
    (description
     "This package provides a JavaScript to Python translator and a JavaScript
interpreter written in pure Python.")
    (license license:expat)))

(define-public python-http-ece
  (package
    (name "python-http-ece")
    (version "1.2.1")
    (source
      (origin
        (method git-fetch)
        (uri (git-reference
               (url "https://github.com/web-push-libs/encrypted-content-encoding")
               (commit (string-append "v" version))))
        (file-name (git-file-name name version))
        (sha256
         (base32 "16kd9dsfpyfvq4iw6bbrrqrvsnf5lwgwa6p9f3b1y56ab18y0kzx"))))
    (build-system pyproject-build-system)
    (arguments
     `(#:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'change-directory
           (lambda _ (chdir "python") #t)))))
    (native-inputs
     (list python-pytest python-setuptools))
    (propagated-inputs
     (list python-cryptography))
    (home-page "https://github.com/web-push-libs/encrypted-content-encoding")
    (synopsis "Encrypted Content Encoding for HTTP")
    (description
     "This package provides a simple implementation of Encrypted Content
Encoding for HTTP.")
    (license license:expat)))

(define-public python-imap-tools
  (package
    (name "python-imap-tools")
    (version "1.9.0")
    (source
     (origin
       (method git-fetch)               ; no tests in PyPI release
       (uri (git-reference
             (url "https://github.com/ikvk/imap_tools")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0iawc6shxn8p0ysiqiahfic5rp1r16f7rfn11c8y2fl8falckynr"))))
    (arguments
     (list
      #:test-flags
      ;; Tests require a network connection
      #~(list "-k" (string-append "not test_action"
                                  " and not test_attributes"
                                  " and not test_connection"
                                  " and not test_folders"
                                  " and not test_idle"
                                  " and not test_live"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/ikvk/imap_tools")
    (synopsis "Work with email and mailbox by IMAP")
    (description
      "This Python library provides tools to deal with email and mailboxes
over IMAP:

@itemize
@item Parsed email message attributes
@item Query builder for searching emails
@item Work with emails in folders (copy, delete, flag, move, seen)
@item Work with mailbox folders (list, set, get, create, exists, rename, delete, status)
@end itemize")
    (license license:asl2.0)))

(define-public python-hstspreload
  (package
    (name "python-hstspreload")
    (version "2025.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/sethmlarson/hstspreload")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02mdzhgdz3sprgc26qb084zy639h2zw2yc8d2vm1r18ap9k51ayq"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ; tests require external resources.
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/sethmlarson/hstspreload")
    (synopsis "Chromium HSTS Preload list as a Python package")
    (description
     "@code{python-hstspreload} contains Chromium HSTS Preload list
as a Python package.")
    (license license:bsd-3)))

(define-public python-sanic-routing
  (package
    (name "python-sanic-routing")
    (version "23.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sanic-routing" version))
       (sha256
        (base32 "014bhkharcgyprdvlk7wjxhjp1pr0cva1nwj4f2qrr23qiidrjhx"))))
    (build-system pyproject-build-system)
    (arguments
     ;; PyPi sources does not contain tests, recursive dependency on
     ;; python-sanic.
     (list #:tests? #f))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://github.com/sanic-org/sanic-routing/")
    (synopsis "Routing component for Sanic")
    (description "Internal package for @code{python-sanic}, which provides
the @code{BasicRouter}.")
    (license license:expat)))

(define-public python-sanic-testing
  (package
    (name "python-sanic-testing")
    (version "24.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sanic-org/sanic-testing/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jk8ji3zjkb0jz15jxmn98yydvzk8djqm2iwcg0d281cmp2j09bf"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-httpx))
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-sanic-minimal
           python-setuptools))
    (home-page "https://github.com/sanic-org/sanic-testing/")
    (synopsis "Test clients for Sanic")
    (description "Internal package for @code{python-sanic}, which is
meant to be the core testing utility and clients for testing Sanic
applications.")
    (license license:expat)))

(define-public python-sanic
  (package
    (name "python-sanic")
    (version "25.12.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "sanic" version))
       (sha256
        (base32 "0zxll83cvmcpiad3rri7cn9y8wi8xn7x0b00dimg0c20irhbylbv"))
       ;; Loosen requirements for both python-sanic and python-sanic-bootstrap.
       (modules '((guix build utils)))
       (snippet #~(substitute* "setup.py"
                    (("setuptools>=[0-9.]*")
                     "setuptools")))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--asyncio-mode=auto"
              "--ignore=tests/benchmark/"
              "--ignore=tests/typing/test_typing.py"
              ;; Most tests hang or fail
              "--ignore=tests/test_cli.py"
              "--ignore=tests/worker/test_worker_serve.py"
              #$@(map (lambda (test) (string-append "--deselect=tests/" test))
                      (list
                       ;; [Errno 104] Connection reset by peer
                       "test_http.py::test_chunked_trailer_smuggle_fragmented"
                       ;; Request and response object expected.
                       "test_tls.py::test_cert_sni_list"
                       ;; User 'root' does not exist
                       "test_daemon.py::test_validate_user_sets_uid_and_gid"
                       ;; Group 'root' does not exist
                       "test_daemon.py::test_validate_group_sets_gid"
                       ;; assert False
                       "test_exceptions_handler.py::test_chained_exception_handler"
                       ;; Assert 'text/xml; charset=utf-8' == 'application/xml'
                       "test_response_file.py::test_guess_content_type"
                       ;; ValueError: Exception during request:
                       ;; [InvalidStatusCode(400, Headers([('content-length',
                       ;; '149'), ('connection', 'close'), ('content-type',
                       ;; 'text/plain; charset=utf-8')]))]
                       "test_routes.py::test_websocket_route_with_subprotocols"
                       ;; No such file or directory
                       "test_unix_socket.py::test_unix_connection"
                       ;; OSError: AF_UNIX path too long
                       "worker/test_socket.py::test_configure_socket")))))
    (propagated-inputs
     (list python-aiofiles
           python-aioquic
           python-html5tagger
           python-httptools
           python-multidict
           python-sanic-routing
           python-tracerite
           python-typing-extensions
           python-ujson
           python-uvloop
           python-websockets))
    (native-inputs
     (list python-bandit
           python-beautifulsoup4
           python-chardet
           python-cryptography
           python-docutils
           python-pygments
           python-pytest
           python-pytest-asyncio
           python-pytest-benchmark
           python-pytest-sanic
           python-pytest-xdist
           python-sanic-testing
           python-setuptools
           python-slotscheck
           python-towncrier
           python-types-ujson
           python-uvicorn))
    (home-page "https://github.com/sanic-org/sanic/")
    (synopsis "Async Python web server/framework")
    (description
     "Sanic is a Python web server and web framework that's written to go
fast.  It allows the usage of the @code{async/await} syntax added in Python
3.5, which makes your code non-blocking and speedy.")
    (license license:expat)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-sanic-minimal
  (package/inherit python-sanic
    (name "python-sanic-minimal")
    (arguments (list #:tests? #f))
    (native-inputs (list python-setuptools))
    (propagated-inputs
     (list python-aiofiles
           python-html5tagger
           python-httptools
           python-multidict
           python-sanic-routing
           python-tracerite
           python-typing-extensions
           python-ujson
           python-uvloop
           python-websockets))))

;;; Deprecated on <2026-10-08>.
(define-deprecated-package python-sanic-bootstrap python-sanic-minimal)

(define-public python-socketio
  (package
    (name "python-socketio")
    (version "5.16.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/miguelgrinberg/python-socketio/")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0695mq1nijlljkmpgn3nk6gfv34rzpgxrdsld1l1vix6gxyxna0y"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; tests: 642 passed, 5 warnings
      #:test-flags
      ;; Tests freeze.
      #~(list "--ignore=tests/async/test_admin.py"
              "--ignore=tests/common/test_admin.py")))
    (native-inputs
     (list python-msgpack
           python-pytest
           python-pytest-asyncio
           python-pytest-timeout
           python-redis
           python-setuptools
           python-uvicorn
           python-valkey))
    (propagated-inputs
     (list python-bidict
           python-engineio
           ;; [optional]
           python-aiohttp
           python-requests
           python-websocket-client))
    (home-page "https://github.com/miguelgrinberg/python-socketio/")
    (synopsis "Python Socket.IO server")
    (description
     "This package provides a Python implementation of the @code{Socket.IO}
realtime client and server.")
    (license license:expat)))

(define-public python-socks
  (package
    (name "python-socks")
    (version "2.8.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/romis2012/python-socks")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x95i9w3izivdgz6hadh5kiil12i4ljk4ashgh3g0rjv2rw33vhj"))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-trio))
    (native-inputs
     (list python-anyio
           python-flask
           python-pytest
           python-pytest-asyncio
           python-pytest-trio
           python-setuptools
           python-tiny-proxy
           python-trustme
           python-yarl))
    (home-page "https://github.com/romis2012/python-socks")
    (synopsis
     "Core proxy (SOCKS4, SOCKS5, HTTP tunneling) functionality for Python")
    (description
     "Socks is a library providing core proxy (SOCKS4, SOCKS5, HTTP tunneling)
 functionality.")
    (license license:asl2.0)))

(define-public python-socksio
  (package
    (name "python-socksio")
    (version "1.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "socksio" version))
       (sha256
        (base32 "1b64j45w35jzhjhnq44bnyad9ydh1iyyd7a6j2c8phxmllyyp2zq"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-flit-core python-pytest))
    (home-page "https://github.com/sethmlarson/socksio")
    (synopsis "Sans-I/O implementation of SOCKS4, SOCKS4A, and SOCKS5")
    (description "The @code{socksio} Python module is a client-side sans-I/O
SOCKS proxy implementation.  It supports SOCKS4, SOCKS4A, and SOCKS5.
@code{socksio} is a sans-I/O library similar to @code{h11} or @code{h2}; this
means the library itself does not handle the actual sending of the bytes
through the network, it only deals with the implementation details of the
SOCKS protocols.  It can be paired with any I/O library.")
    (license license:expat)))

(define-public python-simple-websocket
  (package
    (name "python-simple-websocket")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "simple_websocket" version))
       (sha256
        (base32 "1r1all55d5dimiw3qwdhj53cxj9yjgnskcysmcscarx0g9726fbr"))))
    (build-system pyproject-build-system)
    (arguments
     ;; Requires Internet access to resolve example.com
     (list #:test-flags '(list "--ignore=tests/test_client.py")))
    (propagated-inputs (list python-wsproto))
    (native-inputs (list python-pytest
                         python-setuptools))
    (home-page "https://github.com/miguelgrinberg/simple-websocket")
    (synopsis "Simple WebSocket server and client for Python")
    (description "This package provides a simple @code{WebSocket} server and
client for Python.")
    (license license:expat)))

(define-public python-siosocks
  (package
    (name "python-siosocks")
    (version "0.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pohmelie/siosocks")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zcib4j5bfxlryfa412wmlkk8ivsiwxrfbpij5s7ag839ii2lxa5"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-pytest-asyncio
           python-pytest-trio
           python-setuptools))
    (propagated-inputs (list python-trio))
    (home-page "https://github.com/pohmelie/siosocks")
    (synopsis "SOCKSv4 & SOCKSv5 TCP proxy protocol implementation in Python")
    (description
     "This package provides a Python module and framework for sans-io socks proxy
client/server with couple io backends.

Features:
@itemize
@item Only TCP connect (no BIND, no UDP)
@item Both client and server
@item SOCKS versions: 4, 4a, 5
@item SOCKSv5 auth: no auth, username/password
@item Couple io backends: @code{asyncio}, @code{trio}, @code{socketserver}
@item One-shot socks server (@code{python -m siosocks})
@end itemize")
    (license license:expat)))

(define-public python-tiny-proxy
  (package
    (name "python-tiny-proxy")
    (version "0.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "tiny_proxy" version))
       (sha256
        (base32 "05nq62fn3p7s1a6dkdvnrzmk39d9ddrzb3pqbbli025qs3m9j1bq"))))
    (build-system pyproject-build-system)
    ;; There are only a handful of tests and they require the as yet
    ;; unpackaged httpx_socks.
    (arguments (list #:tests? #false))
    (propagated-inputs (list python-anyio))
    (native-inputs
     (list python-httpx
           python-pytest
           python-setuptools
           python-wheel))
    (home-page "https://github.com/romis2012/tiny-proxy")
    (synopsis "Simple proxy server (SOCKS4(a), SOCKS5(h), HTTP tunnel)")
    (description "This package provides a simple proxy server (SOCKS4(a),
SOCKS5(h), HTTP tunnel).")
    (license license:asl2.0)))

(define-public python-smart-open
  (package
    (name "python-smart-open")
    (version "7.3.0")
    (source
     (origin
       (method git-fetch)       ;no tests in PyPI archive
       (uri (git-reference
              (url "https://github.com/piskvorky/smart_open")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jk3dj0j7idv94g1ga5wyvybakj4l150g26cbsjkrjfpy017vxab"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--ignore=ci_helpers/"
              "--ignore=integration-tests/"
              ;; FIXME: Enable when guix/guix#1436 is resolved.
              "--deselect=tests/test_smart_open.py::ParseUriTest::test_gs_uri"
              "--deselect=tests/test_smart_open.py::ParseUriTest::test_gs_uri_contains_question_mark"
              "--deselect=tests/test_smart_open.py::ParseUriTest::test_gs_uri_contains_slash"
              "--deselect=tests/test_smart_open.py::ParseUriTest::test_scheme"
              "--ignore=tests/test_gcs.py")))
    (propagated-inputs
     (list python-azure-common
           python-azure-core
           python-azure-storage-blob
           python-boto3
           ;; python-google-cloud-storage ;see guix/guix#1436
           python-paramiko
           python-requests
           python-wrapt
           python-zstandard))
    (native-inputs
     (list python-numpy
           python-moto
           python-pytest
           python-pytest-rerunfailures
           python-responses
           python-setuptools
           python-setuptools-scm
           python-wheel))
    (home-page "https://github.com/piskvorky/smart_open")
    (synopsis "Utilities for streaming large files")
    (description
     "This package provides utilities for streaming large files (S3, HDFS,
GCS, Azure Blob Storage, gzip, bz2, etc.)")
    (license license:expat)))

(define-public python-smart-open-6
  (package
    (inherit python-smart-open)
    (name "python-smart-open")
    (version "6.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/piskvorky/smart_open")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vpx37b6lsb6iwi59776ywjrqk1czv8arlhaf9073lrsbilqvj3x"))))
    (arguments
     (list
      ;; XXX: Tests need some older native inputs, disable for now.
      #:tests? #f))))

(define-public python-w3lib
  (package
    (name "python-w3lib")
    (version "2.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "w3lib" version))
       (sha256
        (base32
         "1929layzxwdnf43hhrz7rabv388b2yibj7mnq9s62mr760mc12jw"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/scrapy/w3lib")
    (synopsis "Python library of web-related functions")
    (description
     "This is a Python library of web-related functions, such as: remove
comments, or tags from HTML snippets, extract base url from HTML snippets,
translate entities on HTML strings, among other things.")
    (license license:bsd-3)))

(define-public python-webcolors
  (package
    (name "python-webcolors")
    (version "25.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ubernostrum/webcolors")
              (commit version)))
       (sha256
        (base32 "1wknzir5252y30wcpwxb04ngmrdw1llzqmrpiajyhkm81x2lgrym"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pdm-backend python-pytest))
    (home-page "https://github.com/ubernostrum/webcolors")
    (synopsis "HTML/CSS color definitions library")
    (description "@code{python-webcolors} is a module for working with
HTML/CSS color definitions.  Normalizing and converting between the following
formats is supported.
@itemize
@item Specification-defined color names
@item Six-digit hexadecimal
@item Three-digit hexadecimal
@item Integer rgb() triplet
@item Percentage rgb() triplet
@end itemize
Only the RGB colorspace is supported.  Conversion to/from the HSL colorspace
can be handled by the @code{colorsys} module in the Python standard library.")
    (license license:bsd-3)))

(define-public python-woob
  ;; TODO: woob requires backends which are currently installed on the fly in
  ;; ~/.local/share/woob/modules/3.7/woob_modules/ , perhaps we should install
  ;; them in the store instead. Many modules are included in the modules
  ;; directory in the source tree, but it is unclear how to install them.
  ;; Many modules require extra dependencies though, so maybe they should be
  ;; packaged independently of woob itself.
  (package
    (name "python-woob")
    (version "3.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://gitlab.com/woob/woob.git")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1sy0aykff56xs4dnc7ak6m8is2zgz9fprf3i1pk8n861xz1z748i"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Deselect tests that require DNS lookup.
      #~(list
         "--deselect=tests/browser/adapters.py::TestAdapter::test_ciphers"
         "--deselect=tests/browser/browsers.py::TestBrowser::test_verify")
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                ;; packaging ~= 23.0
                (("\"packaging .*\",")
                 "")
                ;; rich~=13.0
                (("\"rich .*\",")
                 "\"rich\",")))))))
    (native-inputs
     (list nss-certs-for-test
           python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-babel
           python-colorama
           python-cssselect
           python-dateutil
           python-feedparser
           python-html2text
           python-lxml
           python-packaging
           python-pillow
           python-prettytable
           python-pycountry
           python-pyyaml
           python-requests
           python-responses
           python-rich
           python-termcolor
           python-unidecode))
    (home-page "https://woob.tech/")
    (synopsis "Woob, Web Outside Of Browsers")
    (description
     "Woob is a collection of applications able to interact with
websites, without requiring the user to open them in a browser.  It also
provides well-defined APIs to talk to websites lacking one.")
    (license license:lgpl3+)))

(define-public python-mwparserfromhell
  (package
    (name "python-mwparserfromhell")
    (version "0.7.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/earwig/mwparserfromhell")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "083ir0nccm14431mmn243862gq731ww98fwpd95zm1yccvpzdy68"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/earwig/mwparserfromhell")
    (synopsis "Python parser for MediaWiki wikicode")
    (description
     "The MediaWiki Parser From Hell is a python library package that provides
a parser for MediaWiki.

It exposes parses as normal string objects with additional methods giving
access to the special Wikicode features it contains (hyperlinks, tags,
templates…).  The parser doesn't interpolate strings at all, it remains at a
purely formal level.

Full documentation may be found at
@uref{https://mwparserfromhell.readthedocs.io, ReadTheDocs}")
    (license license:expat)))

(define-public python-tweepy
  (package
    (name "python-tweepy")
    (version "4.16.0")
    (source
     (origin
       (method git-fetch)
       (uri
        (git-reference
          (url "https://github.com/tweepy/tweepy")
          (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1k99qf0h1ykz0c56wdnlsyvd6zrcsrc4rl7rnlaxrpjppxjnpcpn"))))
    (build-system pyproject-build-system)
    (arguments
     ;; tests: 149 passed, 3 skipped, 1 warning
     (list #:test-backend #~'unittest
           #:test-flags #~(list "discover" "tests")))
    (native-inputs
     (list nss-certs-for-test
           python-flit-core
           python-urllib3-1.26
           python-vcrpy))
    (propagated-inputs
     (list python-aiohttp
           python-async-lru
           python-oauthlib
           python-requests
           python-requests-oauthlib))
    (home-page "https://www.tweepy.org/")
    (synopsis "Twitter library for Python")
    (description
     "This package provides @code{Tweepy}, an easy-to-use Python library for
accessing the Twitter API.")
    (license license:expat)))

(define-public python-quart
  (package
    (name "python-quart")
    (version "0.20.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pallets/quart")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1gk6vg2cwpn70aald3m50xibjqjamgpz7an11h82w1fig6zmw2il"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Not sure why test fails; related to a change in dependencies.
      #~(list "-k" "not test_cli_blueprints[cli_group2-args2]")))
    (native-inputs
     (list python-flit-core
           python-pytest
           python-pytest-asyncio))
    (propagated-inputs
     (list hypercorn
           python-aiofiles
           python-blinker
           python-click
           python-dotenv
           python-flask
           python-itsdangerous
           python-jinja2
           python-markupsafe
           python-toml
           python-werkzeug))
    (home-page "https://gitlab.com/pgjones/quart/")
    (synopsis "Python ASGI web microframework with the same API as Flask")
    (description
     "This package provides a Python ASGI web microframework with the same API
as Flask.")
    (license license:expat)))

(define-public python-quart-trio
  (package
    (name "python-quart-trio")
    (version "0.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "quart_trio" version))
       (sha256
        (base32 "130r8hdk7xxjp380z1r3m28lw86q2a6g9rf0mgp9gs6hk04q9v02"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-coverage-pytest-options
            (lambda _
              (substitute* "pyproject.toml"
                (("--no-cov-on-fail") "")))))))
    (native-inputs
     (list python-pdm-backend
           python-pytest
           python-pytest-sugar
           python-pytest-trio))
    (propagated-inputs
     (list hypercorn
           python-quart
           python-trio))
    (home-page "https://github.com/pgjones/quart-trio")
    (synopsis "Extension for Quart to support the Trio event loop")
    (description
     "This package provides a Quart extension to provide Trio support.  This
is an alternative to using the asyncio event loop present in the Python
standard library and supported by default in Quart.")
    (license license:expat)))

(define-public python-protego
  (package
    (name "python-protego")
    (version "0.4.0")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "protego" version))
        (sha256
          (base32 "1xn2aska8v94jqnbyv4ywczb55gaqvr298q8ybhs168knrifd9ck"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/scrapy/protego")
    (synopsis "Python robots.txt parser with support for modern conventions")
    (description "Protego is a pure-Python @file{robots.txt} parser with support
for modern conventions.")
    (license license:bsd-3)))

(define-public python-parsel
  (package
    (name "python-parsel")
    (version "1.10.0")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "parsel" version))
        (sha256
          (base32 "1050v20gzijfcaxpm1d4bvxqw2l7xhyf9pxrawrv8lczanwpvw8l"))))
    (build-system pyproject-build-system)
    (propagated-inputs
      (list python-cssselect
            python-jmespath
            python-lxml
            python-typing-extensions
            python-w3lib))
    (native-inputs
      (list python-psutil python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/scrapy/parsel")
    (synopsis "Extract data from HTML and XML using XPath and CSS selectors")
    (description "Parsel is a library to extract and remove data from
HTML and XML using XPath and CSS selectors, optionally combined with
regular expressions.")
    (license license:bsd-3)))

(define-public python-scrapy
  (package
    (name "python-scrapy")
    (version "2.13.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "scrapy" version))
       (sha256
        (base32 "0k90pni6vkj7axx3cji0b2x7yg4yfh5kh1csqiq9ssp42265h5xz"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:test-flags
           #~(list "--numprocesses" (number->string (parallel-job-count))
                   "-k" (string-join
                         ;; ConnectionRefusedError: [Errno 111] Connection
                         ;; refused
                         (list "not test_append"
                               "test_append_active_mode"
                               "test_overwrite"
                               "test_overwrite_active_mode"
                               "test_persist"
                               ;; AssertionError
                               "test_start_deprecated_super")
                         " and not ")
                   ;; Skip documentation testing.
                   "--ignore=docs")
           #:phases
           #~(modify-phases %standard-phases
               (add-before 'check 'prepare-test-environment
                 (lambda _
                   (setenv "HOME" "/tmp"))))))
    (propagated-inputs
     (list python-cryptography
           python-cssselect
           python-defusedxml
           python-itemadapter
           python-itemloaders
           python-lxml
           python-packaging
           python-parsel
           python-protego
           python-pydispatcher
           python-pyopenssl
           python-pypydispatcher
           python-queuelib
           python-service-identity
           python-tldextract
           python-twisted
           python-w3lib
           python-zope-interface))
    (native-inputs
     (list nss-certs-for-test
           python-hatchling
           python-pexpect
           python-pytest
           python-pytest-xdist
           python-setuptools
           python-sybil
           python-testfixtures))
    (home-page "https://scrapy.org")
    (synopsis "High-level Web crawling and Web scraping framework")
    (description "Scrapy is a fast high-level web crawling and web
scraping framework, used to crawl websites and extract structured data
from their pages.  It can be used for a wide range of purposes, from data
mining to monitoring and automated testing.")
    (license license:bsd-3)))

(define sdmx-test-data
  (let* ((commit "cd7899341b46e179e9f19b638478d70197e12c74")
         (revision "1")
         (name "sdmx-test-data")
         (version (git-version "0" revision commit)))
    (origin
      (method git-fetch)
      (uri (git-reference
            (url "https://github.com/khaeru/sdmx-test-data")
            (commit commit)))
      (file-name (git-file-name name version))
      (sha256
       (base32 "1n9y83raxxpgljbi0wjj27lhmyn19fnc2325a6cchwsa3b65ywv7")))))

(define-public python-sdmx1
  (package
    (name "python-sdmx1")
    (version "2.26.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/khaeru/sdmx")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "096c60pxzcw71bc9fj3hpjprrdiia365rqalapxx56g6g1vkgka9"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; 804 passed, 122 skipped, 28 deselected, 23 xfailed, 1 xpassed, 3 warnings
         ;; XXX: 'Version' object has no attribute 'pre'
         "--ignore=sdmx/tests/model/test_version.py"
         ;; Most of these tests require network connection.
         "--ignore=sdmx/tests/test_client.py"
         "--ignore=sdmx/tests/test_sources.py"
         "--ignore=sdmx/tests/test_docs.py"
         "--ignore=sdmx/tests/test_session.py"
         "--ignore=sdmx/tests/writer/test_xml.py"
         "--ignore=sdmx/tests/reader/test_xml_v21.py"
         "--deselect=sdmx/tests/convert/test_pandas.py::test_dataset_constraint"
         ;; Wrong python-flaky version
         "--deselect=sdmx/tests/format/test_xml.py::test_install_schemas_in_user_cache"
         "--deselect=sdmx/tests/format/test_xml.py::test_install_schemas"
         "--deselect=sdmx/tests/format/test_xml.py::test_validate_xml_from_v2_1_samples"
         "--deselect=sdmx/tests/format/test_xml.py::test_validate_xml_from_v3_0_samples"
         "--deselect=sdmx/tests/format/test_xml.py::test_validate_xml_invalid_doc"
         "--deselect=sdmx/tests/format/test_xml.py::test_validate_xml_invalid_message_type"
         "--deselect=sdmx/tests/format/test_xml.py::test_validate_xml_max_errors"
         ;; sqlite3.OperationalError
         "--deselect=sdmx/tests/util/test_requests.py::TestOfflineAdapter::test_raises")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-version
            (lambda _
              ;; versioningit needs git tags; patch pyproject.toml to use
              ;; static version and create _version.py directly.
              (substitute* "pyproject.toml"
                (("version.source = \"versioningit\"")
                 "
[tool.hatch.version]
path = \"sdmx/_version.py\"")
                ((", \"versioningit\"")
                 ""))
              (call-with-output-file "sdmx/_version.py"
                (lambda (port)
                  (format port "__version__ = \"~a\"~%" #$version)))))
          (add-before 'check 'pre-check
            (lambda _
              (setenv "SDMX_TEST_DATA" #$sdmx-test-data)
              (setenv "HOME" (dirname (getcwd))))))))
    (propagated-inputs
     (list python-dateutil
           python-lxml
           python-pandas
           python-platformdirs
           python-requests))
    (native-inputs
     (list python-filelock
           python-flaky
           python-hatchling
           python-jinja2
           python-pyarrow
           python-pytest
           python-pytest-cov
           python-pytest-xdist
           python-requests-mock
           python-requests-cache
           python-responses))
    (home-page "https://sdmx1.readthedocs.io")
    (synopsis "Statistical Data and Metadata eXchange (SDMX) for Python")
    (description "This package provides a Python implementation of the
SDMX 2.1 and 3.0 standards for Statistical Data and Metadata eXchange.
These standards are developed and used by statistical agencies and
international organisations.  This package can be used to:
@itemize
@item Explore and retrieve data available from SDMX-REST web services
operated by providers including the World Bank, International Monetary
Fund, Eurostat, OECD, and United Nations;
@item Read and write data and metadata in file formats including
SDMX-ML (XML), SDMX-JSON, and SDMX-CSV;
@item Convert data and metadata into @code{python-pandas} objects, for
use with the analysis, plotting, and other tools in the Python data
science ecosystem;
@item Apply the SDMX information model (IM) to structure and publish
your own data.
@end itemize")
    (license license:asl2.0)))

(define-public python-jstyleson
  (let ((commit "8c47cc9e665b3b1744cccfaa7a650de5f3c575dd")
        (revision "0"))
    (package
    (name "python-jstyleson")
    (version (git-version "0.0.2" revision commit))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/linjackson78/jstyleson")
              (commit commit)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0r72mq7h294w5icpdbjd202w25kwr1dz7nh79f6m74xisc9cixia"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-pytest python-setuptools))
    (home-page "https://github.com/linjackson78/jstyleson")
    (synopsis "JSON parser supporting js-style comments")
    (description
     "@code{jstyleson} is a Python library to parse JSON.  Contrary to the
standard Python @code{json} library, it understands js-style comments.
Trailing comma is also supported.")
    (license license:expat))))

(define-public python-html-text
  (package
    (name "python-html-text")
    (version "0.7.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "html_text" version))
       (sha256
        (base32 "10lixghras86av966ha9piqfl1iscf7nffg69dmz13sxjh371jrx"))))
    (build-system pyproject-build-system)
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (propagated-inputs
     (list python-lxml
           python-lxml-html-clean))
    (home-page "https://github.com/TeamHG-Memex/html-text")
    (synopsis "Extract text from HTML")
    (description "HTML to Text is a Python library for extract text from HTML.
Contrary to other solution such as LXML or Beautiful Soup, the text extracted
with @code{html_text} does not contain elements such as JavaScript or inline
styles not normally visible to users.  It also normalizes white space
characters in a smarter, more visually pleasing style.")
    (license license:expat)))

(define-public python-mf2py
  (package
    (name "python-mf2py")
    (version "2.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/microformats/mf2py")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ajnf0zrh1l48fvix9fbs1qvgbqhiljqnrm51rx44p7dbarpw4ls"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-mock python-poetry-core python-pytest))
    (propagated-inputs
     (list python-beautifulsoup4 python-html5lib python-requests))
    (home-page "https://github.com/microformats/mf2py")
    (synopsis "Python Microformats2 parser")
    (description
     "This Python library provides a Microformats2 parser implementing the
full Microformats2 (mf2) specification, including backward compatibility with
Microformats1 (mf1).")
    (license license:expat)))

(define-public python-wadllib
  (package
    (name "python-wadllib")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "wadllib" version))
       (sha256
        (base32 "09vlfg4mzdmkqk6br7j8ms3116qk5am0nf4v1jkzwd7swhisznqy"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; XXX: Doctests are currently failing.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (if tests?
                  (invoke "zope-testrunner" "--test-path=src")
                  (format #t "test suite not run~%")))))))
    (native-inputs
     (list python-multipart python-setuptools python-zope-testrunner))
    (propagated-inputs (list python-lazr-uri))
    (home-page "https://launchpad.net/wadllib")
    (synopsis "Web Application Description Language (WADL) navigation library")
    (description "The @code{wadllib} Python library allows navigating HTTP
resources using Web Application Description Language (WADL) files as guides.")
    (license license:lgpl3)))

(define-public python-zeep
  (package
    (name "python-zeep")
    (version "4.3.1")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "zeep" version))
       (sha256
        (base32 "0vm0asfak0pxfa9i753imcy72hk8gkxbj6pmw185b7dhw7lqalzl"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'compatibility
           (lambda _
             ;; Relax requests-file requirement.
             (substitute* "pyproject.toml"
               (("\"requests-file.*\",")
                "\"requests-file\","))
             ;; httpx removed the "proxies" keyword.  It's now either "mounts"
             ;; or "proxy".  See https://github.com/encode/httpx/pull/2879.
             (substitute* "src/zeep/transports.py"
               (("proxies=") "proxy="))))
         ;; One test requires write access
         (add-before 'check 'set-HOME
           (lambda _ (setenv "HOME" (getcwd)))))))
    (propagated-inputs
     (list python-attrs
           python-isodate
           python-lxml
           python-platformdirs
           python-pytz
           python-requests
           python-requests-file
           python-requests-toolbelt))
    (native-inputs
     (list nss-certs-for-test
           python-freezegun
           python-pretend
           python-pytest
           python-pytest-asyncio
           python-pytest-httpx
           python-requests-mock
           python-setuptools
           python-wheel))
    (home-page "https://docs.python-zeep.org/en/stable/")
    (synopsis "Python SOAP client based on lxml / requests")
    (description "Zeep is a Python SOAP client.  Highlights:

@itemize
@item Build on top of @code{lxml} and @code{requests}.
@item Support for Soap 1.1, Soap 1.2 and HTTP bindings.
@item Support for WS-Addressing headers.
@item Support for WSSE (UserNameToken / x.509 signing).
@item Support for @code{asyncio} via @code{httpx}.
@item Experimental support for XOP messages.
@end itemize")
    (license license:expat)))

(define-public python-http-client
  (package
    (name "python-http-client")
    (version "3.3.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sendgrid/python-http-client")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0z0ziw3f4zw5fj4spiwhhs2x8qs3i5999ry2p6a5sc8b1lkkj2zi"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-backend #~'unittest
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-tests
            (lambda _
              ;; The test expects the copyright to be updated each year.
              (substitute* "tests/test_daterange.py"
                (("time\\.strftime\\(\"%Y\"\\)") "2022")))))))
    (native-inputs
     (list python-setuptools))
    (home-page "https://github.com/sendgrid/python-http-client")
    (synopsis "HTTP REST client for Python")
    (description
     "This package provides access to any RESTful or RESTful-like API.")
    (license license:expat)))

(define-public python-sendgrid
  (package
    (name "python-sendgrid")
    (version "6.9.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sendgrid/sendgrid-python")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kvp4gm3bpcsj2mkv05pgvlcv1jlsfhcljcv61wz5kq9d273h7rg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list "--ignore=test/integ"
              ;; Network access is required.
              "--ignore=live_test.py")))
    (native-inputs
     (list python-pytest
           python-setuptools))
    (propagated-inputs
     (list python-cryptography
           python-http-client
           python-flask
           python-pyyaml
           python-six                            ;hard dependency
           python-starkbank-ecdsa
           python-werkzeug))
    (home-page "https://github.com/sendgrid/sendgrid-python/")
    (synopsis "SendGrid API library for Python")
    (description
     "The @code{sendgrid} Python library allows access to the
SendGrid Web API v3.  Version 3+ of the library provides full support for all
SendGrid Web API v3 endpoints, including the new v3 /mail/send.")
    (license license:expat)))

(define-public python-sse-starlette
  (package
    (name "python-sse-starlette")
    (version "3.4.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/sysid/sse-starlette")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jzy3mjszl7fr524cggyf8k97x6jpykvmxldmm2ckmrqjpyj8jmz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~(list
         ;; XXX: Server fails to start.
         "--ignore=tests/experimentation/test_multiple_consumers_asyncio.py"
         "--ignore=tests/experimentation/test_multiple_consumers_threads.py"
         ;; XXX: Missing test dependency - testcontainers, Docker is required.
         "--ignore=tests/integration/test_multiple_consumers.py")))
    (native-inputs
     (list python-asgi-lifespan
           python-httpx
           python-portend
           python-pytest
           python-pytest-asyncio
           python-psutil
           python-setuptools
           python-tenacity
           python-uvicorn))
    (propagated-inputs
     (list python-anyio
           python-starlette))
    (home-page "https://github.com/sysid/sse-starlette")
    (synopsis "SSE plugin for Starlette")
    (description
     "This package provides SSE plugin for Starlette.")
    (license license:bsd-3)))

(define-public python-sseclient-py
  (package
    (name "python-sseclient-py")
    (version "1.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/mpetazzoni/sseclient")
              (commit (string-append "sseclient-py-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1yi2v8z89mygsr1vzyc4r3j7flr3jrh6a6kzqfdh86i5a5j5v280"))))
    (build-system pyproject-build-system)
    (native-inputs (list python-hatchling python-pytest))
    (arguments
     (list
      #:test-backend #~'unittest
      #:test-flags #~'("discover" "--verbose" "tests")))
    (home-page "https://github.com/mpetazzoni/sseclient")
    (synopsis "Pure-Python Server Side Events (SSE) client")
    (description
     "This package provides a Python client for SSE event sources that
seamlessly integrates with @code{urllib3} and @code{requests}.")
    (license license:asl2.0)))

(define-public python-starlette
  (package
    (name "python-starlette")
    (version "1.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/encode/starlette")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18zx3zns22ciynlk2lal3fq1raz96kn72p05sq39fzfds29bcf7m"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      ;; Drop dependency on httpx which is unmaintained.
      #:test-flags #~(list "--ignore=tests/middleware/test_opentelemetry.py")))
    (native-inputs
     (list python-hatchling
           python-pytest))
    (propagated-inputs
     (list python-anyio
           python-typing-extensions
           ;; [optinoal]
           python-itsdangerous
           python-jinja2
           python-opentelemetry-api
           python-multipart
           python-pyyaml
           python-httpx2))
    (home-page "https://github.com/encode/starlette")
    (synopsis "Little ASGI library")
    (description
     "Starlette is a lightweight ASGI (Asynchronous Server Gateway Interface)
framework/toolkit for building async web services in Python.")
    (license license:bsd-3)))

;; A bare minimal package, mainly to use in tests and reduce closure size.
;; Tests are left out in the main package to slim down native-inputs and
;; propagated-inputs.
(define-public python-starlette-minimal
  (package/inherit python-starlette
    (name "python-starlette-minimal")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:tests? _ #t) #f)))
    (native-inputs
     (list python-hatchling))
    (propagated-inputs
     (list python-anyio python-typing-extensions))))

(define-public python-starsessions
  (package
    (name "python-starsessions")
    (version "1.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/alex-oleshkevich/starsessions")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "00dkdhp22vfmcn0w4y7f2ii8m1xj5i7409x58g3l8lvk6v5ng2nf"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; These tests require a running redis server
      '(list "--ignore=tests/backends/test_redis.py"
             ;; XXX: this failure indicates a real compatibility problem, but
             ;; it seems restricted to the tests only.
             ;; AttributeError: 'Cookies' object has no attribute
             ;; 'clear_session_cookies'
             "-k"
             (string-append "not test_session_clears_on_tab_close"
                            ;; This fails because an error is not raised.
                            " and not test_session_wants_secret_key"))
      #:phases
      '(modify-phases %standard-phases
         (add-after 'unpack 'compatibilitiy
           (lambda _
             ;; aioredis has been renamed
             (substitute* "starsessions/backends/redis.py"
               (("aioredis") "redis")))))))
    (propagated-inputs
     (list python-redis
           python-itsdangerous
           python-starlette))
    (native-inputs
     (list python-httpx
           python-poetry-core
           python-pytest
           python-pytest-asyncio
           python-requests))
    (home-page "https://github.com/alex-oleshkevich/starsessions")
    (synopsis "Pluggable session support for Starlette and FastAPI")
    (description
     "This package adds pluggable session backends and ships default
@code{InMemoryBackend} and @code{CookieBackend} implementations for Starlette
and FastAPI.")
    (license license:expat)))

(define-public python-whereismyip
  (package
    (name "python-whereismyip")
    (version "0.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "whereismyip" version))
       (sha256
        (base32 "0psrlvax8249ccs2rvgdygpckzz22vxjcyzr2pql06d48k61gk54"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #false)) ; There are no tests.
    (native-inputs (list python-setuptools))
    (home-page "https://pypi.org/project/whereismyip/")
    (synopsis "Queries multiple geolocation services until one succeeds")
    (description
     "This package provides a simple Python library that queries multiple geolocation
services until one succeeds.")
    (license license:gpl3)))

(define-public python-whitenoise
  (package
    (name "python-whitenoise")
    (version "6.12.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/evansd/whitenoise")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1v4hdglf0zhvc1d6h836myz8pnxyp3x2r6j1amvqvxq8gbzrmp58"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "-k" "not test_modified"))) ; HTTP 304 error
    (native-inputs
     (list python-brotli
           python-django-minimal
           python-requests
           python-pytest
           python-setuptools))
    (home-page "https://github.com/evansd/whitenoise")
    (synopsis "Static file serving for WSGI applications")
    (description
     "WhiteNoise allows your web app to serve its own static files, making it
a self-contained unit that can be deployed anywhere without relying on nginx,
Amazon S3 or any other external service.")
    (license license:expat)))

(define-public python-suds
  (package
    (name "python-suds")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "suds" version))
       (sha256
        (base32 "1byyg7b2ixpr8hc849a6dd0qn5daxqawz6lb3php8lrmsb1n5cc3"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               ;; XXX: chirp expects suds instead of suds_community
               (add-after 'install 'add-custom-dist-info
                 (lambda _
                   (for-each
                    (lambda (dir)
                      (with-directory-excursion (dirname dir)
                        (symlink
                         (basename dir)
                         (string-append "suds-" #$version ".dist-info"))))
                    (find-files #$output
                                (lambda (file stat)
                                  (string-suffix? ".dist-info" file))
                                #:directories? #t)))))))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-wheel))
    (home-page "https://github.com/suds-community/suds")
    (synopsis "Lightweight SOAP python client for consuming Web Services")
    (description
     "Suds is a lightweight SOAP-based web service client for Python.")
    (license license:lgpl3+)))

(define-public python-pyactiveresource
  (package
    (name "python-pyactiveresource")
    (version "2.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Shopify/pyactiveresource")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03pw6fwqjn09fbd6xmng0arlz75pp6ykw25c8d1snp4bxlzkrwqf"))))
    (build-system pyproject-build-system)
    ;; XXX: The package is fine, but the tests started failing on Python@3.12.
    ;; The package is not actively maintained, consider removing it once leaf.
    (arguments (list #:tests? #f))
    (native-inputs
     (list python-dateutil python-pytest python-pyyaml python-setuptools))
    (propagated-inputs (list python-six))
    (home-page "https://github.com/Shopify/pyactiveresource/")
    (synopsis "ActiveResource for Python")
    (description
     "This package provides a Python port of the ActiveResource project.

Active Resource attempts to provide a coherent wrapper object-relational
mapping for REST web services.  It follows the same philosophy as Active
Record, in that one of its prime aims is to reduce the amount of code needed
to map to these resources.  This is made possible by relying on a number of
code- and protocol-based conventions that make it easy for Active Resource to
infer complex relations and structures.")
    (license license:expat)))

(define-public python-shopifyapi
  (package
    (name "python-shopifyapi")
    (version "12.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Shopify/shopify_python_api")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11zjm3aspb247wwlmfmq6wwk6lv3xyv3lqnd78sczjg9anba3779"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~'("-k"
          ;; Disable a failing test.
          "not test_raises_if_aud_doesnt_match_api_key")))
    (native-inputs (list python-mock python-pytest python-setuptools))
    (propagated-inputs (list python-pyactiveresource python-pyjwt
                             python-pyyaml python-six))
    (home-page "https://github.com/Shopify/shopify_python_api")
    (synopsis "Shopify API for Python")
    (description
     "This package provides the Shopify API for Python.

The ShopifyAPI library allows Python developers to programmatically access the
admin section of stores using an ActiveResource-like interface similar the
ruby Shopify API gem.  The library makes HTTP requests to Shopify in order to
list, create, update, or delete resources (e.g. Order, Product, Collection).")
    (license license:expat)))

(define-public python-pybadges
  (package
    (name "python-pybadges")
    (version "3.0.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/google/pybadges")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               "1zgb9idz7m3mzf8wvik0gwmyrxp753axqjv2pab326cr5myj1s4b")))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      #~'("-k"
          ;; Disable network dependent tests.
          "not test_changes and not test_not_image_url and not test_http_url")))
    (propagated-inputs (list python-jinja2 python-requests python-setuptools))
    (native-inputs (list python-flask
                         python-fonttools
                         python-pillow
                         python-pytest
                         python-wheel
                         python-xmldiff))
    (home-page "https://github.com/google/pybadges")
    (synopsis "Generate Github-style badges on the command-line")
    (description
     "This package provides @code{python-pybadges}: a library and command-line
tool for generating Github-style badges as SVG images.")
    (license license:asl2.0)))

(define-public python-pynetbox
  (package
    (name "python-pynetbox")
    (version "7.4.1")
    (source (origin
              (method url-fetch)
              (uri (pypi-uri "pynetbox" version))
              (sha256
               (base32
                "1hq0mqykwdsmcrj61fxxzdkpc7wnld4grhkcxy560ym79jbbb0iz"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags
      ;; Integration tests depend on docker.
      '(list "--ignore=tests/integration")))
    (propagated-inputs (list python-packaging python-requests))
    (native-inputs
     (list python-pytest
           python-setuptools
           python-setuptools-scm
           python-wheel))
    (home-page "https://github.com/netbox-community/pynetbox")
    (synopsis "NetBox API client library")
    (description "Python module to query and edit data stored in a
@url{https://netbox.dev,NetBox} instance.")
    (license license:asl2.0)))

(define-public python-waybackpack
  (package
    (name "python-waybackpack")
    (version "0.6.4")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "waybackpack" version))
       (sha256
        (base32 "16lcr2hv7gmp199fh3psrnv68j20pfxria8v6gchrpl1jqx9f923"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f)) ; would require network (and SSL certificates)
    (propagated-inputs (list python-requests))
    (native-inputs (list python-pytest python-setuptools python-wheel))
    (home-page "https://github.com/jsvine/waybackpack")
    (synopsis
     "Download the entire Wayback Machine archive for a given URL")
    (description
     "This package provides a library and a command-line tool that lets
you download the entire Wayback Machine archive for a given URL.")
    (license license:expat)))

(define-public python-xyzservices
  (package
    (name "python-xyzservices")
    (version "2025.4.0")
    (source
      (origin
        (method url-fetch)
        (uri (pypi-uri "xyzservices" version))
        (sha256
          (base32 "1n096zg9bd4n6w6axcm16m9sxdkc6qy1mipva0scbyj86rqn9rvg"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:test-flags #~(list "-m" "not request")))
    (native-inputs
     (list python-pytest
           python-mercantile
           python-requests
           python-setuptools
           python-setuptools-scm))
    (home-page "https://github.com/geopandas/xyzservices")
    (synopsis "Source of XYZ tiles providers")
    (description "@code{xyzservices} is a lightweight library providing a
repository of available XYZ services offering raster basemap tiles.  The
repository is provided via Python API and as a compressed JSON file.")
    (license license:bsd-3)))

(define-public s3cmd
  (package
    (name "s3cmd")
    (version "2.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/s3tools/s3cmd")
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "168c49d1v8r7azv66zz0w07jalf434c2jpg2xzads5jnxzmiy73k"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f                       ; XXX: Tests require network access.
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'hide-wrapping
            (lambda _
              (substitute* "S3/MultiPart.py"
                (("sys\\.argv\\[0\\]")
                 "\"s3cmd\""))
              (substitute* "s3cmd"
                (("optparser\\.get_prog_name\\(\\)")
                 "\"s3cmd\"")))))))
    (native-inputs (list python-setuptools))
    (inputs (list python-dateutil python-magic))
    (home-page "https://s3tools.org/s3cmd")
    (synopsis "Command line tool for S3-compatible storage services")
    (description
     "S3cmd is a command line tool for uploading, retrieving and managing data
in storage services that are compatible with the Amazon Simple Storage
Service (S3) protocol, including S3 itself.  It supports rsync-like backup,
GnuPG encryption, and more.  It also supports management of Amazon's
CloudFront content delivery network.")
    (license license:gpl2+)))
