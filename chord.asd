;;;; chord — a text-to-speech engine in pure Common Lisp.
;;;;
;;;; No FFI, no foreign libraries, no C.  The voice is a VITS graph exported from
;;;; ONNX; mill executes it node for node so that every one of its 2755 nodes can
;;;; be compared against onnxruntime's answer.  What is in this system is the two
;;;; ends mill knows nothing about: English text in, and a waveform out.

(asdf:defsystem #:chord
  :description "Neural text-to-speech in pure Common Lisp."
  :author "ynniv"
  :license "MIT"
  :depends-on (#:mill)
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "speech")
                             ;; grapheme-to-phoneme: CMUdict (BSD) for the words
                             ;; English has written down, learned rules for the
                             ;; rest, and one table to the voice's own IPA
                             (:file "strings")
                             (:file "lts-data")
                             (:file "lts")
                             (:file "lexicon")
                             (:file "arpabet")
                             (:file "text")
                             (:file "g2p"))))
  :in-order-to ((asdf:test-op (asdf:test-op "chord/test"))))

;; The offline gates (bin/test): the text normaliser, the letter-to-sound rules, text to IPA.
(asdf:defsystem #:chord/test
  :description "chord's offline gates: text-gate, lts-gate and g2p-gate, in one image."
  :depends-on (#:chord)
  :components ((:module "inspect" :components ((:file "gates"))))
  ;; RUN signals an error when a gate fails: test-op ignores what PERFORM returns.
  :perform (asdf:test-op (o c) (uiop:symbol-call '#:chord.test '#:run)))

;; Fetching a voice needs an HTTPS client, and weft's is pure CL — but a chord that only ever
;; loads a voice already on disk should not have to carry a TLS stack, so it is a separate system.
(asdf:defsystem #:chord/fetch
  :description "Download a Piper voice over weft's pure-CL TLS, with the licence of each stated."
  :author "ynniv"
  :license "MIT"
  :depends-on (#:chord #:weft/fetch)
  :serial t
  :components ((:module "src" :serial t :components ((:file "fetch")))))
