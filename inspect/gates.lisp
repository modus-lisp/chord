;;;; inspect/gates.lisp — chord's offline gates, in one image: what bin/test runs.
;;;;
;;;; The front end's three: text normalisation (text-gate), the learned letter-to-sound
;;;; rules on the held-out slice (lts-gate), and text to IPA end to end (g2p-gate, whose
;;;; voice-inventory check runs only when $GLASS_VOICE names a voice).  node-gate and
;;;; pool-gate need a voice and onnxruntime's fixtures, so they are run by hand; profile.lisp
;;;; is a tool.
;;;;
;;;; Each gate is still a script, `$LISP --non-interactive --load inspect/text-gate.lisp';
;;;; here each is LOADed in turn, and a failure signals instead of ending the image.

(defpackage #:chord.test (:use #:cl) (:export #:run #:*gates*))
(in-package #:chord.test)

(defparameter *gates* '("text-gate" "lts-gate" "g2p-gate"))

(defun run-gate (name)
  "Load inspect/NAME.lisp.  T, or NIL after printing why it failed."
  (format t "~&### ~a ###~%" name)
  (handler-case
      (let ((*package* (find-package '#:cl-user)))
        (handler-bind ((warning #'muffle-warning))
          (load (asdf:system-relative-pathname "chord" (format nil "inspect/~a.lisp" name))))
        t)
    (error (e) (format t "~&  -> ~a FAILED: ~a~%" name e) nil)))

(defun run ()
  "Every gate, even after one fails; signals an error if any did."
  (let ((failed (remove-if #'run-gate *gates*)))
    (format t "~&===============================~%")
    (if failed
        (error "chord: ~d gate(s) failed: ~{~a~^, ~}" (length failed) failed)
        (format t "chord: all offline gates green~%"))
    t))
