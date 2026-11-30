;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Florian Margaine <florian@platform.sh>

(in-package #:nucleotide)

(defvar *wm*)

(defstruct keyboard
  proxy
  layout-index
  name)

(define-handler (wm (config river-xkb-config-v1) :xkb-keyboard) (proxy)
  (let ((keyboard (make-keyboard :proxy proxy)))
    (push keyboard (wm-keyboards wm))
    (forward-events wm proxy keyboard)))

(define-handler (wm (keyboard keyboard) :removed) ()
  (setf (wm-keyboards wm) (remove keyboard (wm-keyboards wm)))
  (when (eq keyboard (wm-keyboard-layout wm))
    (setf (wm-keyboard-layout wm) (find-if #'keyboard-layout-index (wm-keyboards wm))))
  (river-xkb-keyboard-v1.destroy (keyboard-proxy keyboard))
  (mark-dirty wm))

(define-handler (wm (keyboard keyboard) :layout) (index name)
  (setf (keyboard-layout-index keyboard) index
        (keyboard-name keyboard) name
        (wm-keyboard-layout wm) keyboard)
  (when (eql index (wm-keyboard-layout-notification wm))
    (setf (wm-keyboard-layout-notification wm) nil)
    (notify "Keyboard layout: ~A" (or name index)))
  (mark-dirty wm))

(defun keyboard-layout-name (&optional (wm *wm*))
  "The layout name most recently reported by a keyboard, or NIL without one."
  (let ((keyboard (and wm (wm-keyboard-layout wm))))
    (and keyboard (keyboard-name keyboard))))

(defun keyboard-layout-indices-p (object)
  (and (consp object) (list-of-p '(and wire-int unsigned-byte) object)))

(define-value-type keyboard-layout-indices "a non-empty list of layout indices like (0 1)"
  :type (satisfies keyboard-layout-indices-p))

(define-command switch-keyboard-layout (wm layouts)
  "Cycle all keyboards through LAYOUTS, indices into their configured keymaps.
Use the most recently reported layout to choose the next index. If it is not in
LAYOUTS, start with the first index. River ignores indices outside each keymap."
  (declare (type keyboard-layout-indices layouts))
  (let ((keyboard (wm-keyboard-layout wm)))
    (if keyboard
        (let ((next (or (second (member (keyboard-layout-index keyboard) layouts))
                        (first layouts))))
          (setf (wm-keyboard-layout-notification wm) next)
          (dolist (keyboard (wm-keyboards wm))
            (river-xkb-keyboard-v1.set-layout-by-index (keyboard-proxy keyboard) next)))
        (notify "No keyboard layout available"))))
