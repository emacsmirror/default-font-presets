;;; default-font-presets.el --- Support selecting fonts from a list of presets -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-2.0-or-later
;; Copyright (C) 2020  Campbell Barton

;; Author: Campbell Barton <ideasman42@gmail.com>

;; URL: https://codeberg.org/ideasman42/emacs-default-font-presets
;; Version: 0.1
;; Package-Requires: ((emacs "26.1"))

;;; Commentary:

;; This package provides a convenient method of selecting default fonts.
;;
;; To bind keys to next/previous font.
;;

;;; Usage:

;; Example:
;;
;;   (when (display-graphic-p)
;;     (define-key global-map (kbd "<M-prior>") 'default-font-presets-forward)
;;     (define-key global-map (kbd "<M-next>") 'default-font-presets-backward))

;;; Code:


;; ---------------------------------------------------------------------------
;; Compatibility

(eval-when-compile
  (when (version< emacs-version "31.1")
    (defmacro incf (place &optional delta)
      "Increment PLACE by DELTA or 1."
      (declare (debug (gv-place &optional form)))
      (gv-letplace (getter setter) place
        (funcall setter `(+ ,getter ,(or delta 1)))))
    (defmacro decf (place &optional delta)
      "Decrement PLACE by DELTA or 1."
      (declare (debug (gv-place &optional form)))
      (gv-letplace (getter setter) place
        (funcall setter `(- ,getter ,(or delta 1)))))))


;; ---------------------------------------------------------------------------
;; Custom Variables

(defgroup default-font-presets nil
  "Convenience functions for scaling and cycling the default font."
  :group 'faces)

(defcustom default-font-presets-list nil
  "List font presets you wish to use."
  :type '(repeat string))

(defcustom default-font-presets-shared-state nil
  "Presets share state (currently only scale).

Otherwise each preset remembers the last scale set."
  :type 'boolean)

(defcustom default-font-presets-reset-scale-on-switch t
  "Reset the font scale when setting a new preset."
  :type 'boolean)

(defcustom default-font-presets-scale-fit-margin 1
  "Offset for `fill-column' indicator when fitting."
  :type 'integer)

(defcustom default-font-presets-scale-fit-reset-hscroll t
  "When resetting the scale, also reset the horizontal scroll."
  :type 'boolean)


;; ---------------------------------------------------------------------------
;; Internal Variables

;; The index of the font in `default-font-presets-list',
;; initialized on first use.
(defvar default-font-presets--index nil)
(defvar default-font-presets--scale-delta 0)
;; A hash: string -> delta (when non-nil).
(defvar default-font-presets--scale-per-preset nil)

;; List of interactive commands.
(defconst default-font-presets--commands
  (list
   'default-font-presets-step
   'default-font-presets-forward
   'default-font-presets-backward
   'default-font-presets-choose
   'default-font-presets-scale-increase
   'default-font-presets-scale-decrease
   'default-font-presets-scale-reset
   'default-font-presets-scale-fit))


;; ---------------------------------------------------------------------------
;; Internal Functions/Macros

(defsubst default-font-presets--current-font-get ()
  "Return the current default font."
  (font-get (face-attribute 'default :font) :name))

(defsubst default-font-presets--current-font-set (current-font)
  "Set the CURRENT-FONT font."
  (set-face-attribute 'default nil :font current-font))

(defun default-font-presets--current-preset ()
  "Return the name of the font for the current index."
  (declare (important-return-value t))
  (or (and default-font-presets--index (nth default-font-presets--index default-font-presets-list))
      ;; This should never happen, see `default-font-presets--ensure-once'.
      (error "No current font preset")))

(defun default-font-presets--per-preset-state-store ()
  "Store the state of the current preset."
  (declare (important-return-value nil))
  (when default-font-presets--index
    (let ((current-font (default-font-presets--current-preset)))
      (cond
       ((zerop default-font-presets--scale-delta)
        (when default-font-presets--scale-per-preset
          (remhash current-font default-font-presets--scale-per-preset)))
       (t
        (unless default-font-presets--scale-per-preset
          (setq default-font-presets--scale-per-preset
                (make-hash-table :test #'equal :weakness 'key)))

        (puthash
         current-font
         default-font-presets--scale-delta
         default-font-presets--scale-per-preset))))))

(defun default-font-presets--per-preset-state-restore (current-font)
  "Restore the scale for CURRENT-FONT."
  (declare (important-return-value nil))
  (when default-font-presets--scale-per-preset
    (let ((scale-delta (gethash current-font default-font-presets--scale-per-preset)))
      (when scale-delta
        (setq default-font-presets--scale-delta scale-delta)))))

(defun default-font-presets--message (fmt &rest args)
  "Format a message from FMT & ARGS (without logging)."
  (declare (important-return-value nil))
  (let ((message-log-max nil))
    (apply #'message (concat "default-font: " fmt) args)))

(defun default-font-presets--split (font-name)
  "Simply split FONT-NAME that might be used for XFT properties.
For example: \"A:B\" is converted to (\"A\" \":B\")."
  (declare (important-return-value t))
  (let ((sep (string-match-p ":" font-name)))
    (cond
     (sep
      (cons (substring font-name 0 sep) (substring font-name sep)))
     (t
      (cons font-name "")))))


(defun default-font-presets--split-and-extract-size (font-name)
  "Return (BASE-NAME SIZE TAIL) from FONT-NAME.
BASE-NAME is the part before the size, SIZE is a number or nil,
and TAIL is any trailing part after the size."
  (pcase-let ((`(,head . ,tail) (default-font-presets--split font-name)))
    (let ((beg (string-match-p "\\([[:blank:]]\\|-\\)[0-9]+[0-9.]*\\'" head)))
      (cond
       (beg
        (incf beg)
        (let ((size-str (substring head beg)))
          (list
           (substring head 0 beg)
           ;; Error checked, while it's unlikely this will fail.
           ;; Any errors here will seem like a bug, so show a message instead.
           (condition-case err
               (string-to-number size-str)
             (error
              (message "Unable to convert %S to a number: %s" size-str (error-message-string err))
              nil))
           tail)))
       (t
        ;; No size found.
        (list head nil tail))))))

(defun default-font-presets--scale-by-delta (font-name scale-delta)
  "Return FONT-NAME scaled by SCALE-DELTA, if it has a numeric size."
  (declare (important-return-value t))
  (pcase-let ((`(,font-base ,size-prev ,font-tail)
               (default-font-presets--split-and-extract-size font-name)))
    (cond
     (size-prev
      (let* ((size-prev-int
              (cond
               ((floatp size-prev)
                (cond
                 ((< 0 scale-delta)
                  (ceiling size-prev))
                 (t
                  (floor size-prev))))
               (t
                size-prev)))
             (size-next-int (max 1 (+ scale-delta size-prev-int))))
        (concat font-base (number-to-string size-next-int) font-tail)))
     (t
      ;; No size to scale.
      font-name))))

(defun default-font-presets--font-update (current-font)
  "Update the font to CURRENT-FONT."
  (declare (important-return-value t))
  ;; Scale the font if needed.
  (unless (zerop default-font-presets--scale-delta)
    (setq current-font
          (default-font-presets--scale-by-delta current-font default-font-presets--scale-delta)))

  (cond
   ((condition-case _err
        (progn
          (default-font-presets--current-font-set current-font)
          t)
      (error
       nil))

    ;; Update the default font for new windows.
    (let ((cell (assoc 'font default-frame-alist #'eq)))
      (when cell
        (setcdr cell current-font)))

    ;; Return the font used, in-case we want to print it.
    current-font)

   (t
    ;; Failure, the font failed to load.
    nil)))

(defun default-font-presets--index-update ()
  "Set the current font based on the current index and scale delta."
  (declare (important-return-value t))
  (let ((current-font (default-font-presets--current-preset)))
    (default-font-presets--font-update current-font)))

(defun default-font-presets--index-update-on-switch ()
  "Set the current font based on the current index and scale delta."
  (declare (important-return-value t))
  (let ((current-font (default-font-presets--current-preset)))
    (unless default-font-presets-shared-state
      (default-font-presets--per-preset-state-restore current-font))
    (default-font-presets--font-update current-font)))

(defun default-font-presets--message-font (current-font)
  "Show CURRENT-FONT in a message, nil when the font failed to load."
  (declare (important-return-value nil))
  (cond
   (current-font
    (default-font-presets--message "%s" current-font))
   (t
    (default-font-presets--message "unable to load font %S"
                                   (default-font-presets--current-preset)))))

(defun default-font-presets--index-ensure (font-name font-name-no-attrs)
  "Add FONT-NAME to the list if not present, returning its index.

Argument FONT-NAME-NO-ATTRS is simply to avoid re-calculating the value."
  (declare (important-return-value t))
  (catch 'result
    (let ((index 0))
      (dolist (font-name-iter default-font-presets-list)
        (when (string-equal font-name-no-attrs (car (default-font-presets--split font-name-iter)))
          (throw 'result index))
        (incf index)))
    (push font-name default-font-presets-list)
    ;; First in the list (don't bother adding in ordered).
    (throw 'result 0)))

;; Use custom font from environment when available.
(defun default-font-presets--init ()
  "Initialize `default-font-presets--index'.

This adds to `default-font-presets-list' or replacing one of its values
when the default font is already in the list.

Replacement is done so any fine tuning to the default font is kept,
so attributes are kept (for example)."
  (declare (important-return-value nil))
  (let ((font-index-test nil))
    (let ((current-font (default-font-presets--current-font-get)))
      (unless (string-equal current-font "")
        (let ((current-font-no-attrs (car (default-font-presets--split current-font))))
          (setq font-index-test
                (default-font-presets--index-ensure current-font current-font-no-attrs)))))
    (cond
     (font-index-test
      (setq default-font-presets--index font-index-test))
     ((null default-font-presets-list)
      (user-error "No font presets, set `default-font-presets-list'"))
     (t
      ;; Fall-back to first font (unlikely we can't find our own font).
      (setq default-font-presets--index 0)
      ;; Normally this value should be used, ignore on initialization.
      (ignore (default-font-presets--index-update))))))

(defun default-font-presets--ensure-once ()
  "Ensure fonts can be changed and that there is a current preset.
Raise a user-error if this isn't possible."
  (declare (important-return-value nil))
  (unless (display-graphic-p)
    (user-error "Cannot change fonts on a non-graphical frame"))
  ;; The list may have been changed since the index was set.
  (unless (and default-font-presets--index
               (nth default-font-presets--index default-font-presets-list))
    (default-font-presets--init)))

(defun default-font-presets--switch-pre ()
  "Run before switching away from the current font."
  (declare (important-return-value nil))
  (unless default-font-presets-shared-state
    (default-font-presets--per-preset-state-store))
  (when default-font-presets-reset-scale-on-switch
    (setq default-font-presets--scale-delta 0)))

(defun default-font-presets--scale-fit-impl (win)
  "Fit the `fill-column' to the window width for WIN.
Return non-nil when the scale changed."
  (declare (important-return-value nil))
  (default-font-presets--ensure-once)
  (let ((target-width (+ fill-column default-font-presets-scale-fit-margin))
        (win-width (window-max-chars-per-line win))
        ;; Only needed for scaling up.
        (scale-delta-prev default-font-presets--scale-delta)
        ;; Only needed to detect change.
        (scale-delta-init default-font-presets--scale-delta)
        ;; Compare with the previous final font
        ;; (prevent any clamping from causing an infinite loop).
        (font-prev nil)
        (font-curr t)

        ;; Important *not* to adjust the frame while calculating a new font size.
        ;; Needed when the window is floating, but harmless none the less.
        ;; TODO: perform a refresh on all frames if `window-resize-pixel-wise' isn't supported.
        (frame-inhibit-implied-resize t)

        ;; Don't redraw while resizing.
        (inhibit-redisplay t))
    (cond
     ((> target-width win-width)
      (while (and (>= target-width win-width) (null (eq font-curr font-prev)))
        (decf default-font-presets--scale-delta)
        (setq font-prev font-curr)
        (setq font-curr (default-font-presets--index-update))
        (setq win-width (window-max-chars-per-line win)))
      ;; Scaling down is quiet unless it failed.
      (unless font-curr
        (default-font-presets--message-font nil)))
     ((< target-width win-width)
      (while (and (< target-width win-width) (null (eq font-curr font-prev)))
        (setq scale-delta-prev default-font-presets--scale-delta)
        (incf default-font-presets--scale-delta)
        (setq font-prev font-curr)
        (setq font-curr (default-font-presets--index-update))
        (setq win-width (window-max-chars-per-line win)))
      (setq default-font-presets--scale-delta scale-delta-prev)
      (default-font-presets--message-font (default-font-presets--index-update))))

    ;; Avoids annoying situation where being zoomed in too far may have scrolled right,
    ;; where resetting the view removes the need for scrolling
    ;; but the horizontal scroll remains.
    ;; When horizontal scrolling, ensure the cursor remains in the view.
    ;; It's odd this isn't built in functionality.
    (when default-font-presets-scale-fit-reset-hscroll
      (let* ((column (current-column))
             (win-width (window-max-chars-per-line win))
             (hscroll-next (max 0 (- (+ column hscroll-margin) win-width))))
        (unless (eq hscroll-next (window-hscroll win))
          (set-window-hscroll win hscroll-next))))

    ;; Return t when the scale changed.
    (null (eq scale-delta-init default-font-presets--scale-delta))))

;; ---------------------------------------------------------------------------
;; Public Functions

;;;###autoload
(defun default-font-presets-step (arg)
  "Cycle the font in `default-font-presets-list'.

ARG is added to the current index, a negative number cycles backwards.
When nil, 1 is used."
  (declare (important-return-value t))
  (interactive "p")
  (default-font-presets--ensure-once)
  (default-font-presets--switch-pre)

  ;; In case this is called directly.
  (setq arg (or arg 1))

  ;; Set the next/previous font index.
  ;; Note that this is done in a loop so we can skip fonts that aren't found.
  (let ((list-len (length default-font-presets-list))
        (skip-len 0)
        (current-font nil)
        ;; Signed `arg' as -1/+1.
        (arg-one
         (cond
          ((< arg 0)
           -1)
          (t
           1))))

    ;; Iterate over each so gaps in the font list are handled properly.
    ;; Wrap `arg' in case it exceeds the number of fonts.
    (dotimes (_ (mod (abs arg) list-len))
      (setq current-font nil)
      ;; Use a while loop in case there are fonts missing.
      ;; The limit is per step, so missing fonts don't prevent further steps.
      (let ((skip-step 0))
        (while (and (null current-font) (< skip-step list-len))
          (setq default-font-presets--index (mod (+ default-font-presets--index arg-one) list-len))
          (unless (setq current-font (default-font-presets--index-update-on-switch))
            (incf skip-step)))
        (incf skip-len skip-step)))

    (cond
     ;; No change, there may only be one font.
     ((zerop (mod arg list-len))
      (default-font-presets--message-font (default-font-presets--index-update-on-switch)))
     ((null current-font)
      (default-font-presets--message
       "warning, none of the %d font presets could be found!" list-len))
     ((null (zerop skip-len))
      (default-font-presets--message "%s, skipped %d" current-font skip-len))
     (t
      (default-font-presets--message "%s" current-font)))))

;;;###autoload
(defun default-font-presets-forward (arg)
  "Set the next font in the list ARG times."
  (declare (important-return-value nil))
  (interactive "p")
  (default-font-presets-step arg))

;;;###autoload
(defun default-font-presets-backward (arg)
  "Set the previous font in the list ARG times."
  (declare (important-return-value nil))
  (interactive "p")
  (default-font-presets-step (- arg)))

;;;###autoload
(defun default-font-presets-choose ()
  "Select a font preset from the preset list."
  (declare (important-return-value nil))
  (interactive)

  (default-font-presets--ensure-once)
  (let ((prompt "Select font: ")
        (default-index default-font-presets--index)
        (content (list))
        (font-set-index-fn
         (lambda (index)
           (default-font-presets--switch-pre)
           (setq default-font-presets--index index)
           (unless (condition-case _err
                       (default-font-presets--index-update-on-switch)
                     (error
                      nil))
             (default-font-presets--message-font nil)))))

    (let ((index 0))
      (dolist (font-name default-font-presets-list)
        (push (cons font-name index) content)
        (incf index))
      (setq content (nreverse content)))

    (cond
     ;; Ivy (optional).
     ((fboundp 'ivy-read)
      (ivy-read
       prompt content
       :preselect
       (cond
        ((= default-index -1)
         nil)
        (t
         default-index))
       :require-match t
       :action
       (lambda (result)
         (pcase-let ((`(,_text . ,index) result))
           (funcall font-set-index-fn index)))
       :caller #'default-font-presets-choose))
     ;; Fallback to completing read.
     (t
      (let* ((default (default-font-presets--current-preset))
             (choice (completing-read prompt content nil t nil nil default)))
        (pcase-let ((`(,_text . ,index) (assoc choice content)))
          (funcall font-set-index-fn index)))))))

;;;###autoload
(defun default-font-presets-scale-increase (arg)
  "Increase the font size ARG times."
  (declare (important-return-value nil))
  (interactive "p")
  (default-font-presets--ensure-once)
  (incf default-font-presets--scale-delta arg)
  (let ((current-font (default-font-presets--index-update)))
    (default-font-presets--message "%s" current-font)))

;;;###autoload
(defun default-font-presets-scale-decrease (arg)
  "Decrease the font size ARG times."
  (declare (important-return-value nil))
  (interactive "p")
  (default-font-presets--ensure-once)
  (decf default-font-presets--scale-delta arg)
  (let ((current-font (default-font-presets--index-update)))
    (default-font-presets--message "%s" current-font)))

;;;###autoload
(defun default-font-presets-scale-reset ()
  "Reset the font size."
  (declare (important-return-value nil))
  (interactive)
  (default-font-presets--ensure-once)
  (setq default-font-presets--scale-delta 0)
  (let ((current-font (default-font-presets--index-update)))
    (default-font-presets--message "%s" current-font)))

;;;###autoload
(defun default-font-presets-scale-fit ()
  "Fit the `fill-column' to the window width.
Return non-nil when the scale changed."
  (declare (important-return-value nil))
  (interactive)
  (let ((win (selected-window)))
    (cond
     (win
      (default-font-presets--scale-fit-impl win))
     (t
      (message "No active window")
      nil))))

;; Evil Mode (setup if in use).
;;
;; Don't let these commands repeat as they are for the UI, not editor.
;;
;; Notes:
;; - Package lint complains about using this command,
;;   however it's needed to avoid issues with `evil-mode'.
(declare-function evil-declare-not-repeat "ext:evil-common")
(with-eval-after-load 'evil
  (mapc #'evil-declare-not-repeat default-font-presets--commands))

(provide 'default-font-presets)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; End:
;;; default-font-presets.el ends here
