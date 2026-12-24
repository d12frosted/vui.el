;;; vui-rerender-test.el --- Re-render invariant characterization -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.

;;; Commentary:

;; Characterization tests that pin the behavior the current full
;; erase+rebuild renderer guarantees ACROSS a re-render, with exact
;; assertions (buffer-string, point, markers, faces, keymaps).
;;
;; These are the safety net for incremental rendering (issue #82): the
;; incremental renderer must keep every invariant here green, or, where
;; it deliberately changes one (noted inline), the change must be a
;; conscious test update rather than a silent regression.

;;; Code:

(require 'buttercup)
(require 'vui)
(require 'vui-test-helpers)
(require 'cl-lib)

(defun vui-rr--faces-at (pos)
  "Return the `face' text property at POS as a list."
  (let ((f (get-text-property pos 'face)))
    (if (listp f) f (list f))))

(defun vui-rr--child-by-id (root type id)
  "Return the TYPE instance under ROOT whose :id prop equals ID."
  (cl-find id (vui-get-component-instances type root)
           :key (lambda (i) (plist-get (vui-instance-props i) :id))
           :test #'equal))

(defun vui-rr--tag-at (pos)
  "Return the label of the vui element at POS, or nil when there is none."
  (when-let* ((elt (vui--elt-at pos)))
    (vui--elt-get elt :vui-tag)))

(defun vui-rr--button-pos (label)
  "Return the start of the button labelled LABEL in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward (format "[%s]" label))
    (match-beginning 0)))

(defmacro vui-rr--with-side-window (window buffer &rest body)
  "Run BODY in BUFFER while it is shown in the non-selected WINDOW.
The selected window shows another buffer, the way a vui root sits in a
side window while the cursor is in the main one.  BODY runs with BUFFER
current and WINDOW bound to the window showing it."
  (declare (indent 2))
  (let ((main (make-symbol "main")))
    `(save-window-excursion
       (let* ((,main (selected-window))
              (,window (split-window ,main)))
         (set-window-buffer ,main (get-buffer-create "*scratch*"))
         (set-window-buffer ,window (get-buffer ,buffer))
         (with-current-buffer ,buffer
           ,@body)))))

(vui-defcomponent vui-rr-lines (rows newline)
  "ROWS lines of text, with a final newline after them when NEWLINE."
  :state ((n 0))
  :render (vui-fragment
           (apply #'vui-vstack
                  (mapcar (lambda (i) (vui-text (format "line %d-%d" i n)))
                          (number-sequence 1 rows)))
           (when newline (vui-newline))))

(vui-defcomponent vui-rr-rows ()
  "A column of buttons whose rows come and go.
EXPANDED adds two rows above `a' (the `head' button toggles it); SHOW
keeps the `target' row."
  :state ((expanded nil) (show t))
  :render (apply #'vui-vstack
                 (append
                  (list (vui-button "head"
                          :on-click (lambda ()
                                      (vui-set-state :expanded (not expanded)))))
                  (when expanded (list (vui-button "x1") (vui-button "x2")))
                  (list (vui-button "a") (vui-button "b"))
                  (when show (list (vui-button "target")))
                  (list (vui-button "tail")))))

(vui-defcomponent vui-rr-chat (stream label)
  "A live STREAM with a status line showing LABEL below it."
  :render (vui-vstack (vui-stream stream)
                      (vui-text (format "status: %s" label))))

(vui-defcomponent vui-rr-chat-head (stream label)
  "Like `vui-rr-chat', with a header above the STREAM.
The stream is not the first child, so a render cannot patch around it
and rewrites its text every time."
  :render (vui-vstack (vui-text "header")
                      (vui-stream stream)
                      (vui-text (format "status: %s" label))))

(defun vui-rr--message (n)
  "Return message N: a line of text followed by a [copy] button."
  (vui-fragment (vui-text (format "message %d " n))
                (vui-button "copy")))

(defun vui-rr--append-messages (stream count &optional from)
  "Append COUNT messages to STREAM, numbered from FROM (default 0)."
  (dotimes (i count)
    (vui-stream-append stream (vui-rr--message (+ i (or from 0))))))

(defun vui-rr--mount-chat (buffer count &optional type)
  "Mount `vui-rr-chat' in BUFFER with COUNT messages in its stream.
Each message is a line of text followed by a [copy] button.  Returns
\(INSTANCE . STREAM).  The stream is live by then, so the next render
patches around it.  TYPE is another component to mount around the
stream: `vui-rr-chat-head', whose render rewrites the stream."
  (let* ((stream (vui-make-stream))
         (inst (vui-mount (vui-component (or type 'vui-rr-chat)
                                         :stream stream :label "a")
                          buffer)))
    (vui-rr--append-messages stream count)
    (vui-update inst (list :stream stream :label "b"))
    (cons inst stream)))

(defun vui-rr--copy-pos (n)
  "Return the start of the [copy] button of message N."
  (save-excursion
    (goto-char (point-min))
    (search-forward (format "message %d " n))
    (point)))

;;; Faces and keymaps survive a re-render

(describe "re-render preserves faces"
  (it "keeps a vui-region face on an unchanged sibling after a re-render"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-region-face ()
        :state ((n 0))
        :render (vui-region :face 'shadow
                  (vui-text (format "a%d" n))
                  (vui-text "b" :face 'bold)))
      (let ((inst (vui-mount (vui-component 'rr-region-face) "*rr-rf*")))
        (unwind-protect
            (with-current-buffer "*rr-rf*"
              (let ((vui--current-instance inst)) (vui-set-state :n 1))
              (expect (buffer-string) :to-equal "a1b")
              (expect (vui-rr--faces-at 1) :to-contain 'shadow)
              ;; bold child keeps its own face layered above the region face
              (let ((f (vui-rr--faces-at 3)))
                (expect f :to-contain 'bold)
                (expect f :to-contain 'shadow)
                (expect (< (cl-position 'bold f) (cl-position 'shadow f))
                        :to-be-truthy)))
          (kill-buffer "*rr-rf*")))))

  (it "keeps a vstack :face covering indentation after a re-render"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-vstack-face ()
        :state ((n 0))
        :render (vui-vstack :face 'shadow :indent 2
                  (vui-text (format "x%d" n))))
      (let ((inst (vui-mount (vui-component 'rr-vstack-face) "*rr-vf*")))
        (unwind-protect
            (with-current-buffer "*rr-vf*"
              (let ((vui--current-instance inst)) (vui-set-state :n 1))
              (expect (buffer-string) :to-equal "  x1")
              ;; indentation (col 1) and content both carry the face
              (expect (vui-rr--faces-at 1) :to-contain 'shadow)
              (expect (vui-rr--faces-at 3) :to-contain 'shadow))
          (kill-buffer "*rr-vf*")))))

  (it "does not duplicate the region face across repeated re-renders"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-face-dup ()
        :state ((n 0))
        :render (vui-region :face 'shadow (vui-text (format "a%d" n))))
      (let ((inst (vui-mount (vui-component 'rr-face-dup) "*rr-fd*")))
        (unwind-protect
            (with-current-buffer "*rr-fd*"
              (dotimes (i 3)
                (let ((vui--current-instance inst)) (vui-set-state :n i)))
              ;; exactly one shadow, not a stack of them
              (expect (vui-rr--faces-at 1) :to-equal '(shadow)))
          (kill-buffer "*rr-fd*"))))))

(describe "re-render preserves keymaps"
  (it "keeps a region keymap on text after a re-render"
    (let ((vui-render-delay nil)
          (km (make-sparse-keymap)))
      (define-key km (kbd "x") #'ignore)
      (vui-defcomponent rr-km ()
        :state ((n 0))
        :render (vui-region :keymap km (vui-text (format "a%d" n))))
      (let ((inst (vui-mount (vui-component 'rr-km) "*rr-km*")))
        (unwind-protect
            (with-current-buffer "*rr-km*"
              (let ((vui--current-instance inst)) (vui-set-state :n 1))
              (let ((map (get-text-property 1 'keymap)))
                (expect (lookup-key map (kbd "x")) :to-be 'ignore)))
          (kill-buffer "*rr-km*"))))))

;;; Overlays

(describe "re-render and overlays"
  (it "keeps a foreign overlay alive across a re-render"
    ;; vui--remove-widget-overlays only deletes widget/placeholder
    ;; overlays; other packages' overlays must survive (their bounds may
    ;; shift under the current erase+rebuild - only liveness/props are
    ;; pinned here, since that is the invariant both renderers must keep).
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-ov ()
        :state ((n 0))
        :render (vui-text (format "hello %d" n)))
      (let ((inst (vui-mount (vui-component 'rr-ov) "*rr-ov*")))
        (unwind-protect
            (with-current-buffer "*rr-ov*"
              (let ((ov (make-overlay 1 3)))
                (overlay-put ov 'vui-rr-mark t)
                (let ((vui--current-instance inst)) (vui-set-state :n 1))
                (expect (overlay-buffer ov) :to-be (get-buffer "*rr-ov*"))
                (expect (overlay-get ov 'vui-rr-mark) :to-be t)))
          (kill-buffer "*rr-ov*")))))

  (it "does not accumulate placeholder overlays across re-renders"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-ph ()
        :state ((n 0))
        :render (vui-fragment
                 (vui-field :size 8 :placeholder "name")
                 (vui-text (format " %d" n))))
      (let ((inst (vui-mount (vui-component 'rr-ph) "*rr-ph*")))
        (unwind-protect
            (with-current-buffer "*rr-ph*"
              (dotimes (i 3)
                (let ((vui--current-instance inst)) (vui-set-state :n i)))
              (expect (length (seq-filter
                               (lambda (o) (overlay-get o 'vui-placeholder))
                               (overlays-in (point-min) (point-max))))
                      :to-equal 1))
          (kill-buffer "*rr-ph*"))))))

;;; Editable field contents across a re-render

(describe "field contents across a re-render"
  (it "loses uncontrolled typed text on re-render (CURRENT behavior)"
    ;; The field is re-created from its :value prop on every rebuild, so
    ;; text typed but not flowed back into state is lost. Incremental
    ;; rendering is expected to PRESERVE it (leave the field untouched);
    ;; update this test consciously when that lands.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-ucf ()
        :state ((bump 0))
        :render (vui-fragment
                 (vui-field :key 'f :value "abc" :size 10)
                 (vui-text (format " %d" bump))))
      (let ((inst (vui-mount (vui-component 'rr-ucf) "*rr-ucf*")))
        (unwind-protect
            (with-current-buffer "*rr-ucf*"
              (widget-value-set (car widget-field-list) "xyz")
              (let ((vui--current-instance inst)) (vui-set-state :bump 1))
              (expect (vui-field-value 'f) :to-equal "abc"))
          (kill-buffer "*rr-ucf*")))))

  (it "controlled field reflects its state-driven value after re-render"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cf ()
        :state ((text "abc"))
        :render (vui-field :key 'f :value text :size 10))
      (let ((inst (vui-mount (vui-component 'rr-cf) "*rr-cf*")))
        (unwind-protect
            (with-current-buffer "*rr-cf*"
              (expect (vui-field-value 'f) :to-equal "abc")
              (let ((vui--current-instance inst)) (vui-set-state :text "xyz"))
              (expect (vui-field-value 'f) :to-equal "xyz"))
          (kill-buffer "*rr-cf*"))))))

;;; Keyed reconciliation across a re-render

(describe "keyed reconciliation across a re-render"
  (it "reorders without unmounting and preserves child state"
    (let ((vui-render-delay nil)
          (vui-rr-unmounts 0))
      (vui-defcomponent rr-kc (id)
        :state ((clicks 0))
        :on-unmount (setq vui-rr-unmounts (1+ vui-rr-unmounts))
        :render (vui-text (format "[%s:%d]" id clicks)))
      (vui-defcomponent rr-klist (order)
        :render (apply #'vui-vstack
                       (mapcar (lambda (id) (vui-component 'rr-kc :key id :id id))
                               order)))
      (let ((inst (vui-mount (vui-component 'rr-klist :order '("a" "b" "c"))
                             "*rr-kl*")))
        (unwind-protect
            (with-current-buffer "*rr-kl*"
              ;; Set state on a NON-fixed element (a moves under reversal)
              ;; so the assertion discriminates keyed from positional reuse.
              (let ((a (vui-rr--child-by-id inst 'rr-kc "a")))
                (let ((vui--current-instance a)) (vui-set-state :clicks 5)))
              (expect (buffer-string) :to-equal "[a:5]\n[b:0]\n[c:0]")
              (setq vui-rr-unmounts 0)
              (vui-update-props inst '(:order ("c" "b" "a")))
              ;; keyed: a keeps :5 and moves to the end. positional reuse
              ;; would instead leave :5 on the first slot ("[c:5]...").
              (expect (buffer-string) :to-equal "[c:0]\n[b:0]\n[a:5]")
              (expect vui-rr-unmounts :to-equal 0))
          (kill-buffer "*rr-kl*")))))

  (it "inserts a key in the middle, keeping neighbors' state"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-kc2 (id)
        :state ((clicks 0))
        :render (vui-text (format "[%s:%d]" id clicks)))
      (vui-defcomponent rr-klist2 (order)
        :render (apply #'vui-vstack
                       (mapcar (lambda (id) (vui-component 'rr-kc2 :key id :id id))
                               order)))
      (let ((inst (vui-mount (vui-component 'rr-klist2 :order '("a" "b"))
                             "*rr-kl2*")))
        (unwind-protect
            (with-current-buffer "*rr-kl2*"
              (let ((a (vui-rr--child-by-id inst 'rr-kc2 "a")))
                (let ((vui--current-instance a)) (vui-set-state :clicks 7)))
              ;; set state on the neighbor AFTER the insertion point too, so
              ;; the assertion discriminates keyed from positional reuse.
              (let ((b (vui-rr--child-by-id inst 'rr-kc2 "b")))
                (let ((vui--current-instance b)) (vui-set-state :clicks 9)))
              (vui-update-props inst '(:order ("a" "x" "b")))
              ;; keyed: b keeps :9 in its shifted slot. positional reuse
              ;; would put :9 on the inserted x ("[a:7]\n[x:9]\n[b:0]").
              (expect (buffer-string) :to-equal "[a:7]\n[x:0]\n[b:9]"))
          (kill-buffer "*rr-kl2*")))))

  (it "deletes a middle key, unmounting only that child"
    (let ((vui-render-delay nil)
          (vui-rr-unmounts2 nil))
      (vui-defcomponent rr-kc3 (id)
        :on-unmount (push id vui-rr-unmounts2)
        :render (vui-text (format "[%s]" id)))
      (vui-defcomponent rr-klist3 (order)
        :render (apply #'vui-vstack
                       (mapcar (lambda (id) (vui-component 'rr-kc3 :key id :id id))
                               order)))
      (let ((inst (vui-mount (vui-component 'rr-klist3 :order '("a" "b" "c"))
                             "*rr-kl3*")))
        (unwind-protect
            (with-current-buffer "*rr-kl3*"
              (vui-update-props inst '(:order ("a" "c")))
              (expect (buffer-string) :to-equal "[a]\n[c]")
              (expect vui-rr-unmounts2 :to-equal '("b")))
          (kill-buffer "*rr-kl3*"))))))

;;; Spacing and indentation across a re-render

(describe "spacing and indentation across a re-render"
  (it "toggles a nil child on and off keeping spacing exact"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-nil ()
        :state ((show nil))
        :render (vui-vstack :spacing 1
                  (vui-text "top")
                  (when show (vui-text "mid"))
                  (vui-text "bot")))
      (let ((inst (vui-mount (vui-component 'rr-nil) "*rr-nil*")))
        (unwind-protect
            (with-current-buffer "*rr-nil*"
              (expect (buffer-string) :to-equal "top\n\nbot")
              (let ((vui--current-instance inst)) (vui-set-state :show t))
              (expect (buffer-string) :to-equal "top\n\nmid\n\nbot")
              (let ((vui--current-instance inst)) (vui-set-state :show nil))
              (expect (buffer-string) :to-equal "top\n\nbot"))
          (kill-buffer "*rr-nil*")))))

  (it "keeps nested-vstack indent correct when line count changes"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-indent ()
        :state ((n 1))
        :render (vui-vstack :indent 2
                  (vui-vstack :indent 2
                    (vui-list (number-sequence 1 n)
                              (lambda (i) (vui-text (format "x%d" i)))
                              #'identity))))
      (let ((inst (vui-mount (vui-component 'rr-indent) "*rr-ind*")))
        (unwind-protect
            (with-current-buffer "*rr-ind*"
              (expect (buffer-string) :to-equal "    x1")
              (let ((vui--current-instance inst)) (vui-set-state :n 3))
              (expect (buffer-string) :to-equal "    x1\n    x2\n    x3"))
          (kill-buffer "*rr-ind*"))))))

;;; Inline regions across a re-render

(describe "inline regions across a re-render"
  (it "shifts a lower instance's markers when an upper instance grows"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-inl (wide)
        :render (vui-text (if wide "[wiiiide]" "[x]")))
      (with-temp-buffer
        (insert "HEAD\nMID\nTAIL\n")
        (let* ((lower (vui-mount-inline (vui-component 'rr-inl :wide nil)
                                        (point-max)))
               (upper (vui-mount-inline (vui-component 'rr-inl :wide nil) 1))
               (before (marker-position (vui-instance-region-start lower))))
          ;; grow upper from "[x]" (3) to "[wiiiide]" (9): +6
          (vui-update upper '(:wide t))
          (let ((after (marker-position (vui-instance-region-start lower))))
            (expect (- after before) :to-equal 6))
          ;; lower still resolvable at its (shifted) region
          (expect (vui-inline-instance-at
                   (marker-position (vui-instance-region-start lower)))
                  :to-be lower))))))

;;; Async / coalesced updates

(describe "coalesced updates"
  (it "renders once for several set-states in one delay window"
    (let ((vui-render-delay 0.02)
          (vui-rr-renders 0))
      (vui-defcomponent rr-coalesce ()
        :state ((n 0))
        :render (progn (setq vui-rr-renders (1+ vui-rr-renders))
                       (vui-text (format "%d" n))))
      (let ((inst (vui-mount (vui-component 'rr-coalesce) "*rr-co*")))
        (unwind-protect
            (progn
              (setq vui-rr-renders 0)
              (with-current-buffer "*rr-co*"
                (let ((vui--current-instance inst))
                  (vui-set-state :n 1)
                  (vui-set-state :n 2)
                  (vui-set-state :n 3)))
              (vui-test--wait-for-timers 0.1)
              (expect vui-rr-renders :to-equal 1)
              (expect (with-current-buffer "*rr-co*" (buffer-string))
                      :to-equal "3"))
          (kill-buffer "*rr-co*")))))

  (it "keeps the pending render when state changes again"
    (let ((vui-render-delay 0.02))
      (vui-defcomponent rr-keep-timer ()
        :state ((n 0))
        :render (vui-text (format "%d" n)))
      (let ((inst (vui-mount (vui-component 'rr-keep-timer) "*rr-keep*")))
        (unwind-protect
            (with-current-buffer "*rr-keep*"
              (let ((vui--current-instance inst))
                (vui-set-state :n 1)
                (let ((timer (vui-instance-render-timer inst)))
                  (expect timer :to-be-truthy)
                  (vui-set-state :n 2)
                  (expect (eq (vui-instance-render-timer inst) timer) :to-be-truthy)
                  (vui-test--wait-for-render inst)
                  (expect (buffer-string) :to-equal "2"))))
          (kill-buffer "*rr-keep*")))))

  (it "schedules a new render when the pending timer was cancelled"
    (let ((vui-render-delay 0.02))
      (vui-defcomponent rr-cancelled-timer ()
        :state ((n 0))
        :render (vui-text (format "%d" n)))
      (let ((inst (vui-mount (vui-component 'rr-cancelled-timer) "*rr-cancel*")))
        (unwind-protect
            (with-current-buffer "*rr-cancel*"
              (let ((vui--current-instance inst))
                (vui-set-state :n 1)
                (cancel-timer (vui-instance-render-timer inst))
                (vui-set-state :n 2)
                (vui-test--wait-for-render inst)
                (expect (buffer-string) :to-equal "2")))
          (kill-buffer "*rr-cancel*")))))

  (it "renders while state changes more often than the delay"
    ;; Each change came before the delay ran out, so a delay that
    ;; started again on every change never rendered
    (let ((vui-render-delay 0.05)
          (vui-rr-renders 0))
      (vui-defcomponent rr-steady ()
        :state ((n 0))
        :render (progn (setq vui-rr-renders (1+ vui-rr-renders))
                       (vui-text (format "%d" n))))
      (let ((inst (vui-mount (vui-component 'rr-steady) "*rr-steady*")))
        (unwind-protect
            (with-current-buffer "*rr-steady*"
              (setq vui-rr-renders 0)
              (let ((vui--current-instance inst))
                (dotimes (i 20)
                  (vui-set-state :n (1+ i))
                  (sleep-for 0.01)))
              (expect vui-rr-renders :to-be-greater-than 0))
          (kill-buffer "*rr-steady*"))))))

(defvar vui-rr-waiting--renders 0
  "How many times `vui-rr-waiting' rendered.")

(defvar vui-rr-waiting-stream nil
  "The stream `vui-rr-waiting' shows.")

(defvar vui-rr-waiting--boom nil
  "Non-nil when the next render of `vui-rr-waiting' signals.")

(vui-defcomponent vui-rr-waiting ()
  :state ((n 0))
  :render (progn (when vui-rr-waiting--boom
                   (setq vui-rr-waiting--boom nil)
                   (error "Boom"))
                 (setq vui-rr-waiting--renders (1+ vui-rr-waiting--renders))
                 (vui-vstack (vui-text (format "%d" n))
                             (vui-stream vui-rr-waiting-stream)
                             (vui-text "end"))))

(describe "a render of a tree whose render waits"
  ;; The render made now shows the state the waiting one would: that
  ;; one does not run again
  (it "takes the place of the render that waits for the delay"
    (let ((vui-render-delay 0.02)
          (vui-rr-waiting--renders 0)
          (vui-rr-waiting-stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-waiting) "*rr-wait*")))
        (unwind-protect
            (with-current-buffer "*rr-wait*"
              (setq vui-rr-waiting--renders 0)
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              (vui-rerender inst)
              (vui-test--wait-for-timers 0.1)
              (expect vui-rr-waiting--renders :to-equal 1)
              (expect (buffer-string) :to-equal "1\nend"))
          (kill-buffer "*rr-wait*")))))

  (it "takes the place of the render that waits, for a stream's first item"
    (let ((vui-render-delay 0.02)
          (vui-rr-waiting--renders 0)
          (vui-rr-waiting-stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-waiting) "*rr-wait*")))
        (unwind-protect
            (with-current-buffer "*rr-wait*"
              (setq vui-rr-waiting--renders 0)
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              ;; The tree renders now to lay the stream out
              (vui-stream-append vui-rr-waiting-stream (vui-text "a"))
              (vui-test--wait-for-timers 0.1)
              (expect vui-rr-waiting--renders :to-equal 1)
              (expect (buffer-string) :to-equal "1\na\nend"))
          (kill-buffer "*rr-wait*")))))

  (it "leaves the render that waits when the render now signals"
    (let ((vui-render-delay 0.02)
          (vui-rr-waiting--renders 0)
          (vui-rr-waiting--boom nil)
          (vui-rr-waiting-stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-waiting) "*rr-wait*")))
        (unwind-protect
            (with-current-buffer "*rr-wait*"
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              (setq vui-rr-waiting--boom t)
              (expect (vui-rerender inst) :to-throw 'error)
              (vui-test--wait-for-timers 0.1)
              (expect (buffer-string) :to-equal "1\nend"))
          (kill-buffer "*rr-wait*")))))

  (it "takes the place of the render a batch holds"
    (let ((vui-render-delay nil)
          (vui-rr-waiting--renders 0)
          (vui-rr-waiting-stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-waiting) "*rr-wait*")))
        (unwind-protect
            (with-current-buffer "*rr-wait*"
              (setq vui-rr-waiting--renders 0)
              (vui-batch
                (let ((vui--current-instance inst))
                  (vui-set-state :n 1))
                (vui-stream-append vui-rr-waiting-stream (vui-text "a")))
              (expect vui-rr-waiting--renders :to-equal 1)
              (expect (buffer-string) :to-equal "1\na\nend")
              ;; A change after the render in the batch renders again
              (vui-batch
                (vui-stream-append vui-rr-waiting-stream (vui-text "b"))
                (let ((vui--current-instance inst))
                  (vui-set-state :n 2)))
              (expect (buffer-string) :to-equal "2\na\nb\nend"))
          (kill-buffer "*rr-wait*"))))))

;;; No-op render

(describe "no-op re-render"
  (it "leaves buffer text and point unchanged when should-update is nil"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-noop ()
        :state ((n 0))
        :should-update nil
        :render (vui-text "static line"))
      (let ((inst (vui-mount (vui-component 'rr-noop) "*rr-noop*")))
        (unwind-protect
            (with-current-buffer "*rr-noop*"
              (goto-char 4)
              (let ((vui--current-instance inst)) (vui-set-state :n 1))
              (expect (buffer-string) :to-equal "static line")
              (expect (point) :to-equal 4))
          (kill-buffer "*rr-noop*"))))))

;;; Cursor identity across a re-render that shifts content above point

(describe "re-render preserves cursor identity"
  (it "keeps point on the same widget when a row is inserted above it"
    ;; A dashboard-style root: a fixed head row, an optional row, and a
    ;; target row.  Expanding inserts the optional row ABOVE target,
    ;; shifting target's buffer position and its :vui-path/ordinal index.
    ;; Point must track the SAME logical widget, not drift onto the
    ;; newly inserted neighbour that now occupies the old path.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-insert ()
        :state ((expanded nil))
        :render (vui-vstack
                  (vui-button "head")
                  (when expanded (vui-button "extra"))
                  (vui-button "target")))
      (let ((inst (vui-mount (vui-component 'rr-cursor-insert) "*rr-ci*")))
        (unwind-protect
            (with-current-buffer "*rr-ci*"
              (expect (buffer-string) :to-equal "[head]\n[target]")
              ;; Park point on the "target" button (collapsed path (1)).
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(1)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "target")
              (let ((vui--current-instance inst)) (vui-set-state :expanded t))
              (expect (buffer-string) :to-equal "[head]\n[extra]\n[target]")
              ;; The old path (1) now resolves to "extra"; without stable
              ;; identity point drifts there.
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag)
                      :to-equal "target"))
          (kill-buffer "*rr-ci*")))))

  (it "keeps point on the same widget when a row is removed above it"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-remove ()
        :state ((expanded t))
        :render (vui-vstack
                  (vui-button "head")
                  (when expanded (vui-button "extra"))
                  (vui-button "target")))
      (let ((inst (vui-mount (vui-component 'rr-cursor-remove) "*rr-cr*")))
        (unwind-protect
            (with-current-buffer "*rr-cr*"
              (expect (buffer-string) :to-equal "[head]\n[extra]\n[target]")
              ;; Park point on "target" (expanded path (2)).
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(2)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "target")
              (let ((vui--current-instance inst)) (vui-set-state :expanded nil))
              (expect (buffer-string) :to-equal "[head]\n[target]")
              ;; The old path (2)/index 2 no longer exists; point must find
              ;; "target" by identity rather than falling back to the head.
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag)
                      :to-equal "target"))
          (kill-buffer "*rr-cr*")))))

  (it "drops point onto the next widget when the one under it is removed"
    ;; The re-render deletes the row point sits on together with a
    ;; sibling (a fix that clears a note's last violation takes the whole
    ;; note), so the saved ordinal index now overshoots the widget list.
    ;; Point must land on the neighbour that took its place, not at the
    ;; top of the buffer.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-self-remove ()
        :state ((show t))
        :render (apply #'vui-vstack
                       (append (list (vui-button "head"))
                               (when show (list (vui-button "t1")
                                                (vui-button "t2")))
                               (list (vui-button "tail")))))
      (let ((inst (vui-mount (vui-component 'rr-cursor-self-remove) "*rr-csr*")))
        (unwind-protect
            (with-current-buffer "*rr-csr*"
              (expect (buffer-string) :to-equal "[head]\n[t1]\n[t2]\n[tail]")
              ;; Park point on t2 (the second row that will be removed).
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(2)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "t2")
              (let ((vui--current-instance inst)) (vui-set-state :show nil))
              (expect (buffer-string) :to-equal "[head]\n[tail]")
              ;; t1 and t2 are gone; point rides to the row below them.
              (expect (vui--elt-at (point)) :not :to-be nil)
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "tail"))
          (kill-buffer "*rr-csr*")))))

  (it "drops point onto the previous widget when the last one is removed"
    ;; Removing the final widget leaves nothing at or after the saved
    ;; position, so point falls back to the previous widget.  Two leading
    ;; rows keep that previous widget (second) distinct from point-min
    ;; (first), so this fails if point drops to the top instead.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-last-remove ()
        :state ((show t))
        :render (vui-vstack
                  (vui-button "first")
                  (vui-button "second")
                  (when show (vui-button "target"))))
      (let ((inst (vui-mount (vui-component 'rr-cursor-last-remove) "*rr-clr*")))
        (unwind-protect
            (with-current-buffer "*rr-clr*"
              (expect (buffer-string) :to-equal "[first]\n[second]\n[target]")
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(2)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "target")
              (let ((vui--current-instance inst)) (vui-set-state :show nil))
              (expect (buffer-string) :to-equal "[first]\n[second]")
              ;; target was last; point falls back to the previous widget,
              ;; not to point-min (which would be "first").
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "second"))
          (kill-buffer "*rr-clr*")))))

  (it "follows to the successor at the same path when a middle widget goes"
    ;; The removed widget was not last, so a sibling slides up into its
    ;; tree path.  That sibling now shares the full path with the removed
    ;; one, so tree-nearest recovery lands point on it.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-mid-remove ()
        :state ((show t))
        :render (vui-vstack
                  (vui-button "head")
                  (when show (vui-button "mid"))
                  (vui-button "tail")))
      (let ((inst (vui-mount (vui-component 'rr-cursor-mid-remove) "*rr-cmr*")))
        (unwind-protect
            (with-current-buffer "*rr-cmr*"
              (expect (buffer-string) :to-equal "[head]\n[mid]\n[tail]")
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(1)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "mid")
              (let ((vui--current-instance inst)) (vui-set-state :show nil))
              (expect (buffer-string) :to-equal "[head]\n[tail]")
              ;; tail slid into mid's path (1); point follows to it.
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "tail"))
          (kill-buffer "*rr-cmr*")))))

  (it "recovers within the same container, not across a boundary by position"
    ;; Two sibling groups.  Point is on the last leaf of the first group;
    ;; removing it, the first leaf of the SECOND group slides up into that
    ;; buffer line, so a position-based recovery would jump there.  The
    ;; tree keeps point on the previous leaf of the SAME group, because it
    ;; shares a longer path prefix.  This is the case a flat buffer-nearest
    ;; fallback gets wrong.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-container ()
        :state ((show t))
        :render (vui-vstack
                  (vui-vstack
                    (vui-button "a1" :key 'a1)
                    (when show (vui-button "a2" :key 'a2)))
                  (vui-vstack
                    (vui-button "b1" :key 'b1)
                    (vui-button "b2" :key 'b2))))
      (let ((inst (vui-mount (vui-component 'rr-cursor-container) "*rr-cont*")))
        (unwind-protect
            (with-current-buffer "*rr-cont*"
              (expect (buffer-string) :to-equal "[a1]\n[a2]\n[b1]\n[b2]")
              ;; Park on a2, the last leaf of the first group (path (0 1)).
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(0 1)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'a2)
              (let ((vui--current-instance inst)) (vui-set-state :show nil))
              (expect (buffer-string) :to-equal "[a1]\n[b1]\n[b2]")
              ;; a2 gone; point stays on a1 (same group), not b1 (next group).
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'a1))
          (kill-buffer "*rr-cont*")))))

  (it "keeps point on the same field when a row is inserted above it"
    ;; Same shift, but the parked widget is an editable field, so the
    ;; identity comes from its :key rather than a button label.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-field ()
        :state ((expanded nil))
        :render (vui-vstack
                  (when expanded (vui-button "extra"))
                  (vui-field :key 'target :value "abc" :size 6)))
      (let ((inst (vui-mount (vui-component 'rr-cursor-field) "*rr-cf2*")))
        (unwind-protect
            (with-current-buffer "*rr-cf2*"
              (let ((field (vui--find-widget-by-path '(0))))
                (goto-char (1+ (widget-field-start field))))
              (let ((vui--current-instance inst)) (vui-set-state :expanded t))
              ;; Point must sit inside the target field, not on "extra".
              (let ((w (vui--elt-at (point))))
                (expect (vui--elt-get w :vui-key) :to-equal 'target)))
          (kill-buffer "*rr-cf2*")))))

  (it "puts point on a button that took the place of the field it was at the end of"
    ;; The end of a field is a position in the field.  The end of a
    ;; button is not on the button.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cursor-field-button ()
        :state ((locked nil))
        :render (vui-hstack
                 (vui-text "Code:")
                 (if locked
                     (vui-button "abc" :key 'code)
                   (vui-field :key 'code :value "abc" :size 3))
                 (vui-text "tail")))
      (let ((inst (vui-mount (vui-component 'rr-cursor-field-button)
                             "*rr-cfb*")))
        (unwind-protect
            (with-current-buffer "*rr-cfb*"
              (goto-char (point-min))
              (search-forward "abc")
              (let ((vui--current-instance inst)) (vui-set-state :locked t))
              (expect (buffer-string) :to-equal "Code: [abc] tail")
              (expect (vui-rr--tag-at (point)) :to-equal "abc"))
          (kill-buffer "*rr-cfb*")))))

  (it "tells two same-label buttons apart by :key when a row shifts in"
    ;; Both rows render the label "dup", so the label alone is ambiguous;
    ;; only the reconciliation :key distinguishes them.  Point must stay
    ;; on the keyed button it started on, not the same-label neighbour.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-dup-key ()
        :state ((expanded nil))
        :render (vui-vstack
                  (when expanded (vui-button "x"))
                  (vui-button "dup" :key 'b1)
                  (vui-button "dup" :key 'b2)))
      (let ((inst (vui-mount (vui-component 'rr-dup-key) "*rr-dk*")))
        (unwind-protect
            (with-current-buffer "*rr-dk*"
              ;; Park on the SECOND "dup" (key b2, collapsed path (1)).
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(1)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'b2)
              (let ((vui--current-instance inst)) (vui-set-state :expanded t))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'b2))
          (kill-buffer "*rr-dk*")))))

  (it "keeps point on a keyed button whose label changes as a row shifts in"
    ;; ONE re-render both inserts the row above and rewrites the label, so
    ;; the label the cursor was saved with no longer exists anywhere.  The
    ;; :key wins over the label and tracks the button; matching on the
    ;; label paired with the key (which would drift here) is what this
    ;; pins down.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-counter-key ()
        :state ((n 5))
        :render (vui-vstack
                  (when (> n 5) (vui-button "x"))
                  (vui-button (format "count %d" n) :key 'counter)))
      (let ((inst (vui-mount (vui-component 'rr-counter-key) "*rr-ck*")))
        (unwind-protect
            (with-current-buffer "*rr-ck*"
              (expect (buffer-string) :to-equal "[count 5]")
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(0)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key)
                      :to-equal 'counter)
              ;; Single state change: inserts "x" AND relabels the counter.
              (let ((vui--current-instance inst)) (vui-set-state :n 6))
              (expect (buffer-string) :to-equal "[x]\n[count 6]")
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key)
                      :to-equal 'counter))
          (kill-buffer "*rr-ck*")))))

  (it "keeps point on a keyed checkbox when a row is inserted above it"
    ;; A checkbox carries no label, so before keys reached the widget it
    ;; had no stable identity and drifted; its :key now anchors it.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cb-key ()
        :state ((expanded nil))
        :render (vui-vstack
                  (when expanded (vui-button "x"))
                  (vui-checkbox :key 'agree :label "Agree")))
      (let ((inst (vui-mount (vui-component 'rr-cb-key) "*rr-cbk*")))
        (unwind-protect
            (with-current-buffer "*rr-cbk*"
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(0)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'agree)
              (let ((vui--current-instance inst)) (vui-set-state :expanded t))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'agree))
          (kill-buffer "*rr-cbk*")))))

  (it "keeps point on a keyed select as its label shifts in a single render"
    ;; A select's visible text is its current selection.  One state change
    ;; inserts a row above and changes the selection, so the :key on the
    ;; select widget is what keeps the cursor on it.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-sel-key ()
        :state ((val "a"))
        :render (vui-vstack
                  (when (equal val "b") (vui-button "x"))
                  (vui-select :key 'sel :value val
                              :options '("a" "b"))))
      (let ((inst (vui-mount (vui-component 'rr-sel-key) "*rr-sk2*")))
        (unwind-protect
            (with-current-buffer "*rr-sk2*"
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(0)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'sel)
              (let ((vui--current-instance inst)) (vui-set-state :val "b"))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'sel))
          (kill-buffer "*rr-sk2*")))))

  (it "tells same-:key widgets in different lists apart by label"
    ;; Keys are only unique among siblings, so two separate lists can reuse
    ;; one key.  When a row shifts the saved path onto the same-key sibling,
    ;; the key alone is ambiguous; the label breaks the tie so point stays
    ;; on the row it started on instead of jumping to the other list.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-cross-key ()
        :state ((expanded nil))
        :render (vui-vstack
                  (when expanded (vui-button "top"))
                  (vui-vstack (vui-button "Apple" :key 'item-1))
                  (vui-vstack (vui-button "Banana" :key 'item-1))))
      (let ((inst (vui-mount (vui-component 'rr-cross-key) "*rr-xk*")))
        (unwind-protect
            (with-current-buffer "*rr-xk*"
              (expect (buffer-string) :to-equal "[Apple]\n[Banana]")
              ;; Park on "Banana" (second list, path (1 0)); both buttons
              ;; carry key item-1.
              (goto-char (car (vui-element-bounds
                               (vui--find-widget-by-path '(1 0)))))
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag) :to-equal "Banana")
              (let ((vui--current-instance inst)) (vui-set-state :expanded t))
              (expect (buffer-string) :to-equal "[top]\n[Apple]\n[Banana]")
              ;; The old path (1 0) now resolves to "Apple" (same key); point
              ;; must follow "Banana", not drift onto the look-alike.
              (expect (vui--elt-get (vui--elt-at (point)) :vui-tag)
                      :to-equal "Banana"))
          (kill-buffer "*rr-xk*")))))

  (it "starts the paths of a tree mounted from a hook at that tree"
    ;; A mount from the on-mount hook of a component runs while another
    ;; tree is being rendered.  The path of that render must not go into
    ;; the new tree: its next render starts from nothing, so every
    ;; widget would change its path, and point would be looked up by a
    ;; path that is gone.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-hook-panel (n)
        :render (vui-hstack (vui-button "close")
                            (vui-button (format "pin %s" n))))
      (vui-defcomponent rr-hook-child ()
        :on-mount (progn
                    (save-current-buffer
                      (vui-mount (vui-component 'rr-hook-panel :n 0)
                                 "*rr-hook-panel*"))
                    nil)
        :render (vui-text "child"))
      (vui-defcomponent rr-hook-root ()
        :render (vui-vstack (vui-hstack (vui-component 'rr-hook-child)
                                        (vui-text "b"))))
      (vui-mount (vui-component 'rr-hook-root) "*rr-hook*")
      (unwind-protect
          (with-current-buffer "*rr-hook-panel*"
            (expect (mapcar (lambda (w) (vui--elt-get w :vui-path))
                            (vui--collect-widgets))
                    :to-equal '((0) (1)))
            (goto-char (vui-rr--button-pos "pin 0"))
            (vui-update (vui-get-instance) '(:n 1))
            (expect (buffer-string) :to-equal "[close] [pin 1]")
            (expect (vui-rr--tag-at (point)) :to-equal "pin 1"))
        (kill-buffer "*rr-hook-panel*")
        (kill-buffer "*rr-hook*"))))

  (it "tells same-label buttons apart in two rows under an error boundary"
    ;; The children of a boundary are siblings like those of any
    ;; container.  Without a step of their own in the path the two rows
    ;; have the same paths and the same labels, and the first row wins.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-eb-rows ()
        :state ((n 0))
        :render (vui-error-boundary
                 :fallback (lambda (_error) (vui-text "failed"))
                 :children (list (vui-hstack (vui-button "copy")
                                             (vui-text (format "one %d" n)))
                                 (vui-newline)
                                 (vui-hstack (vui-button "copy")
                                             (vui-text "two")))))
      (let ((inst (vui-mount (vui-component 'rr-eb-rows) "*rr-ebr*")))
        (unwind-protect
            (with-current-buffer "*rr-ebr*"
              (expect (buffer-string) :to-equal "[copy] one 0\n[copy] two")
              (goto-char (point-max))
              (search-backward "[copy]")
              (let ((vui--current-instance inst)) (vui-set-state :n 1))
              (expect (buffer-string) :to-equal "[copy] one 1\n[copy] two")
              (expect (looking-at-p "\\[copy\\] two") :to-be t))
          (kill-buffer "*rr-ebr*")))))

  (it "tells same-label buttons apart in two rows under a provider"
    (let ((vui-render-delay nil))
      (vui-defcontext rr-rows-ctx 'none)
      (vui-defcomponent rr-ctx-rows ()
        :state ((n 0))
        :render (rr-rows-ctx-provider
                 n
                 (vui-hstack (vui-button "copy")
                             (vui-text (format "one %d" n)))
                 (vui-newline)
                 (vui-hstack (vui-button "copy")
                             (vui-text "two"))))
      (let ((inst (vui-mount (vui-component 'rr-ctx-rows) "*rr-ctxr*")))
        (unwind-protect
            (with-current-buffer "*rr-ctxr*"
              (expect (buffer-string) :to-equal "[copy] one 0\n[copy] two")
              (goto-char (point-max))
              (search-backward "[copy]")
              (let ((vui--current-instance inst)) (vui-set-state :n 1))
              (expect (buffer-string) :to-equal "[copy] one 1\n[copy] two")
              (expect (looking-at-p "\\[copy\\] two") :to-be t))
          (kill-buffer "*rr-ctxr*"))))))

(describe "vui-goto-key"
  (it "moves point to the start of a keyed row of text"
    (let ((vui-render-delay nil))
      (vui-defcomponent gk-rows ()
        :render (vui-vstack (vui-region :key 'one (vui-text "first"))
                            (vui-region :key 'two (vui-text "second"))))
      (vui-mount (vui-component 'gk-rows) "*gk-rows*" t)
      (unwind-protect
          (with-current-buffer "*gk-rows*"
            (goto-char (point-min))
            (let ((pos (vui-goto-key 'two)))
              (expect pos :to-equal (point))
              (expect (buffer-substring (point) (line-end-position))
                      :to-equal "second")))
        (kill-buffer "*gk-rows*"))))

  (it "moves point onto the widget carrying KEY and returns its position"
    (let ((vui-render-delay nil))
      (vui-defcomponent gk-comp ()
        :render (vui-vstack
                  (vui-button "one" :key 'a)
                  (vui-button "two" :key 'b)
                  (vui-button "three" :key 'c)))
      (let ((inst (vui-mount (vui-component 'gk-comp) "*gk*")))
        (ignore inst)
        (unwind-protect
            (with-current-buffer "*gk*"
              (goto-char (point-min))
              (let ((pos (vui-goto-key 'b)))
                (expect pos :to-equal (point))
                (expect (vui--elt-get (vui--elt-at (point)) :vui-key) :to-equal 'b))
              ;; Unknown key: point stays put, returns nil.
              (goto-char (point-max))
              (let ((before (point)))
                (expect (vui-goto-key 'missing) :to-be nil)
                (expect (point) :to-equal before)))
          (kill-buffer "*gk*")))))

  (it "matches list keys with equal, not eq"
    (let ((vui-render-delay nil))
      (vui-defcomponent gk-list ()
        :render (vui-vstack
                  (vui-button "x" :key (list 'note "id-1"))
                  (vui-button "y" :key (list 'note "id-2"))))
      (let ((inst (vui-mount (vui-component 'gk-list) "*gkl*")))
        (ignore inst)
        (unwind-protect
            (with-current-buffer "*gkl*"
              (expect (vui-goto-key (list 'note "id-2")) :to-be-truthy)
              (expect (vui--elt-get (vui--elt-at (point)) :vui-key)
                      :to-equal (list 'note "id-2")))
          (kill-buffer "*gkl*")))))

  (it "treats a nil key as a miss, not a match on unkeyed widgets"
    ;; Unkeyed widgets store a nil :vui-key, so a nil KEY must match none
    ;; of them rather than jumping to the first.
    (let ((vui-render-delay nil))
      (vui-defcomponent gk-nil ()
        :render (vui-vstack
                  (vui-button "plain-1")
                  (vui-button "plain-2")))
      (let ((inst (vui-mount (vui-component 'gk-nil) "*gkn*")))
        (ignore inst)
        (unwind-protect
            (with-current-buffer "*gkn*"
              (goto-char (point-max))
              (let ((before (point)))
                (expect (vui-goto-key nil) :to-be nil)
                (expect (point) :to-equal before)))
          (kill-buffer "*gkn*"))))))

;;; Viewport stays put when rows shift above point

(describe "re-render preserves the viewport"
  (it "keeps the cursor on the same screen row when rows shift above it"
    ;; window-start is restored relative to point, so inserting rows
    ;; above the cursor scrolls the viewport by the same amount: the
    ;; cursor's widget keeps the screen row it had, no visible jump.
    ;; Needs a live window, so the buffer is shown in the selected one.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-viewport ()
        :state ((expanded nil))
        :render (apply #'vui-vstack
                       (append
                        (when expanded
                          (list (vui-button "x1")
                                (vui-button "x2")
                                (vui-button "x3")))
                        (mapcar (lambda (i) (vui-button (format "row%d" i)))
                                (number-sequence 1 40)))))
      (let ((inst (vui-mount (vui-component 'rr-viewport) "*rr-vp*")))
        (unwind-protect
            (save-window-excursion
              (let ((win (selected-window)))
                (set-window-buffer win (get-buffer "*rr-vp*"))
                (with-current-buffer "*rr-vp*"
                  ;; Scroll down ten lines, then park point on "row20".
                  (set-window-start
                   win (save-excursion (goto-char (point-min))
                                       (forward-line 9)
                                       (point)))
                  (goto-char (point-min))
                  (search-forward "[row20]")
                  (goto-char (match-beginning 0))
                  (let ((screen-row (- (line-number-at-pos (point))
                                       (line-number-at-pos
                                        (window-start win)))))
                    (expect (vui--elt-get (vui--elt-at (point)) :vui-tag)
                            :to-equal "row20")
                    ;; Expand: three rows appear above both the viewport
                    ;; and the cursor.
                    (let ((vui--current-instance inst))
                      (vui-set-state :expanded t))
                    ;; Point still on row20 (identity), and the viewport
                    ;; scrolled with it so the screen row is unchanged.
                    (expect (vui--elt-get (vui--elt-at (point)) :vui-tag)
                            :to-equal "row20")
                    (expect (- (line-number-at-pos (point))
                               (line-number-at-pos (window-start win)))
                            :to-equal screen-row)))))
          (kill-buffer "*rr-vp*")))))

  (it "leaves an unfocused window's scroll alone on re-render"
    ;; Only the window holding point follows the cursor; a second window
    ;; showing the same buffer (scrolled elsewhere, e.g. one a background
    ;; re-render is not focused on) keeps its own window-start.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-viewport-mw ()
        :state ((n 0))
        :render (apply #'vui-vstack
                       (mapcar (lambda (i) (vui-button (format "row%d-%d" i n)))
                               (number-sequence 1 80))))
      (let ((inst (vui-mount (vui-component 'rr-viewport-mw) "*rr-vpm*")))
        (unwind-protect
            (save-window-excursion
              (let* ((w1 (selected-window)))
                (set-window-buffer w1 (get-buffer "*rr-vpm*"))
                (let ((w2 (split-window w1)))
                  (with-current-buffer "*rr-vpm*"
                    ;; Focused window scrolled near the top; unfocused
                    ;; window scrolled far down.
                    (set-window-start
                     w1 (save-excursion (goto-char (point-min))
                                        (forward-line 9) (point)))
                    (goto-char (point-min))
                    (set-window-point w1 (point))
                    (set-window-start
                     w2 (save-excursion (goto-char (point-min))
                                        (forward-line 54) (point)))
                    (let ((w2-before (line-number-at-pos (window-start w2))))
                      (vui-rerender inst)
                      ;; The unfocused window did not get yanked to point.
                      (expect (line-number-at-pos (window-start w2))
                              :to-equal w2-before))))))
          (kill-buffer "*rr-vpm*")))))

  (it "shows a buffer that fits in its window from the top"
    ;; Following the cursor is only right when there is something to
    ;; scroll.  Rows appearing above the cursor used to push the first
    ;; lines out of a window that could show the whole buffer, a little
    ;; more on every re-render, leaving blank rows at the bottom.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-fit*")))
        (unwind-protect
            (save-window-excursion
              (let ((win (selected-window)))
                (set-window-buffer win (get-buffer "*rr-fit*"))
                (with-current-buffer "*rr-fit*"
                  (set-window-start win (point-min))
                  (goto-char (vui-rr--button-pos "target"))
                  (let ((vui--current-instance inst))
                    (vui-set-state :expanded t))
                  (expect (vui-rr--tag-at (point)) :to-equal "target")
                  (expect (window-start win) :to-equal (point-min)))))
          (kill-buffer "*rr-fit*")))))

  (it "does not take a long buffer for one that fits under a header and a tab line"
    ;; The measure runs in coordinates that start below the header line
    ;; and the tab line, so its limit has to reach that much further;
    ;; cut short, it never gets past the window's height and every
    ;; buffer "fits", which sends a scrolled window back to the top.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-viewport-chrome ()
        :state ((expanded nil))
        :render (apply #'vui-vstack
                       (append
                        (when expanded
                          (list (vui-button "x1") (vui-button "x2")))
                        (mapcar (lambda (i) (vui-button (format "row%d" i)))
                                (number-sequence 1 80)))))
      (let ((inst (vui-mount (vui-component 'rr-viewport-chrome) "*rr-chr*")))
        (unwind-protect
            (save-window-excursion
              (let ((win (selected-window)))
                (set-window-buffer win (get-buffer "*rr-chr*"))
                (with-current-buffer "*rr-chr*"
                  (setq-local header-line-format "header")
                  (setq-local tab-line-format "tabs")
                  (set-window-start win (vui-rr--button-pos "row40"))
                  (goto-char (vui-rr--button-pos "row45"))
                  (let ((vui--current-instance inst))
                    (vui-set-state :expanded t))
                  (expect (vui-rr--tag-at (point)) :to-equal "row45")
                  (expect (window-start win)
                          :to-equal (vui-rr--button-pos "row40")))))
          (kill-buffer "*rr-chr*")))))

  (it "draws the line between a buffer that fits and one that does not at the window's height"
    ;; The empty line after a final newline counts: point can sit on
    ;; it, so text that fills the window exactly does not fit when a
    ;; newline follows it.  Each case starts scrolled by one line, with
    ;; point at the end of the buffer.
    (let ((vui-render-delay nil))
      (save-window-excursion
        (let* ((win (selected-window))
               (height (window-body-height win)))
          (pcase-dolist (`(,rows ,newline ,start-line)
                         `((,height nil 1)
                           (,(1+ height) nil 2)
                           (,(1- height) t 1)
                           (,height t 2)))
            (let ((inst (vui-mount (vui-component 'vui-rr-lines
                                                  :rows rows :newline newline)
                                   "*rr-fnl*")))
              (unwind-protect
                  (progn
                    (set-window-buffer win (get-buffer "*rr-fnl*"))
                    (with-current-buffer "*rr-fnl*"
                      (set-window-start win (save-excursion
                                              (goto-char (point-min))
                                              (forward-line 1)
                                              (point)))
                      (goto-char (point-max))
                      (let ((vui--current-instance inst))
                        (vui-set-state :n 1))
                      (expect (point) :to-equal (point-max))
                      (expect (list rows newline
                                    (line-number-at-pos (window-start win)))
                              :to-equal (list rows newline start-line))))
                (kill-buffer "*rr-fnl*"))))))))

  (it "returns a window to the top once the buffer shrinks to fit"
    ;; A window scrolled into a long buffer keeps its start line.  When
    ;; the content shrinks to less than a windowful that line is past
    ;; the end, or leaves the top hidden above blank rows.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-viewport-shrink ()
        :state ((n 60))
        :render (apply #'vui-vstack
                       (mapcar (lambda (i) (vui-button (format "row%d" i)))
                               (number-sequence 1 n))))
      (let ((inst (vui-mount (vui-component 'rr-viewport-shrink) "*rr-shr*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-shr*"
              (set-window-start
               win (save-excursion (goto-char (point-min))
                                   (forward-line 39) (point)))
              (set-window-point win (vui-rr--button-pos "row45"))
              (let ((vui--current-instance inst))
                (vui-set-state :n 4))
              (expect (buffer-string) :to-equal "[row1]\n[row2]\n[row3]\n[row4]")
              (expect (vui-rr--tag-at (window-point win)) :to-equal "row4")
              (expect (window-start win) :to-equal (point-min))
              ;; Still more than a windowful, but shorter than the
              ;; window's start line: the window shows the end of the
              ;; buffer, its last row on the last line.
              (let ((vui--current-instance inst))
                (vui-set-state :n 60))
              (set-window-start
               win (save-excursion (goto-char (point-min))
                                   (forward-line 39) (point)))
              (let ((vui--current-instance inst))
                (vui-set-state :n 20))
              (expect (window-start win)
                      :to-equal (vui-rr--button-pos
                                 (format "row%d"
                                         (- 21 (window-body-height win))))))
          (kill-buffer "*rr-shr*"))))))

(vui-defcomponent vui-rr-fold (after newline)
  "Rows `row1' to `row80', with MORE rows `more1'... after row AFTER.
AFTER is 15 when nil.  A final newline follows the rows when NEWLINE."
  :state ((more 0))
  :render (vui-fragment
           (apply #'vui-vstack
                  (mapcan (lambda (i)
                            (cons (vui-button (format "row%d" i))
                                  (when (= i (or after 15))
                                    (mapcar (lambda (j)
                                              (vui-button (format "more%d" j)))
                                            (number-sequence 1 more)))))
                          (number-sequence 1 80)))
           (when newline (vui-newline))))

(defun vui-rr--fold-viewport (start-row point-row from to &rest props)
  "Change the rows MORE of a `vui-rr-fold' from FROM to TO.
The selected window starts on START-ROW, with point on POINT-ROW, or at
the end of the buffer when it is nil.  PROPS go to the component.
Returns (START POINT LINES): the window start and the row point is on
after the change, and how many lines the start is above point."
  (let ((vui-render-delay nil)
        (inst (vui-mount (apply #'vui-component 'vui-rr-fold props)
                         "*rr-fold*")))
    (unwind-protect
        (save-window-excursion
          (let ((win (selected-window)))
            (set-window-buffer win (get-buffer "*rr-fold*"))
            (with-current-buffer "*rr-fold*"
              (let ((vui--current-instance inst))
                (vui-set-state :more from))
              (set-window-start win (vui-rr--button-pos start-row))
              (goto-char (if point-row
                             (vui-rr--button-pos point-row)
                           (point-max)))
              (let ((vui--current-instance inst))
                (vui-set-state :more to))
              (list (vui-rr--tag-at (window-start win))
                    (vui-rr--tag-at (point))
                    (- (line-number-at-pos (point))
                       (line-number-at-pos (window-start win)))))))
      (kill-buffer "*rr-fold*"))))

(describe "re-render keeps the window start when nothing above it changed"
  ;; As it is when text is edited below the start of a window: the
  ;; start is a marker, and the rows below it move
  (it "keeps it when rows appear between it and the cursor"
    (expect (vui-rr--fold-viewport "row10" "row20" 0 3)
            :to-equal '("row10" "row20" 13)))

  (it "keeps it when rows go away between it and the cursor"
    (expect (vui-rr--fold-viewport "row10" "row20" 3 0)
            :to-equal '("row10" "row20" 10)))

  (it "keeps it when the cursor ends up on the last row of the window"
    (let* ((height (window-body-height))
           (point-row (format "row%d" (+ 10 height -4))))
      (expect (vui-rr--fold-viewport "row10" point-row 0 3)
              :to-equal (list "row10" point-row (1- height)))))

  (it "follows the cursor when keeping it would leave the cursor out of view"
    ;; The cursor keeps its screen row then, as when rows change above
    ;; the start
    (let* ((height (window-body-height))
           (point-row (format "row%d" (+ 10 height -3))))
      (expect (vui-rr--fold-viewport "row10" point-row 0 3)
              :to-equal (list "row13" point-row (- height 3)))))

  (it "follows the cursor when keeping it would put the cursor in the scroll margin"
    ;; Redisplay would scroll to get the cursor out of it, by
    ;; recentering with the default `scroll-conservatively'
    (let* ((scroll-margin 3)
           (height (window-body-height))
           (point-row (format "row%d" (+ 10 height -6))))
      ;; At the bottom
      (expect (vui-rr--fold-viewport "row10" point-row 0 3)
              :to-equal (list "row13" point-row (- height 6)))
      (expect (vui-rr--fold-viewport "row10" point-row 0 2)
              :to-equal (list "row10" point-row (- height 4)))
      ;; At the top
      (expect (vui-rr--fold-viewport "row14" "row16" 8 0)
              :to-equal '("row6" "row16" 10))
      (expect (vui-rr--fold-viewport "row14" "row16" 8 1)
              :to-equal '("row14" "row16" 3))))

  (it "keeps no scroll margin at the top of the buffer"
    (let ((scroll-margin 3))
      (expect (vui-rr--fold-viewport "row1" "row16" 8 0)
              :to-equal '("row1" "row16" 15))))

  (it "counts the empty line after a final newline as the cursor's row"
    ;; The cursor is on that line, at the end of the buffer, three lines
    ;; above the bottom of the window.  One more row keeps the start,
    ;; two more would push the cursor past the bottom.
    (let* ((height (window-body-height))
           (start-row (format "row%d" (- 80 height -3))))
      (expect (vui-rr--fold-viewport start-row nil 0 1 :after 79 :newline t)
              :to-equal (list start-row nil (1- height)))
      (expect (vui-rr--fold-viewport start-row nil 0 2 :after 79 :newline t)
              :to-equal (list (format "row%d" (- 80 height -5))
                              nil (- height 2))))))

;;; Every window keeps its own point

(describe "re-render preserves every window's point"
  ;; A render rewrites the buffer text.  The selected window's point is
  ;; the buffer's point, which is saved and restored around the render;
  ;; every other window has its own point marker, and deleting the text
  ;; under a marker drops it at the start of the deletion.  So a root in
  ;; a side window (the cursor is elsewhere, an idle refresh or a click
  ;; from another window re-renders it) had its cursor thrown to the top
  ;; of the buffer, visible on the next `other-window'.
  (it "keeps a non-selected window's point on its widget when rows shift above it"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wp*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wp*"
              (goto-char (vui-rr--button-pos "target"))
              (set-window-point win (point))
              (let ((vui--current-instance inst))
                (vui-set-state :expanded t))
              (expect (buffer-string)
                      :to-equal "[head]\n[x1]\n[x2]\n[a]\n[b]\n[target]\n[tail]")
              (expect (vui-rr--tag-at (point)) :to-equal "target")
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-wp*")))))

  (it "keeps a non-selected window's point when rows are removed above it"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wpr*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpr*"
              (let ((vui--current-instance inst))
                (vui-set-state :expanded t))
              (set-window-point win (vui-rr--button-pos "target"))
              (let ((vui--current-instance inst))
                (vui-set-state :expanded nil))
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-wpr*")))))

  (it "keeps the offset inside the widget"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wpo*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpo*"
              (set-window-point win (+ 3 (vui-rr--button-pos "target")))
              (let ((vui--current-instance inst))
                (vui-set-state :expanded t))
              (expect (window-point win)
                      :to-equal (+ 3 (vui-rr--button-pos "target"))))
          (kill-buffer "*rr-wpo*")))))

  (it "tracks the buffer point and each window's point on their own"
    ;; Three independent positions in one buffer: its own point, and the
    ;; points of two windows showing it, neither of them selected.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wp3*")))
        (unwind-protect
            (vui-rr--with-side-window w2 "*rr-wp3*"
              (let ((w3 (split-window w2)))
                (goto-char (vui-rr--button-pos "a"))
                (set-window-point w2 (vui-rr--button-pos "target"))
                (set-window-point w3 (vui-rr--button-pos "tail"))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (expect (vui-rr--tag-at (point)) :to-equal "a")
                (expect (window-point w2)
                        :to-equal (vui-rr--button-pos "target"))
                (expect (window-point w3)
                        :to-equal (vui-rr--button-pos "tail"))))
          (kill-buffer "*rr-wp3*")))))

  (it "tracks a second window next to the selected one"
    ;; The selected window shows the buffer too; its point is the buffer
    ;; point and keeps working as before, the other window follows its
    ;; own widget.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wp2*")))
        (unwind-protect
            (save-window-excursion
              (let* ((w1 (selected-window))
                     (w2 (split-window w1)))
                (set-window-buffer w1 (get-buffer "*rr-wp2*"))
                (set-window-buffer w2 (get-buffer "*rr-wp2*"))
                (with-current-buffer "*rr-wp2*"
                  (goto-char (vui-rr--button-pos "b"))
                  (set-window-point w2 (vui-rr--button-pos "tail"))
                  (let ((vui--current-instance inst))
                    (vui-set-state :expanded t))
                  (expect (vui-rr--tag-at (point)) :to-equal "b")
                  (expect (window-point w1)
                          :to-equal (vui-rr--button-pos "b"))
                  (expect (window-point w2)
                          :to-equal (vui-rr--button-pos "tail")))))
          (kill-buffer "*rr-wp2*")))))

  (it "recovers to the nearest surviving widget when the window's widget is removed"
    ;; Same recovery as the buffer point gets: the sibling that slid
    ;; into the removed widget's slot, not the top of the buffer.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wpg*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpg*"
              (set-window-point win (vui-rr--button-pos "target"))
              (let ((vui--current-instance inst))
                (vui-set-state :show nil))
              (expect (buffer-string) :to-equal "[head]\n[a]\n[b]\n[tail]")
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "tail")))
          (kill-buffer "*rr-wpg*")))))

  (it "keeps a window point on plain text by line and column"
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-wp-text ()
        :state ((n 0))
        :render (vui-vstack
                  (vui-text (format "first %d" n))
                  (vui-text "second line")
                  (vui-button "ok")))
      (let ((inst (vui-mount (vui-component 'rr-wp-text) "*rr-wpt*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpt*"
              (set-window-point
               win (save-excursion (goto-char (point-min))
                                   (search-forward "second li")
                                   (point)))
              (let ((vui--current-instance inst))
                (vui-set-state :n 12345))
              (expect (buffer-substring (window-point win)
                                        (+ 2 (window-point win)))
                      :to-equal "ne"))
          (kill-buffer "*rr-wpt*")))))

  (it "keeps a non-selected window's point when a button is activated from outside"
    ;; A click that does not select the window (a middle click, or
    ;; `vui-activate' called by other code) re-renders from inside the
    ;; button's action.
    (let ((vui-render-delay nil))
      (vui-mount (vui-component 'vui-rr-rows) "*rr-wpa*")
      (unwind-protect
          (vui-rr--with-side-window win "*rr-wpa*"
            (goto-char (vui-rr--button-pos "target"))
            (set-window-point win (point))
            (vui-activate (vui-rr--button-pos "head"))
            (expect (buffer-string)
                    :to-equal "[head]\n[x1]\n[x2]\n[a]\n[b]\n[target]\n[tail]")
            (expect (window-point win)
                    :to-equal (vui-rr--button-pos "target")))
        (kill-buffer "*rr-wpa*"))))

  (it "keeps a non-selected window's point across a deferred render"
    ;; The render runs later from a timer, with whatever window is
    ;; selected by then.
    (let ((vui-render-delay 0.01))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-wpd*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpd*"
              (set-window-point win (vui-rr--button-pos "target"))
              (let ((vui--current-instance inst))
                (vui-set-state :expanded t))
              (expect (buffer-string) :to-equal "[head]\n[a]\n[b]\n[target]\n[tail]")
              (with-current-buffer "*scratch*"
                (vui-test--wait-for-render inst))
              (expect (buffer-string)
                      :to-equal "[head]\n[x1]\n[x2]\n[a]\n[b]\n[target]\n[tail]")
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-wpd*")))))

  (it "keeps a non-selected window's point with incremental rendering on"
    (let ((vui-render-delay nil)
          (vui-incremental-render t))
      (vui-defcomponent rr-wp-incremental ()
        :state ((n 0))
        :render (vui-vstack
                  (vui-text "head")
                  (vui-text (format "count %d" n))
                  (vui-text "tail")))
      (let ((inst (vui-mount (vui-component 'rr-wp-incremental) "*rr-wpi*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpi*"
              ;; The first re-render rebuilds and records the segments,
              ;; the second one patches: it rewrites only the middle
              ;; segment, the one the window's point is in.
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              (set-window-point
               win (save-excursion (goto-char (point-min))
                                   (search-forward "coun")
                                   (point)))
              (let ((vui--current-instance inst))
                (vui-set-state :n 7))
              (expect (buffer-string) :to-equal "head\ncount 7\ntail")
              (expect (buffer-substring (window-point win)
                                        (+ 3 (window-point win)))
                      :to-equal "t 7"))
          (kill-buffer "*rr-wpi*")))))

  (it "leaves a window point where it is when the render keeps its text"
    ;; Not every render rewrites the whole buffer.  Here a live stream
    ;; is patched around: only the line below it is rewritten, the
    ;; stream's text stays, and so does a point marker in it.  There is
    ;; nothing to find again.
    (let ((vui-render-delay nil))
      (pcase-let ((`(,inst . ,stream) (vui-rr--mount-chat "*rr-wpk*" 20)))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wpk*"
              (let ((button (save-excursion
                              (goto-char (point-min))
                              (search-forward "message 15 ")
                              (point))))
                (set-window-point win button)
                (vui-update inst (list :stream stream :label "c"))
                (expect (buffer-substring (- (point-max) 9) (point-max))
                        :to-equal "status: c")
                (expect (window-point win) :to-equal button)))
          (kill-buffer "*rr-wpk*")))))

  (it "leaves the selected window's point where it is when the render keeps its text"
    ;; The same render seen from the selected window, whose point is the
    ;; buffer's point.  The text under it stays, so there is nothing to
    ;; recover.  Looking the widget up again anyway put point at the top
    ;; of the log, and the window's start, which follows point, went
    ;; there with it.
    (let ((vui-render-delay nil))
      (pcase-let ((`(,inst . ,stream) (vui-rr--mount-chat "*rr-spk*" 60)))
        (unwind-protect
            (save-window-excursion
              (let ((win (selected-window)))
                (set-window-buffer win (get-buffer "*rr-spk*"))
                (with-current-buffer "*rr-spk*"
                  (goto-char (point-min))
                  (search-forward "message 42 ")
                  (set-window-start win (match-beginning 0))
                  (search-forward "message 45 ")
                  (let ((button (point))
                        (start (window-start win)))
                    (expect (vui-rr--tag-at button) :to-equal "copy")
                    (vui-update inst (list :stream stream :label "c"))
                    (expect (buffer-substring (- (point-max) 9) (point-max))
                            :to-equal "status: c")
                    (expect (point) :to-equal button)
                    (expect (window-point win) :to-equal button)
                    (expect (window-start win) :to-equal start)))))
          (kill-buffer "*rr-spk*")))))

  (it "puts a window point back on its stream item when the render rewrites the stream"
    ;; With a header above it a stream cannot be patched around.  Its
    ;; text is rewritten, and a position in it is found again through
    ;; its widget.  Every message has the same [copy] button at the same
    ;; place inside it, so the only thing that tells two of them apart
    ;; is the item's own step in the path.  Without that step the first
    ;; message in the buffer won.
    (let ((vui-render-delay nil))
      (pcase-let ((`(,inst . ,stream)
                   (vui-rr--mount-chat "*rr-wsi*" 20 'vui-rr-chat-head)))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wsi*"
              ;; Two positions in two items, each inside its button.
              (goto-char (+ 3 (vui-rr--copy-pos 4)))
              (set-window-point win (+ 2 (vui-rr--copy-pos 15)))
              (let ((probe (copy-marker (window-point win))))
                (vui-update inst (list :stream stream :label "c"))
                (expect (buffer-substring (- (point-max) 9) (point-max))
                        :to-equal "status: c")
                ;; The text under both positions was erased.
                (expect (marker-position probe) :to-equal (point-min))
                (expect (window-point win)
                        :to-equal (+ 2 (vui-rr--copy-pos 15)))
                (expect (point) :to-equal (+ 3 (vui-rr--copy-pos 4)))))
          (kill-buffer "*rr-wsi*")))))

  (it "puts the selected window's point back on its stream item when the render rewrites the stream"
    ;; The same render seen from the selected window.  Its start follows
    ;; point, so on the first message the window was at the top too.
    (let ((vui-render-delay nil))
      (pcase-let ((`(,inst . ,stream)
                   (vui-rr--mount-chat "*rr-ssi*" 200 'vui-rr-chat-head)))
        (unwind-protect
            (save-window-excursion
              (let ((win (selected-window)))
                (set-window-buffer win (get-buffer "*rr-ssi*"))
                (with-current-buffer "*rr-ssi*"
                  (goto-char (point-min))
                  (search-forward "message 142 ")
                  (set-window-start win (match-beginning 0))
                  (goto-char (vui-rr--copy-pos 145))
                  (let ((button (point))
                        (start (window-start win))
                        (probe (copy-marker (point))))
                    (expect (vui-rr--tag-at button) :to-equal "copy")
                    (vui-update inst (list :stream stream :label "c"))
                    (expect (buffer-substring (- (point-max) 9) (point-max))
                            :to-equal "status: c")
                    (expect (marker-position probe) :to-equal (point-min))
                    (expect (point) :to-equal button)
                    (expect (window-point win) :to-equal button)
                    (expect (window-start win) :to-equal start)))))
          (kill-buffer "*rr-ssi*")))))

  (it "puts point back on a stream item that was appended since the last render"
    ;; Such an item was written by `vui-stream-append', not by a render
    ;; of the stream.  Both have to give it the same path.
    (let ((vui-render-delay nil))
      (pcase-let ((`(,inst . ,stream)
                   (vui-rr--mount-chat "*rr-sil*" 10 'vui-rr-chat-head)))
        (unwind-protect
            (with-current-buffer "*rr-sil*"
              (vui-rr--append-messages stream 10 10)
              (goto-char (+ 3 (vui-rr--copy-pos 15)))
              (let ((probe (copy-marker (point))))
                (vui-update inst (list :stream stream :label "c"))
                (expect (buffer-substring (- (point-max) 9) (point-max))
                        :to-equal "status: c")
                (expect (marker-position probe) :to-equal (point-min))
                (expect (point) :to-equal (+ 3 (vui-rr--copy-pos 15)))))
          (kill-buffer "*rr-sil*")))))

  (it "moves point to the nearest stream item when its item is gone"
    ;; The root is handed another stream, one that lost its message 15.
    ;; The item made right after the missing one is the closest: not the
    ;; first item, and not the last.
    (let ((vui-render-delay nil))
      (pcase-let ((`(,inst . ,holed)
                   (vui-rr--mount-chat "*rr-sig*" 0 'vui-rr-chat-head)))
        (unwind-protect
            (with-current-buffer "*rr-sig*"
              (let ((full (vui-make-stream))
                    (nodes nil))
                (dotimes (i 20)
                  (push (vui-stream-open holed (vui-rr--message i)) nodes))
                (vui-stream-remove (nth 15 (reverse nodes)))
                (vui-rr--append-messages full 20)
                (vui-update inst (list :stream full :label "c"))
                (goto-char (vui-rr--copy-pos 15))
                (vui-update inst (list :stream holed :label "d"))
                (expect (string-match-p "message 15 " (buffer-string))
                        :to-be nil)
                (expect (point) :to-equal (vui-rr--copy-pos 16))))
          (kill-buffer "*rr-sig*")))))

  (it "leaves point where it is when the render has nothing to commit"
    ;; A root that skips its update hands back the tree it rendered
    ;; last, and the commit leaves the buffer alone.
    (let ((vui-render-delay nil))
      (vui-defcomponent rr-sp-skip (stream)
        :should-update nil
        :render (vui-vstack (vui-stream stream) (vui-text "end")))
      (let ((stream (vui-make-stream))
            (inst nil))
        (dotimes (i 20)
          (vui-stream-append
           stream (vui-fragment (vui-text (format "message %d " i))
                                (vui-button "copy"))))
        (setq inst (vui-mount (vui-component 'rr-sp-skip :stream stream)
                              "*rr-sps*"))
        (unwind-protect
            (with-current-buffer "*rr-sps*"
              ;; The first re-render rebuilds and records the tree, the
              ;; next one finds it unchanged.
              (vui-rerender inst)
              (goto-char (point-min))
              (search-forward "message 15 ")
              (let ((button (point))
                    (text (buffer-string)))
                (vui-rerender inst)
                (expect (buffer-string) :to-equal text)
                (expect (point) :to-equal button)))
          (kill-buffer "*rr-sps*")))))

  (it "follows the text under a window point when a patch grows a segment above it"
    (let ((vui-render-delay nil)
          (vui-incremental-render t))
      (vui-defcomponent rr-wp-patch (items)
        :render (apply #'vui-vstack (mapcar #'vui-text items)))
      (let ((inst (vui-mount (vui-component 'rr-wp-patch
                                            :items '("a" "b" "c" "d" "e"))
                             "*rr-wpp*")))
        (unwind-protect
            (progn
              ;; The first re-render records the segments, the next
              ;; one patches.
              (vui-update inst '(:items ("a" "b" "c" "d" "e")))
              (vui-rr--with-side-window win "*rr-wpp*"
                (set-window-point win (save-excursion
                                        (goto-char (point-min))
                                        (search-forward "d")
                                        (1- (point))))
                (vui-update inst '(:items ("a\nmore\nmore" "b" "c" "d" "e")))
                (expect (buffer-string) :to-equal "a\nmore\nmore\nb\nc\nd\ne")
                (expect (char-after (window-point win)) :to-equal ?d)))
          (kill-buffer "*rr-wpp*")))))

  (it "follows the text under the selected window's point when a patch grows a segment above it"
    ;; Plain text has no widget to find again, only a line and a column,
    ;; and after the segment above grew those belong to other text.
    (let ((vui-render-delay nil)
          (vui-incremental-render t))
      (vui-defcomponent rr-sp-patch (items)
        :render (apply #'vui-vstack (mapcar #'vui-text items)))
      (let ((inst (vui-mount (vui-component 'rr-sp-patch
                                            :items '("a" "b" "c" "d" "e"))
                             "*rr-spp*")))
        (unwind-protect
            (save-window-excursion
              (let ((win (selected-window)))
                (set-window-buffer win (get-buffer "*rr-spp*"))
                (with-current-buffer "*rr-spp*"
                  ;; The first re-render records the segments, the next
                  ;; one patches.
                  (vui-update inst '(:items ("a" "b" "c" "d" "e")))
                  (goto-char (point-min))
                  (search-forward "d")
                  (backward-char)
                  (vui-update inst '(:items ("a\nmore\nmore" "b" "c" "d" "e")))
                  (expect (buffer-string) :to-equal "a\nmore\nmore\nb\nc\nd\ne")
                  (expect (char-after) :to-equal ?d)
                  (expect (window-point win) :to-equal (point)))))
          (kill-buffer "*rr-spp*")))))

  (it "keeps point in a full field when a patch puts text after it"
    ;; The end of a field is a place to type at.  In a full field the
    ;; next character is not the field's, and when the patch keeps that
    ;; character while it rewrites the field, point must not go with it.
    (let ((vui-render-delay 0.01)
          (vui-incremental-render t))
      (vui-defcomponent rr-code-row (name)
        :memo t
        :state ((text ""))
        :render (vui-fragment
                 (vui-text (format "%s: " name))
                 (vui-field :key name :value text :size 3
                            :on-change (lambda (value)
                                         (vui-set-state :text value)))
                 (when (>= (length text) 3) (vui-text " (3 of 3)"))))
      (vui-defcomponent rr-code-form ()
        :render (vui-vstack (vui-component 'rr-code-row :key 'a :name "A")
                            (vui-component 'rr-code-row :key 'b :name "B")))
      (let ((inst (vui-mount (vui-component 'rr-code-form) "*rr-ff*")))
        (unwind-protect
            (with-current-buffer "*rr-ff*"
              ;; The first re-render records the rows, the next ones
              ;; patch.
              (vui-rerender inst)
              (goto-char (point-min))
              (search-forward "A: ")
              (dolist (char '("a" "b" "c"))
                (insert char)
                (vui-test--wait-for-render inst))
              (expect (buffer-string) :to-equal "A: abc (3 of 3)\nB:    ")
              (expect (buffer-substring (point-min) (point))
                      :to-equal "A: abc"))
          (kill-buffer "*rr-ff*")))))

  (it "leaves alone a window that stopped showing the buffer during the render"
    ;; Nothing stops a render function from changing the window layout.
    ;; A saved window that now shows another buffer must not have its
    ;; point or start moved to positions that belong to this one.
    (let ((vui-render-delay nil)
          (side nil)
          (steal nil))
      (vui-defcomponent rr-wp-steal ()
        :state ((n 0))
        :render (progn
                  (when steal
                    (set-window-buffer side (get-buffer "*rr-wps-other*"))
                    (set-window-point side 150)
                    (set-window-start side 101))
                  (apply #'vui-vstack
                         (mapcar (lambda (i) (vui-button (format "r%d-%d" i n)))
                                 (number-sequence 1 5)))))
      (let ((inst (vui-mount (vui-component 'rr-wp-steal) "*rr-wps*")))
        (with-current-buffer (get-buffer-create "*rr-wps-other*")
          (erase-buffer)
          (insert (make-string 200 ?x)))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-wps*"
              (setq side win)
              (set-window-point win (vui-rr--button-pos "r4-0"))
              (set-window-start win (vui-rr--button-pos "r3-0"))
              (setq steal t)
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              (expect (window-buffer win) :to-be (get-buffer "*rr-wps-other*"))
              (expect (window-point win) :to-equal 150)
              (expect (window-start win) :to-equal 101))
          (kill-buffer "*rr-wps*")
          (kill-buffer "*rr-wps-other*"))))))

(vui-defcomponent vui-rr-tall ()
  "Forty rows of buttons, with two more on top of them once EXPANDED."
  :state ((expanded nil))
  :render (apply #'vui-vstack
                 (append
                  (when expanded (list (vui-button "x1") (vui-button "x2")))
                  (mapcar (lambda (i) (vui-button (format "row%d" i)))
                          (number-sequence 1 40)))))

(defun vui-rr--leave (way other)
  "Show buffer OTHER in the selected window, to come back WAY later.
WAY is `switch' (by `switch-to-buffer'), `quit' (by `pop-to-buffer',
to go back with `quit-window') or `quit-fresh' (the same, with the
`quit-restore' parameters cleared first, so `pop-to-buffer' writes
`quit-restore' on every Emacs, and not `quit-restore-prev')."
  (when (eq way 'quit-fresh)
    (set-window-parameter nil 'quit-restore nil)
    (set-window-parameter nil 'quit-restore-prev nil))
  (if (eq way 'switch)
      (switch-to-buffer other)
    (pop-to-buffer other '(display-buffer-same-window))))

(defun vui-rr--go-back (way buffer)
  "Show BUFFER again in the selected window, the WAY `vui-rr--leave' left."
  (if (eq way 'switch)
      (switch-to-buffer buffer)
    (quit-window)))

(describe "re-render keeps where windows return to a hidden buffer"
  ;; A window remembers, for each buffer it showed before, where to put
  ;; that buffer back: its start and its point, kept in markers in
  ;; `window-prev-buffers' and in the `quit-restore' and
  ;; `quit-restore-prev' window parameters.  A render of a hidden buffer
  ;; (a refresh while another page covers it) drops those markers with
  ;; the text, and `quit-window', `switch-to-buffer' or
  ;; `switch-to-prev-buffer' then show it at the top.
  (it "brings `switch-to-buffer' back to the widget"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hid*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-hid*")
              (goto-char (vui-rr--button-pos "target"))
              (switch-to-buffer (get-buffer-create "*rr-hid-other*"))
              (let ((vui--current-instance inst))
                (vui-set-state :expanded t))
              (switch-to-buffer "*rr-hid*")
              (expect (vui-rr--tag-at (window-point)) :to-equal "target")
              (expect (window-point) :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-hid*")
          (kill-buffer "*rr-hid-other*")))))

  (it "brings `switch-to-prev-buffer' back to the widget"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hidp*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-hidp*")
              (goto-char (vui-rr--button-pos "target"))
              (switch-to-buffer (get-buffer-create "*rr-hidp-other*"))
              (let ((vui--current-instance inst))
                (vui-set-state :expanded t))
              (switch-to-prev-buffer)
              (expect (window-buffer) :to-be (get-buffer "*rr-hidp*"))
              (expect (window-point) :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-hidp*")
          (kill-buffer "*rr-hidp-other*")))))

  (it "brings `quit-window' back to the widget after `pop-to-buffer'"
    ;; `display-buffer' records where to go back in `quit-restore', or in
    ;; `quit-restore-prev' (Emacs 31) when `quit-restore' is taken
    ;; already, as it is by the mount's `switch-to-buffer' there.
    ;; `quit-window' reads those before `window-prev-buffers'.
    (let ((vui-render-delay nil))
      (dolist (way '(quit quit-fresh))
        (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hidq*")))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-hidq*")
                (goto-char (vui-rr--button-pos "target"))
                (vui-rr--leave way (get-buffer-create "*rr-hidq-other*"))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (vui-rr--go-back way "*rr-hidq*")
                (expect (window-buffer) :to-be (get-buffer "*rr-hidq*"))
                (expect (window-point)
                        :to-equal (vui-rr--button-pos "target")))
            (kill-buffer "*rr-hidq*")
            (kill-buffer "*rr-hidq-other*"))))))

  (it "keeps the point each window remembers on its own"
    ;; Two windows left the buffer at different rows.  The buffer's
    ;; point is the one of the window that left last.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hid2*"))
            (other (get-buffer-create "*rr-hid2-other*")))
        (unwind-protect
            (save-window-excursion
              (delete-other-windows)
              (let* ((w1 (selected-window))
                     (w2 (split-window w1)))
                (set-window-buffer w1 (get-buffer "*rr-hid2*"))
                (set-window-buffer w2 (get-buffer "*rr-hid2*"))
                (with-current-buffer "*rr-hid2*"
                  (set-window-point w1 (vui-rr--button-pos "a"))
                  (set-window-point w2 (vui-rr--button-pos "target")))
                (with-selected-window w2 (switch-to-buffer other))
                (with-selected-window w1 (switch-to-buffer other))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (with-selected-window w1 (switch-to-prev-buffer))
                (with-selected-window w2 (switch-to-prev-buffer))
                (with-current-buffer "*rr-hid2*"
                  (expect (window-point w1) :to-equal (vui-rr--button-pos "a"))
                  (expect (window-point w2)
                          :to-equal (vui-rr--button-pos "target")))))
          (kill-buffer "*rr-hid2*")
          (kill-buffer other)))))

  (it "keeps the start a window remembers"
    ;; No line comes or goes above the point here, so the start stays on
    ;; its line.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-lines :rows 60)
                             "*rr-hids*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-hids*")
              (let ((line-30 (save-excursion (goto-char (point-min))
                                             (forward-line 29)
                                             (point))))
                (set-window-start nil line-30)
                (goto-char (+ line-30 5))
                (switch-to-buffer (get-buffer-create "*rr-hids-other*"))
                (let ((vui--current-instance inst))
                  (vui-set-state :n 1))
                (switch-to-buffer "*rr-hids*")
                (expect (window-start) :to-equal line-30)
                (expect (window-point) :to-equal (+ line-30 5))))
          (kill-buffer "*rr-hids*")
          (kill-buffer "*rr-hids-other*")))))

  (it "keeps the start as many lines above the point as it was"
    ;; Two rows appear above the point.  The window shows the buffer
    ;; again with the cursor on the screen row it had, as the cursor of a
    ;; window showing the buffer does.  For `switch-to-buffer' the start
    ;; is a marker in `window-prev-buffers', for `quit-window' a number in
    ;; `quit-restore' or `quit-restore-prev'.
    (let ((vui-render-delay nil))
      (dolist (way '(switch quit quit-fresh))
        (let ((inst (vui-mount (vui-component 'vui-rr-tall) "*rr-hidd*")))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-hidd*")
                (set-window-start nil (vui-rr--button-pos "row15"))
                (goto-char (vui-rr--button-pos "row20"))
                (vui-rr--leave way (get-buffer-create "*rr-hidd-other*"))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (vui-rr--go-back way "*rr-hidd*")
                (expect (window-buffer) :to-be (get-buffer "*rr-hidd*"))
                (expect (window-point) :to-equal (vui-rr--button-pos "row20"))
                ;; The start's own line is [row13] now
                (expect (window-start) :to-equal (vui-rr--button-pos "row15")))
            (kill-buffer "*rr-hidd*")
            (kill-buffer "*rr-hidd-other*"))))))

  (it "shows a buffer that fits in the window from the top"
    ;; As for a window showing the buffer: following the cursor would
    ;; push the first rows out of view, with blank rows at the bottom.
    (let ((vui-render-delay nil))
      (dolist (way '(switch quit quit-fresh))
        (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hidf*")))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-hidf*")
                (goto-char (vui-rr--button-pos "target"))
                (vui-rr--leave way (get-buffer-create "*rr-hidf-other*"))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (vui-rr--go-back way "*rr-hidf*")
                (expect (window-point) :to-equal (vui-rr--button-pos "target"))
                (expect (window-start) :to-equal (point-min)))
            (kill-buffer "*rr-hidf*")
            (kill-buffer "*rr-hidf-other*"))))))
  (it "measures the window as it is with the buffer's own header line"
    ;; The buffer has a header line, the one that covers it has none: the
    ;; window will be a line shorter once it shows the buffer again.  As
    ;; many lines as the window has now fit in it now, but not then.
    (let ((vui-render-delay nil))
      (save-window-excursion
        (switch-to-buffer (get-buffer-create "*rr-hidh-other*"))
        (setq header-line-format nil)
        (let* ((rows (window-body-height))
               (inst (vui-mount (vui-component 'vui-rr-lines :rows rows)
                                "*rr-hidh*")))
          (unwind-protect
              (progn
                (switch-to-buffer "*rr-hidh*")
                (setq header-line-format "header")
                (let ((line-3 (save-excursion (goto-char (point-min))
                                              (forward-line 2)
                                              (point))))
                  (set-window-start nil line-3)
                  (goto-char (point-max))
                  (switch-to-buffer "*rr-hidh-other*")
                  (let ((vui--current-instance inst))
                    (vui-set-state :n 1))
                  (switch-to-buffer "*rr-hidh*")
                  (expect (window-start) :to-equal line-3)))
            (kill-buffer "*rr-hidh*")
            (kill-buffer "*rr-hidh-other*"))))))
  (it "keeps the place `quit-restore' remembers in a window showing the buffer"
    ;; On Emacs 31 `switch-to-buffer' back to the buffer keeps the
    ;; `quit-restore' parameter, which can describe the buffer itself: a
    ;; `quit-window' from the page it leads to brings it back.  Set by
    ;; hand here, for every Emacs.
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hidw*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-hidw*")
              (let ((marker (copy-marker (vui-rr--button-pos "target"))))
                (set-window-parameter
                 nil 'quit-restore
                 (list 'other (list (current-buffer) 1 marker 10)
                       (selected-window)
                       (get-buffer-create "*rr-hidw-other*")))
                (goto-char (vui-rr--button-pos "a"))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (expect (marker-position marker)
                        :to-equal (vui-rr--button-pos "target"))))
          (kill-buffer "*rr-hidw*")
          (kill-buffer "*rr-hidw-other*")))))

  (it "keeps a remembered point outside the narrowing"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-rows) "*rr-hidn*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-hidn*")
              (goto-char (vui-rr--button-pos "target"))
              (switch-to-buffer (get-buffer-create "*rr-hidn-other*"))
              (with-current-buffer "*rr-hidn*"
                (goto-char (point-min))
                (narrow-to-region (point-min) (line-end-position))
                (let ((vui--current-instance inst))
                  (vui-set-state :expanded t))
                (widen)
                (expect (marker-position
                         (nth 2 (assq (current-buffer) (window-prev-buffers))))
                        :to-equal (vui-rr--button-pos "target"))))
          (kill-buffer "*rr-hidn*")
          (kill-buffer "*rr-hidn-other*"))))))

(defun vui-rr--copy-button-pos (n)
  "Return the start of the [copy] button of message N, whatever its label."
  (save-excursion
    (goto-char (point-min))
    (search-forward (format "message %d " n))
    (search-forward "[copy]")
    (match-beginning 0)))

(defun vui-rr--edited (n)
  "Return message N with more text before and after its number.
Its [copy] button moves right, and so does the number."
  (vui-fragment (vui-text (format "new message %d edited " n))
                (vui-button "copy")))

(describe "an edit of a stream item in place keeps the positions in it"
  ;; `vui-stream-update-last' and `vui-stream-update' write a new item
  ;; in place of the old one, outside of any render.  Deleting the old
  ;; text dropped every position in it at the item's start: the buffer's
  ;; point, the point of each window showing the buffer and the points
  ;; windows remember for it.  Now they get what a render of an inline
  ;; region gives them.
  (dolist (how '(update-last update))
    (describe (format "with `vui-stream-%s'" how)
      (let ((edit (lambda (stream node n)
                    (if (eq how 'update-last)
                        (vui-stream-update-last stream (vui-rr--edited n))
                      (vui-stream-update node (vui-rr--edited n)))))
            (open (lambda (stream)
                    ;; The edited message is the last one for update-last
                    ;; and a node with one more message after it for update
                    (if (eq how 'update-last)
                        (progn (vui-stream-append stream (vui-rr--message 2))
                               nil)
                      (prog1 (vui-stream-open stream (vui-rr--message 2))
                        (vui-stream-append stream (vui-rr--message 3)))))))

        (it "keeps the buffer's point on its widget"
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-sip*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer "*rr-sip*")
                    (goto-char (vui-rr--copy-button-pos 2))
                    (funcall edit stream node 2)
                    (expect (buffer-substring-no-properties
                             (line-beginning-position) (line-end-position))
                            :to-equal "new message 2 edited [copy]")
                    (expect (point) :to-equal (vui-rr--copy-button-pos 2)))
                (kill-buffer "*rr-sip*")))))

        (it "keeps the point of a window that is not selected"
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-siw*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (vui-rr--with-side-window win "*rr-siw*"
                    (set-window-point win (+ 2 (vui-rr--copy-button-pos 2)))
                    (funcall edit stream node 2)
                    (expect (window-point win)
                            :to-equal (+ 2 (vui-rr--copy-button-pos 2))))
                (kill-buffer "*rr-siw*")))))

        (it "keeps the point a window remembers for the hidden buffer"
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-sih*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer "*rr-sih*")
                    (goto-char (vui-rr--copy-button-pos 2))
                    (switch-to-buffer (get-buffer-create "*rr-sih-other*"))
                    (with-current-buffer "*rr-sih*"
                      (goto-char (point-min))
                      (funcall edit stream node 2))
                    (switch-to-buffer "*rr-sih*")
                    (expect (window-point)
                            :to-equal (vui-rr--copy-button-pos 2)))
                (kill-buffer "*rr-sih*")
                (kill-buffer "*rr-sih-other*")))))

        (it "keeps a position on the item's text on its line and column"
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-sit*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer "*rr-sit*")
                    ;; On the "2" of "message 2": the column is kept, not
                    ;; the text, which moved right
                    (goto-char (- (vui-rr--copy-button-pos 2) 2))
                    (funcall edit stream node 2)
                    (expect (buffer-substring-no-properties
                             (line-beginning-position) (point))
                            :to-equal "new mess"))
                (kill-buffer "*rr-sit*")))))

        (it "leaves alone a position outside the item"
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-sio*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer "*rr-sio*")
                    (goto-char (vui-rr--copy-button-pos 1))
                    (funcall edit stream node 2)
                    (expect (point) :to-equal (vui-rr--copy-button-pos 1)))
                (kill-buffer "*rr-sio*")))))
        (it "keeps a position at the end of the item at its new end"
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-sie*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (save-window-excursion
                    (switch-to-buffer "*rr-sie*")
                    (goto-char (+ 6 (vui-rr--copy-button-pos 2)))
                    (funcall edit stream node 2)
                    (expect (buffer-substring-no-properties
                             (line-beginning-position) (point))
                            :to-equal "new message 2 edited [copy]")
                    (expect (point) :to-equal (line-end-position)))
                (kill-buffer "*rr-sie*")))))

        (it "keeps the point of a window that follows the buffer's point"
          ;; A window left for another one copies its point into the
          ;; buffer's point, so a side window usually has the same one
          (let ((vui-render-delay nil))
            (let* ((pair (vui-rr--mount-chat "*rr-sif*" 2))
                   (stream (cdr pair))
                   (node (funcall open stream)))
              (unwind-protect
                  (vui-rr--with-side-window win "*rr-sif*"
                    (goto-char (vui-rr--copy-button-pos 2))
                    (set-window-point win (point))
                    (funcall edit stream node 2)
                    (expect (point) :to-equal (vui-rr--copy-button-pos 2))
                    (expect (window-point win)
                            :to-equal (vui-rr--copy-button-pos 2)))
                (kill-buffer "*rr-sif*")))))))))

(defun vui-rr--tagged-rows (n tag)
  "Return N lines of text: TAG row 1, TAG row 2, and so on."
  (mapconcat (lambda (i) (format "%s row %d" tag i))
             (number-sequence 1 n) "\n"))

(defun vui-rr--line-start (string)
  "Return the start of the first line holding STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string)
    (pos-bol)))

(vui-defcomponent vui-rr-rows-of (tag rows newline)
  "ROWS lines of text tagged TAG, fifty by default.
With NEWLINE, a newline ends the last one."
  :render (vui-fragment (vui-text (vui-rr--tagged-rows (or rows 50) tag))
                        (when newline (vui-newline))))

(describe "a window that starts in text written again in place"
  ;; A window start is a marker.  Text written again in place, an item
  ;; of a stream or an inline region, dropped it with the old text: to
  ;; the start of the item, or to the end of the region, whose new text
  ;; is written before the old one.  It keeps its line in the text now.
  (it "keeps its line in a stream item"
    (let ((vui-render-delay nil))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-ws*" 1))))
        (unwind-protect
            (save-window-excursion
              (vui-stream-append stream
                                 (vui-text (vui-rr--tagged-rows 50 "a")))
              (switch-to-buffer "*rr-ws*")
              (goto-char (vui-rr--line-start "a row 30"))
              (set-window-start nil (vui-rr--line-start "a row 25"))
              (vui-stream-update-last
               stream (vui-text (vui-rr--tagged-rows 50 "b")))
              (expect (window-start)
                      :to-equal (vui-rr--line-start "b row 25"))
              (expect (point) :to-equal (vui-rr--line-start "b row 30")))
          (kill-buffer "*rr-ws*")))))

  (it "keeps its line in a stream item for a window that is not selected"
    (let ((vui-render-delay nil))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-wsw*" 1))))
        (unwind-protect
            (progn
              (vui-stream-append stream
                                 (vui-text (vui-rr--tagged-rows 50 "a")))
              (vui-rr--with-side-window win "*rr-wsw*"
                (set-window-point win (vui-rr--line-start "a row 30"))
                (set-window-start win (vui-rr--line-start "a row 25"))
                (vui-stream-update-last stream
                                        (vui-text (vui-rr--tagged-rows 50 "b")))
                (expect (window-start win)
                        :to-equal (vui-rr--line-start "b row 25"))))
          (kill-buffer "*rr-wsw*")))))

  (it "keeps the line a window remembers for the hidden buffer"
    (let ((vui-render-delay nil))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-wsh*" 1))))
        (unwind-protect
            (save-window-excursion
              (vui-stream-append stream
                                 (vui-text (vui-rr--tagged-rows 50 "a")))
              (switch-to-buffer "*rr-wsh*")
              (goto-char (vui-rr--line-start "a row 30"))
              (set-window-start nil (vui-rr--line-start "a row 25"))
              (switch-to-buffer (get-buffer-create "*rr-wsh-other*"))
              (vui-stream-update-last
               stream (vui-text (vui-rr--tagged-rows 50 "b")))
              (switch-to-buffer "*rr-wsh*")
              (expect (window-start)
                      :to-equal (vui-rr--line-start "b row 25")))
          (kill-buffer "*rr-wsh*")
          (kill-buffer "*rr-wsh-other*")))))

  (it "keeps a remembered start in the item when the point is after it"
    (let ((vui-render-delay nil))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-wsp*" 1))))
        (unwind-protect
            (save-window-excursion
              (vui-stream-append stream
                                 (vui-text (vui-rr--tagged-rows 50 "a")))
              (switch-to-buffer "*rr-wsp*")
              (set-window-start nil (vui-rr--line-start "a row 45"))
              (goto-char (vui-rr--line-start "status"))
              (switch-to-buffer (get-buffer-create "*rr-wsp-other*"))
              (with-current-buffer "*rr-wsp*"
                (goto-char (point-min))
                (vui-stream-update-last
                 stream (vui-text (vui-rr--tagged-rows 50 "b"))))
              (switch-to-buffer "*rr-wsp*")
              (expect (window-start)
                      :to-equal (vui-rr--line-start "b row 45"))
              (expect (window-point) :to-equal (vui-rr--line-start "status")))
          (kill-buffer "*rr-wsp*")
          (kill-buffer "*rr-wsp-other*")))))

  (it "goes to the last line of an item that got shorter than that"
    (let ((vui-render-delay nil))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-wss*" 1))))
        (unwind-protect
            (save-window-excursion
              (vui-stream-append stream
                                 (vui-text (vui-rr--tagged-rows 50 "a")))
              (switch-to-buffer "*rr-wss*")
              (set-window-start nil (vui-rr--line-start "a row 25"))
              (vui-stream-update-last
               stream (vui-text (vui-rr--tagged-rows 10 "b")))
              (expect (window-start)
                      :to-equal (vui-rr--line-start "b row 10")))
          (kill-buffer "*rr-wss*")))))

  (it "leaves alone a window that starts before the item"
    (let ((vui-render-delay nil))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-wso*" 1))))
        (unwind-protect
            (save-window-excursion
              (vui-stream-append stream
                                 (vui-text (vui-rr--tagged-rows 50 "a")))
              (switch-to-buffer "*rr-wso*")
              (set-window-start nil (vui-rr--line-start "message 0"))
              (vui-stream-update-last
               stream (vui-text (vui-rr--tagged-rows 50 "b")))
              (expect (window-start)
                      :to-equal (vui-rr--line-start "message 0")))
          (kill-buffer "*rr-wso*")))))

  (it "keeps its place in a long line"
    ;; A paragraph is one line, wrapped by the window
    (let ((vui-render-delay nil)
          (para (lambda (tag)
                  (mapconcat (lambda (i) (format "%s%d" tag i))
                             (number-sequence 1 400) " "))))
      (let ((stream (cdr (vui-rr--mount-chat "*rr-wsl*" 1))))
        (unwind-protect
            (save-window-excursion
              (vui-stream-append stream (vui-text (funcall para "a")))
              (switch-to-buffer "*rr-wsl*")
              (let ((offset (- (save-excursion
                                 (goto-char (point-min))
                                 (search-forward " a200 ")
                                 (point))
                               (vui-rr--line-start "a1 a2"))))
                (set-window-start nil (+ (vui-rr--line-start "a1 a2") offset))
                (vui-stream-update-last stream (vui-text (funcall para "b")))
                (expect (- (window-start) (vui-rr--line-start "b1 b2"))
                        :to-equal offset)))
          (kill-buffer "*rr-wsl*")))))

  (it "keeps a window that starts right after an inline region there"
    ;; The region ends with a newline, so the line after it starts where
    ;; the region ends
    (let ((vui-render-delay nil))
      (with-current-buffer (get-buffer-create "*rr-wsa*")
        (insert "HOST\n" (vui-rr--tagged-rows 40 "after"))
        (let ((inst (vui-mount-inline
                     (vui-component 'vui-rr-rows-of :tag "a" :rows 3
                                    :newline t)
                     6)))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-wsa*")
                (set-window-start nil (vui-rr--line-start "after row 1"))
                (vui-update inst '(:tag "b" :rows 8 :newline t))
                (expect (window-start)
                        :to-equal (vui-rr--line-start "after row 1")))
            (kill-buffer "*rr-wsa*"))))))

  (it "goes to the last line of an inline region that got shorter"
    (let ((vui-render-delay nil))
      (with-current-buffer (get-buffer-create "*rr-wsr*")
        (insert "HOST\n" (vui-rr--tagged-rows 40 "after"))
        (let ((inst (vui-mount-inline
                     (vui-component 'vui-rr-rows-of :tag "a" :rows 8
                                    :newline t)
                     6)))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-wsr*")
                (set-window-start nil (vui-rr--line-start "a row 6"))
                (vui-update inst '(:tag "b" :rows 3 :newline t))
                (expect (window-start)
                        :to-equal (vui-rr--line-start "b row 3")))
            (kill-buffer "*rr-wsr*"))))))

  (it "keeps a window that starts where an inline region starts mid-line"
    ;; The first line of the region starts with host text
    (let ((vui-render-delay nil))
      (with-current-buffer (get-buffer-create "*rr-wsm*")
        (insert "HOST: \nTAIL")
        (let ((inst (vui-mount-inline
                     (vui-component 'vui-rr-rows-of :tag "a" :rows 3)
                     7)))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-wsm*")
                (set-window-start nil 7)
                (vui-update inst '(:tag "b" :rows 5))
                (expect (window-start) :to-equal 7))
            (kill-buffer "*rr-wsm*"))))))

  (it "keeps its line in an inline region"
    (let ((vui-render-delay nil))
      (with-current-buffer (get-buffer-create "*rr-wsi*")
        (insert "HOST\n\nTAIL")
        (let ((inst (vui-mount-inline
                     (vui-component 'vui-rr-rows-of :tag "a") 6)))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer "*rr-wsi*")
                (goto-char (vui-rr--line-start "a row 30"))
                (set-window-start nil (vui-rr--line-start "a row 25"))
                (vui-update inst '(:tag "b"))
                (expect (window-start)
                        :to-equal (vui-rr--line-start "b row 25")))
            (kill-buffer "*rr-wsi*")))))))

(vui-defcomponent vui-rr-status (stream spacing first)
  "STREAM above a status line, SPACING blank lines between children.
A head line comes before STREAM, unless FIRST."
  :render (vui-vstack :spacing spacing
                      (unless first (vui-text "head"))
                      (vui-stream stream)
                      (vui-text "status line")))

(vui-defcomponent vui-rr-plain (expanded)
  "Plain text lines, with two more on top of them when EXPANDED."
  :render (apply #'vui-vstack
                 (append (when expanded
                           (list (vui-text "extra 1") (vui-text "extra 2")))
                         (list (vui-text "status line")
                               (vui-text "footer")))))

(describe "a cursor on plain text"
  ;; Plain text has no widget to find again.  After a render that
  ;; rewrites it, the cursor goes back to the nearest line with the same
  ;; text, and to its column there; only when there is none, to its line
  ;; and column in the buffer.
  (it "stays on its line when lines appear above it"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-plain) "*rr-pt*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-pt*")
              (goto-char (vui-rr--line-start "status line"))
              (forward-char 3)
              (vui-update inst '(:expanded t))
              (expect (buffer-substring-no-properties (pos-bol) (point))
                      :to-equal "sta"))
          (kill-buffer "*rr-pt*")))))

  (it "stays on its line when the text of that line changes"
    ;; The old text is on another line: that is not where the cursor was
    (let ((vui-render-delay nil))
      (vui-defcomponent vui-rr-plain-text (content)
        :render (vui-text content))
      (let ((inst (vui-mount (vui-component
                              'vui-rr-plain-text
                              :content "Status: idle\nx\ny\nStatus: idle")
                             "*rr-ptc*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-ptc*")
              (goto-char (+ (point-min) 3))
              (vui-update inst '(:content "Status: busy\nx\ny\nStatus: idle"))
              (expect (line-number-at-pos) :to-equal 1)
              (expect (current-column) :to-equal 3))
          (kill-buffer "*rr-ptc*")))))

  (it "stays on a blank line that gets text while rows come below"
    ;; A line as far from the end as it was is blank too, but the line
    ;; after it is not the one after the cursor's line
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component
                              'vui-rr-plain-text
                              :content "Head\n\nitem\n\nitem2")
                             "*rr-ptl*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-ptl*")
              (goto-char (point-min))
              (forward-line 1)
              (vui-update
               inst '(:content "Head\nLoading\nitem\n\nitem2\nitem3\n"))
              (expect (line-number-at-pos) :to-equal 2))
          (kill-buffer "*rr-ptl*")))))

  (dolist (side '(before after))
    (it (format "lets a hook put a node %s one in an empty stream and edit it"
                side)
      ;; During a render the stream is not written again at once: the
      ;; new node is written in place, so it can be edited
      (let ((vui-render-delay nil)
            (stream (vui-make-stream))
            (anchor nil))
        (vui-defcomponent vui-rr-inserter ()
          :on-mount (let ((new (funcall (if (eq side 'before)
                                            #'vui-stream-before
                                          #'vui-stream-after)
                                        anchor (vui-text "Thinking"))))
                      (vui-stream-append-to new (vui-text "... done")))
          :render (vui-text "control"))
        (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                              :spacing 0)
                               "*rr-pti*"))
              (control nil))
          (unwind-protect
              (progn
                (setq anchor (vui-stream-open stream (vui-text "")))
                (setq control (vui-mount (vui-component 'vui-rr-inserter)
                                         "*rr-pti-control*"))
                (with-current-buffer "*rr-pti*"
                  (expect (buffer-substring-no-properties (point-min)
                                                          (point-max))
                          :to-match "Thinking\\.\\.\\. done")))
            (when control (vui-unmount control))
            (vui-unmount inst)
            (kill-buffer "*rr-pti*")
            (kill-buffer "*rr-pti-control*"))))))

  (it "stays on a blank line of an inline region that gets text"
    ;; The line after the region is blank too
    (with-current-buffer (get-buffer-create "*rr-ptb*")
      (insert "host top\n\nhost bottom")
      (vui-defcomponent vui-rr-plain-lines (content)
        :render (vui-text content))
      (let ((inst (vui-mount-inline
                   (vui-component 'vui-rr-plain-lines :content "r1\n\nr3\n")
                   10)))
        (unwind-protect
            (progn
              (goto-char (point-min))
              (forward-line 2)
              (vui-update inst '(:content "r1\nRESULT\nr3\n"))
              (expect (buffer-substring-no-properties (pos-bol) (pos-eol))
                      :to-equal "RESULT"))
          (kill-buffer "*rr-ptb*")))))

  (it "goes to its line and column when its text is gone"
    (let ((vui-render-delay nil))
      (let ((inst (vui-mount (vui-component 'vui-rr-lines :rows 3) "*rr-pg*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-pg*")
              (goto-char (vui-rr--line-start "line 2-0"))
              (forward-char 4)
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              (expect (buffer-substring-no-properties (pos-bol) (point))
                      :to-equal "line")
              (expect (line-number-at-pos) :to-equal 2))
          (kill-buffer "*rr-pg*")))))

  (it "keeps a node opened on an empty stream written in place after"
    ;; Its first text comes with the tree, the rest in place
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0 :first t)
                             "*rr-pen*")))
        (unwind-protect
            (let ((node (vui-stream-open stream (vui-text ""))))
              (vui-stream-append-to node (vui-text "now"))
              (vui-stream-append-to node (vui-text " more"))
              (vui-stream-update-last stream (vui-text "now more and more"))
              (with-current-buffer "*rr-pen*"
                (expect (buffer-substring-no-properties (point-min) (point-max))
                        :to-equal "now more and more\nstatus line")))
          (vui-unmount inst)
          (kill-buffer "*rr-pen*")))))

  (it "lets a hook write a stream node again while the stream is written"
    ;; The region of the stream is not marked at that moment, and the
    ;; node is written in place
    (let ((vui-render-delay nil)
          (stream (vui-make-stream))
          (node nil)
          (calls 0))
      (vui-defcomponent vui-rr-node-writer ()
        :on-update (when node
                     (setq calls (1+ calls))
                     (vui-stream-update node (vui-text (format "node v%d"
                                                               calls))))
        :render (vui-text "row"))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-pth*")))
        (unwind-protect
            (progn
              (setq node (vui-stream-open stream (vui-text "node v0")))
              (vui-stream-append stream (vui-component 'vui-rr-node-writer))
              (vui-rerender inst)
              (with-current-buffer "*rr-pth*"
                (expect (buffer-substring-no-properties (point-min) (point-max))
                        :to-equal "head\nnode v1\nrow\nstatus line")))
          (vui-unmount inst)
          (kill-buffer "*rr-pth*")))))

  (dolist (shape '((0) (1) (0 first) (1 first)))
    (dolist (how '(append update-last update append-to update-last-node
                          before after))
      (it (format "stays below an empty stream that gets an item (%s, %S)"
                  how shape)
        (let ((vui-render-delay nil)
              (stream (vui-make-stream))
              (node nil))
          (let ((inst (vui-mount (vui-component 'vui-rr-status
                                                :stream stream
                                                :spacing (car shape)
                                                :first (cadr shape))
                                 "*rr-pe*")))
            (unwind-protect
                (save-window-excursion
                  ;; An empty stream: no item, or items that write nothing
                  (pcase how
                    ('update-last (vui-stream-append stream (vui-text "x"))
                                  (vui-stream-update-last stream (vui-text "")))
                    ('update (setq node (vui-stream-open stream (vui-text "x")))
                             (vui-stream-update node (vui-text "")))
                    ((or 'append-to 'update-last-node 'before 'after)
                     (setq node (vui-stream-open stream (vui-text "")))))
                  (switch-to-buffer "*rr-pe*")
                  (goto-char (vui-rr--line-start "status line"))
                  (forward-char 4)
                  (let ((item (vui-text "now")))
                    (pcase how
                      ('append (vui-stream-append stream item))
                      ((or 'update-last 'update-last-node)
                       (vui-stream-update-last stream item))
                      ('update (vui-stream-update node item))
                      ('append-to (vui-stream-append-to node item))
                      ('before (vui-stream-before node item))
                      ('after (vui-stream-after node item))))
                  (expect (buffer-substring-no-properties (pos-bol) (point))
                          :to-equal "stat"))
              (vui-unmount inst)
              (kill-buffer "*rr-pe*"))))))))

(describe "a narrowed buffer"
  ;; Text written in place (an inline region rendered again, a stream
  ;; item) can be outside the narrowing.  It is written where it belongs,
  ;; and the narrowing stays.
  (it "takes an item appended to a stream outside the narrowing"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-nar*")))
        (unwind-protect
            (with-current-buffer "*rr-nar*"
              (vui-stream-append stream (vui-text "one"))
              (narrow-to-region 1 5)
              (vui-stream-append stream (vui-text "two"))
              (vui-stream-update-last stream (vui-text "TWO"))
              (expect (cons (point-min) (point-max)) :to-equal '(1 . 5))
              (widen)
              (expect (buffer-string)
                      :to-equal "head\none\nTWO\nstatus line"))
          (vui-unmount inst)
          (kill-buffer "*rr-nar*")))))

  (it "removes a stream item outside the narrowing"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-narr*")))
        (unwind-protect
            (with-current-buffer "*rr-narr*"
              (vui-stream-append stream (vui-text "one"))
              (let ((node (vui-stream-open stream (vui-text "two"))))
                (narrow-to-region 1 5)
                (vui-stream-remove node))
              (expect (buffer-string) :to-equal "head")
              (widen)
              (expect (buffer-string) :to-equal "head\none\nstatus line"))
          (vui-unmount inst)
          (kill-buffer "*rr-narr*")))))

  (it "keeps the line of a narrowing that starts in a stream item written again"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-narx*")))
        (unwind-protect
            (with-current-buffer "*rr-narx*"
              (vui-stream-append stream (vui-text "a1\na2\na3"))
              (narrow-to-region (vui-rr--line-start "a2") (point-max))
              (vui-stream-update-last stream (vui-text "longer a1\nb2\nb3"))
              (expect (buffer-string) :to-equal "b2\nb3\nstatus line"))
          (vui-unmount inst)
          (kill-buffer "*rr-narx*")))))

  (it "moves a narrowing after a stream item written again with its text"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-nary*")))
        (unwind-protect
            (with-current-buffer "*rr-nary*"
              (vui-stream-append stream (vui-text "one"))
              (narrow-to-region (vui-rr--line-start "status") (point-max))
              (vui-stream-update-last stream (vui-text "ONE\nTWO"))
              (expect (buffer-string) :to-equal "status line"))
          (vui-unmount inst)
          (kill-buffer "*rr-nary*")))))

  (it "takes text added to an item at the end of the narrowing"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-narz*")))
        (unwind-protect
            (with-current-buffer "*rr-narz*"
              (vui-stream-append stream (vui-text "one"))
              (narrow-to-region 1 (save-excursion
                                    (goto-char (vui-rr--line-start "one"))
                                    (pos-eol)))
              (vui-stream-update-last stream (vui-text "one more"))
              (expect (buffer-string) :to-equal "head\none more"))
          (vui-unmount inst)
          (kill-buffer "*rr-narz*")))))

  (it "renders the text after a stream that starts the tree outside it"
    ;; The root render leaves the stream as it is and writes the rest
    (let ((vui-render-delay nil))
      (let* ((pair (vui-rr--mount-chat "*rr-narp*" 2))
             (inst (car pair))
             (stream (cdr pair)))
        (unwind-protect
            (with-current-buffer "*rr-narp*"
              (narrow-to-region (point-min) (save-excursion
                                              (goto-char (point-min))
                                              (pos-eol)))
              (vui-update inst (list :stream stream :label "c"))
              (expect (buffer-string) :to-equal "message 0 [copy]")
              (widen)
              (expect (buffer-substring-no-properties
                       (vui-rr--line-start "status") (point-max))
                      :to-equal "status: c"))
          (kill-buffer "*rr-narp*")))))

  (it "renders the root again in a narrowed buffer and keeps the narrowing"
    (let ((vui-render-delay nil)
          (vui-incremental-render t))
      (let ((inst (vui-mount (vui-component 'vui-rr-lines :rows 4)
                             "*rr-narr2*")))
        (unwind-protect
            (with-current-buffer "*rr-narr2*"
              (narrow-to-region (vui-rr--line-start "line 2-0")
                                (save-excursion
                                  (goto-char (vui-rr--line-start "line 2-0"))
                                  (pos-eol)))
              (let ((vui--current-instance inst))
                (vui-set-state :n 1))
              (expect (buffer-string) :to-equal "line 2-1"))
          (kill-buffer "*rr-narr2*")))))

  (it "sets up a field appended to a stream outside the narrowing"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-narf*")))
        (unwind-protect
            (with-current-buffer "*rr-narf*"
              (vui-stream-append stream (vui-text "one"))
              (narrow-to-region 1 5)
              (vui-stream-append stream (vui-fragment
                                         (vui-text "f: ")
                                         (vui-field :value "abc" :size 6)))
              (widen)
              (goto-char (point-min))
              (search-forward "ab")
              (insert "X")
              (expect (widget-value (widget-field-at (point)))
                      :to-equal "abXc"))
          (vui-unmount inst)
          (kill-buffer "*rr-narf*")))))

  (it "keeps a narrowing on its text when lines appear above it"
    ;; As point stays on its text
    (with-current-buffer (get-buffer-create "*rr-nart*")
      (insert "host\n\ntail")
      (vui-defcomponent vui-rr-nar-text (lines)
        :render (vui-text lines))
      (let ((inst (vui-mount-inline
                   (vui-component 'vui-rr-nar-text :lines "a\nb\nc") 6)))
        (unwind-protect
            (progn
              (narrow-to-region (vui-rr--line-start "c") (point-max))
              (vui-update inst '(:lines "new\na\nb\nc"))
              (expect (buffer-string) :to-equal "c\ntail"))
          (kill-buffer "*rr-nart*")))))

  (it "keeps a narrowing that ends at the end of a line that grows there"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream)))
      (let ((inst (vui-mount (vui-component 'vui-rr-status :stream stream
                                            :spacing 0)
                             "*rr-nare*")))
        (unwind-protect
            (with-current-buffer "*rr-nare*"
              (vui-stream-append stream (vui-text "first"))
              (vui-stream-append stream (vui-text "aaa\nbbb"))
              (narrow-to-region (vui-rr--line-start "aaa")
                                (save-excursion
                                  (goto-char (vui-rr--line-start "aaa"))
                                  (pos-eol)))
              (vui-stream-update-last stream (vui-text "aaa-longer\nbbb"))
              (expect (buffer-string) :to-equal "aaa-longer"))
          (vui-unmount inst)
          (kill-buffer "*rr-nare*")))))

  (it "keeps a narrowing in its own inline region"
    ;; Another region of the same component has the same widgets
    (with-current-buffer (get-buffer-create "*rr-nar2*")
      (insert "top\n\nmiddle\n\nbottom")
      (vui-defcomponent vui-rr-nar-saver (n)
        :render (vui-vstack (vui-button "Save") (vui-text (format "n=%d" n))))
      (let ((a (vui-mount-inline (vui-component 'vui-rr-nar-saver :n 0) 5))
            (b nil))
        (setq b (vui-mount-inline (vui-component 'vui-rr-nar-saver :n 0)
                                  (save-excursion
                                    (goto-char (vui-rr--line-start "middle"))
                                    (forward-line 1)
                                    (point))))
        (unwind-protect
            (let ((line (save-excursion
                          (goto-char (car (vui--inline-bounds b)))
                          (cons (pos-bol) (pos-eol)))))
              (narrow-to-region (car line) (cdr line))
              (vui-update b '(:n 1))
              (expect (buffer-string) :to-equal "[Save]")
              (expect (point-min) :to-equal (car (vui--inline-bounds b))))
          (ignore a)
          (kill-buffer "*rr-nar2*")))))

  (it "keeps a narrowing that ends where an inline region starts"
    (with-current-buffer (get-buffer-create "*rr-nars*")
      (insert "host top\n\nhost tail")
      (vui-defcomponent vui-rr-nar-go (note)
        :render (vui-vstack (when note (vui-text "note"))
                            (vui-button "Go")))
      (let ((inst (vui-mount-inline (vui-component 'vui-rr-nar-go) 10)))
        (unwind-protect
            (progn
              (narrow-to-region 1 10)
              (vui-update inst '(:note t))
              (expect (buffer-string) :to-equal "host top\n"))
          (kill-buffer "*rr-nars*")))))

  (it "keeps a narrowing at the place of an inline region its render unmounts"
    (with-current-buffer (get-buffer-create "*rr-naru*")
      (insert "host top\n\nhost tail")
      (let ((inst nil))
        (vui-defcomponent vui-rr-nar-gone (gone)
          :render (progn
                    (vui-use-effect (gone)
                      (when gone (vui-unmount inst)))
                    (vui-button "Go")))
        (setq inst (vui-mount-inline (vui-component 'vui-rr-nar-gone) 10))
        (unwind-protect
            (progn
              (narrow-to-region 1 (save-excursion (goto-char 10) (pos-eol)))
              (vui-update inst '(:gone t))
              (expect (buffer-string) :to-equal "host top\n"))
          (kill-buffer "*rr-naru*")))))

  (it "renders an inline region again that starts outside the narrowing"
    (with-temp-buffer
      (insert "h1\nh2\n")
      (vui-defcomponent vui-rr-nar-lines (lines)
        :render (vui-text lines))
      (let ((inst (vui-mount-inline
                   (vui-component 'vui-rr-nar-lines :lines "r1\nr2\nr3"))))
        (goto-char (car (vui--inline-bounds inst)))
        (forward-line 2)
        (narrow-to-region (point) (point-max))
        (vui-update inst '(:lines "r1\nr2\nR3"))
        (expect (buffer-string) :to-equal "R3")
        (widen)
        (expect (buffer-string) :to-equal "h1\nh2\nr1\nr2\nR3")))))

(defvar vui-rr--leave-windows nil
  "Windows the hook of `vui-rr-leaver-any' switches to another buffer.")

(defvar vui-rr--leave-how 'switch
  "How `vui-rr-leaver-any' switches: `switch' or `pop' (same window).")

(vui-defcomponent vui-rr-leaver-any ()
  "Switch `vui-rr--leave-windows' to another buffer when unmounted."
  :on-unmount (dolist (window vui-rr--leave-windows)
                (when (window-live-p window)
                  (with-selected-window window
                    (let ((other (get-buffer-create "*rr-leave-other*")))
                      (if (eq vui-rr--leave-how 'pop)
                          (pop-to-buffer-same-window other)
                        (switch-to-buffer other))))))
  :render (vui-text "leaver"))

(vui-defcomponent vui-rr-leaving-any (rows)
  "ROWS rows of buttons; two more on top and no leaver once PHASE."
  :state ((phase nil))
  :render (apply #'vui-vstack
                 (append
                  (when phase (list (vui-button "x1") (vui-button "x2")))
                  (mapcar (lambda (i) (vui-button (format "row%d" i)))
                          (number-sequence 1 rows))
                  (unless phase (list (vui-component 'vui-rr-leaver-any))))))

(describe "a window that leaves the buffer during a render"
  ;; A hook of the render switches the window to another buffer: the
  ;; window records where it was in the buffer at that moment, in the
  ;; middle of the render, when the text was being rewritten.  It goes
  ;; back to its widget when it shows the buffer again.
  (it "comes back to its widget"
    (let ((vui-render-delay nil)
          (side nil))
      (vui-defcomponent vui-rr-leaver ()
        :on-unmount (when (window-live-p side)
                      (with-selected-window side
                        (switch-to-buffer
                         (get-buffer-create "*rr-left-other*"))))
        :render (vui-text "leaver"))
      (vui-defcomponent vui-rr-leaving ()
        :state ((phase nil))
        :render (apply #'vui-vstack
                       (append
                        (list (vui-button "head"))
                        (when phase (list (vui-button "x1") (vui-button "x2")))
                        (list (vui-button "a") (vui-button "target"))
                        (unless phase (list (vui-component 'vui-rr-leaver))))))
      (let ((inst (vui-mount (vui-component 'vui-rr-leaving) "*rr-left*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-left*"
              (setq side win)
              (set-window-point win (vui-rr--button-pos "target"))
              (let ((vui--current-instance inst))
                (vui-set-state :phase t))
              (expect (window-buffer win)
                      :to-be (get-buffer "*rr-left-other*"))
              (with-selected-window win
                (switch-to-buffer "*rr-left*"))
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-left*")
          (kill-buffer "*rr-left-other*")))))

  (it "comes back with its start on the line it had"
    ;; A window that is not selected keeps its own scroll position
    (let ((vui-render-delay nil)
          (side nil))
      (vui-defcomponent vui-rr-leaver-long ()
        :on-unmount (when (window-live-p side)
                      (with-selected-window side
                        (switch-to-buffer
                         (get-buffer-create "*rr-lefts-other*"))))
        :render (vui-text "leaver"))
      (vui-defcomponent vui-rr-leaving-long ()
        :state ((phase nil))
        :render (apply #'vui-vstack
                       (append
                        (when phase (list (vui-button "x1") (vui-button "x2")))
                        (mapcar (lambda (i) (vui-button (format "row%d" i)))
                                (number-sequence 1 60))
                        (unless phase
                          (list (vui-component 'vui-rr-leaver-long))))))
      (let ((inst (vui-mount (vui-component 'vui-rr-leaving-long)
                             "*rr-lefts*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-lefts*"
              (setq side win)
              (set-window-start win (vui-rr--button-pos "row20"))
              (set-window-point win (vui-rr--button-pos "row25"))
              (let ((vui--current-instance inst))
                (vui-set-state :phase t))
              (with-selected-window win
                (switch-to-buffer "*rr-lefts*"))
              (expect (window-start win)
                      :to-equal (vui-rr--button-pos "row18"))
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "row25")))
          (kill-buffer "*rr-lefts*")
          (kill-buffer "*rr-lefts-other*")))))

  (it "comes back with `quit-window' to its widget and its line"
    ;; `pop-to-buffer-same-window' records the place in `quit-restore'
    (let ((vui-render-delay nil)
          (vui-rr--leave-how 'pop))
      (let ((inst (vui-mount (vui-component 'vui-rr-leaving-any :rows 60)
                             "*rr-leaveq*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-leaveq*"
              (setq vui-rr--leave-windows (list win))
              (set-window-start win (vui-rr--button-pos "row20"))
              (set-window-point win (vui-rr--button-pos "row25"))
              (let ((vui--current-instance inst))
                (vui-set-state :phase t))
              (with-selected-window win
                (quit-window))
              (expect (window-buffer win) :to-be (get-buffer "*rr-leaveq*"))
              (expect (window-point win)
                      :to-equal (vui-rr--button-pos "row25"))
              (expect (window-start win)
                      :to-equal (vui-rr--button-pos "row18")))
          (setq vui-rr--leave-windows nil)
          (kill-buffer "*rr-leaveq*")
          (kill-buffer "*rr-leave-other*")))))

  (it "brings each of two windows back to its own widget"
    (let ((vui-render-delay nil)
          (vui-rr--leave-how 'switch))
      (let ((inst (vui-mount (vui-component 'vui-rr-leaving-any :rows 60)
                             "*rr-leave2*")))
        (unwind-protect
            (vui-rr--with-side-window w1 "*rr-leave2*"
              (let ((w2 (split-window w1)))
                (set-window-buffer w2 (current-buffer))
                (setq vui-rr--leave-windows (list w1 w2))
                (set-window-point w1 (vui-rr--button-pos "row10"))
                (set-window-point w2 (vui-rr--button-pos "row40"))
                (let ((vui--current-instance inst))
                  (vui-set-state :phase t))
                (with-selected-window w1 (switch-to-buffer "*rr-leave2*"))
                (with-selected-window w2 (switch-to-buffer "*rr-leave2*"))
                (expect (window-point w1)
                        :to-equal (vui-rr--button-pos "row10"))
                (expect (window-point w2)
                        :to-equal (vui-rr--button-pos "row40"))))
          (setq vui-rr--leave-windows nil)
          (kill-buffer "*rr-leave2*")
          (kill-buffer "*rr-leave-other*")))))

  (it "comes back from the top when the buffer fits in the window"
    (let ((vui-render-delay nil)
          (vui-rr--leave-how 'switch))
      (let ((inst (vui-mount (vui-component 'vui-rr-leaving-any :rows 3)
                             "*rr-leavef*")))
        (unwind-protect
            (vui-rr--with-side-window win "*rr-leavef*"
              (setq vui-rr--leave-windows (list win))
              (set-window-start win (vui-rr--button-pos "row2"))
              (set-window-point win (vui-rr--button-pos "row3"))
              (let ((vui--current-instance inst))
                (vui-set-state :phase t))
              (with-selected-window win
                (switch-to-buffer "*rr-leavef*"))
              (expect (window-start win) :to-equal (point-min)))
          (setq vui-rr--leave-windows nil)
          (kill-buffer "*rr-leavef*")
          (kill-buffer "*rr-leave-other*")))))

  (it "brings the selected window back to its widget"
    ;; Its point is the buffer's point
    (let ((vui-render-delay nil)
          (main nil))
      (vui-defcomponent vui-rr-leaver-selected ()
        :on-unmount (when (window-live-p main)
                      (with-selected-window main
                        (switch-to-buffer
                         (get-buffer-create "*rr-lefsel-other*"))))
        :render (vui-text "leaver"))
      (vui-defcomponent vui-rr-leaving-selected ()
        :state ((phase nil))
        :render (apply #'vui-vstack
                       (append
                        (list (vui-button "head"))
                        (when phase (list (vui-button "x1") (vui-button "x2")))
                        (list (vui-button "a") (vui-button "target"))
                        (unless phase
                          (list (vui-component 'vui-rr-leaver-selected))))))
      (let ((inst (vui-mount (vui-component 'vui-rr-leaving-selected)
                             "*rr-lefsel*")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer "*rr-lefsel*")
              (setq main (selected-window))
              (goto-char (vui-rr--button-pos "target"))
              (let ((vui--current-instance inst))
                (vui-set-state :phase t))
              (expect (window-buffer) :to-be (get-buffer "*rr-lefsel-other*"))
              (switch-to-buffer "*rr-lefsel*")
              (expect (window-point) :to-equal (vui-rr--button-pos "target")))
          (kill-buffer "*rr-lefsel*")
          (kill-buffer "*rr-lefsel-other*")))))

  (it "keeps the point of a window a hook leaves for another one"
    ;; The hook selects another window: the one that was selected still
    ;; shows the buffer, and its point is the buffer's no more
    (let ((vui-render-delay nil)
          (other nil))
      (vui-defcomponent vui-rr-selector ()
        :on-unmount (when (window-live-p other) (select-window other))
        :render (vui-text "selector"))
      (vui-defcomponent vui-rr-selecting ()
        :state ((phase nil))
        :render (apply #'vui-vstack
                       (append
                        (list (vui-button "head"))
                        (when phase (list (vui-button "x1") (vui-button "x2")))
                        (list (vui-button "a") (vui-button "target"))
                        (unless phase
                          (list (vui-component 'vui-rr-selector))))))
      (let ((inst (vui-mount (vui-component 'vui-rr-selecting) "*rr-sel*")))
        (unwind-protect
            (save-window-excursion
              (delete-other-windows)
              (switch-to-buffer "*rr-sel*")
              (let ((main (selected-window)))
                (setq other (split-window main))
                (set-window-buffer other (get-buffer-create "*rr-sel-other*"))
                (goto-char (vui-rr--button-pos "target"))
                (let ((vui--current-instance inst))
                  (vui-set-state :phase t))
                (expect (selected-window) :to-be other)
                (expect (window-point main)
                        :to-equal (with-current-buffer "*rr-sel*"
                                    (vui-rr--button-pos "target")))))
          (kill-buffer "*rr-sel*")
          (kill-buffer "*rr-sel-other*")))))

  (it "keeps the point of a window a hook leaves for another one on the buffer"
    (let ((vui-render-delay nil)
          (other nil))
      (vui-defcomponent vui-rr-selector-same ()
        :on-unmount (when (window-live-p other) (select-window other))
        :render (vui-text "selector"))
      (vui-defcomponent vui-rr-selecting-same ()
        :state ((phase nil))
        :render (apply #'vui-vstack
                       (append
                        (when phase (list (vui-button "x1") (vui-button "x2")))
                        (mapcar (lambda (i) (vui-button (format "row%d" i)))
                                (number-sequence 1 60))
                        (unless phase
                          (list (vui-component 'vui-rr-selector-same))))))
      (let ((inst (vui-mount (vui-component 'vui-rr-selecting-same)
                             "*rr-selsame*")))
        (unwind-protect
            (save-window-excursion
              (delete-other-windows)
              (switch-to-buffer "*rr-selsame*")
              (let ((main (selected-window)))
                (setq other (split-window main))
                (set-window-buffer other (current-buffer))
                (set-window-point other (vui-rr--button-pos "row2"))
                (set-window-start main (vui-rr--button-pos "row30"))
                (goto-char (vui-rr--button-pos "row34"))
                (let ((vui--current-instance inst))
                  (vui-set-state :phase t))
                (expect (selected-window) :to-be other)
                (expect (window-point main)
                        :to-equal (vui-rr--button-pos "row34"))
                (expect (window-start main)
                        :to-equal (vui-rr--button-pos "row30"))
                (expect (window-point other)
                        :to-equal (vui-rr--button-pos "row2"))))
          (kill-buffer "*rr-selsame*")))))

  (it "keeps the start of a window that leaves while an inline region renders"
    (let ((vui-render-delay nil)
          (side nil))
      (vui-defcomponent vui-rr-leaver-inline ()
        :on-unmount (when (window-live-p side)
                      (with-selected-window side
                        (switch-to-buffer
                         (get-buffer-create "*rr-lefti-other*"))))
        :render (vui-text "leaver"))
      (vui-defcomponent vui-rr-leaving-inline ()
        :state ((phase nil))
        :render (apply #'vui-vstack
                       (append
                        (when phase (list (vui-button "x1") (vui-button "x2")))
                        (mapcar (lambda (i) (vui-button (format "row%d" i)))
                                (number-sequence 1 60))
                        (unless phase
                          (list (vui-component 'vui-rr-leaver-inline))))))
      (with-current-buffer (get-buffer-create "*rr-lefti*")
        (insert "host\n")
        (let ((inst (vui-mount-inline
                     (vui-component 'vui-rr-leaving-inline) (point-max))))
          (unwind-protect
              (vui-rr--with-side-window win "*rr-lefti*"
                (setq side win)
                (set-window-start win (vui-rr--button-pos "row20"))
                (set-window-point win (vui-rr--button-pos "row25"))
                (let ((vui--current-instance inst))
                  (vui-set-state :phase t))
                (with-selected-window win
                  (switch-to-buffer "*rr-lefti*"))
                (expect (window-point win)
                        :to-equal (vui-rr--button-pos "row25"))
                (expect (window-start win)
                        :to-equal (vui-rr--button-pos "row18")))
            (kill-buffer "*rr-lefti*")
            (kill-buffer "*rr-lefti-other*")))))))

(describe "re-render and the undo list"
  ;; A render is not the user's edit.  Recording it would also copy the
  ;; whole erased buffer, text properties included, into undo, which is
  ;; most of the garbage a large re-render makes.
  (it "records nothing in the undo list while re-rendering a mounted buffer"
    (vui-defcomponent vui-rr-undo-probe (n)
      :render (apply #'vui-vstack
                     (mapcar (lambda (i) (vui-text (format "row %d" i) :face 'bold))
                             (number-sequence 1 n))))
    (let* ((buf (get-buffer-create "*vui-rr-undo*"))
           (inst (vui-mount (vui-component 'vui-rr-undo-probe :n 200) buf))
           (peak 0))
      (unwind-protect
          (progn
            (with-current-buffer buf (buffer-enable-undo))
            ;; erase-buffer is where the copy would be made; sample the
            ;; undo list right after it, before widget-setup wipes it
            (cl-letf* ((real (symbol-function 'erase-buffer))
                       ((symbol-function 'erase-buffer)
                        (lambda ()
                          (funcall real)
                          (setq peak (max peak (if (listp buffer-undo-list)
                                                   (length buffer-undo-list)
                                                 0))))))
              (vui-rerender inst))
            (expect peak :to-equal 0))
        (vui-unmount inst)
        (kill-buffer buf))))

  (it "leaves the undo list of the buffer to the edits of the user"
    ;; `widget-setup' clears the list at the end of a render.  The edits
    ;; from before the render move with the text instead (see
    ;; vui-undo-test.el)
    (vui-defcomponent vui-rr-undo-probe3 ()
      :render (vui-vstack (vui-text "a") (vui-field :value "" :size 4)))
    (let* ((buf (get-buffer-create "*vui-rr-undo3*"))
           (inst (vui-mount (vui-component 'vui-rr-undo-probe3) buf)))
      (unwind-protect
          (with-current-buffer buf
            (buffer-enable-undo)
            (setq buffer-undo-list (list (cons 1 2) nil))
            (vui-rerender inst)
            (expect buffer-undo-list :to-equal '((1 . 2) nil)))
        (vui-unmount inst)
        (kill-buffer buf))))

  (it "records nothing in the undo list on the initial mount render"
    (vui-defcomponent vui-rr-undo-probe2 (n)
      :render (apply #'vui-vstack
                     (mapcar (lambda (i) (vui-text (format "row %d" i)))
                             (number-sequence 1 n))))
    (let* ((buf (get-buffer-create "*vui-rr-undo2*"))
           (peak 0)
           inst)
      (unwind-protect
          (progn
            (with-current-buffer buf (buffer-enable-undo))
            (cl-letf* ((real (symbol-function 'widget-setup))
                       ((symbol-function 'widget-setup)
                        (lambda ()
                          ;; sample just before the clear
                          (setq peak (max peak (if (listp buffer-undo-list)
                                                   (length buffer-undo-list)
                                                 0)))
                          (funcall real))))
              (setq inst (vui-mount (vui-component 'vui-rr-undo-probe2 :n 200) buf)))
            (expect peak :to-equal 0))
        (when inst (vui-unmount inst))
        (kill-buffer buf)))))

;;; A root that renders nothing

(defvar vui-rr-gone nil
  "Ids of the `vui-rr-gone-row' instances unmounted so far.")

(vui-defcomponent vui-rr-gone-row (id)
  "A line showing ID that records its unmount in `vui-rr-gone'."
  :on-unmount (push id vui-rr-gone)
  :render (vui-text (format "row %s" id)))

(vui-defcomponent vui-rr-maybe (show tree)
  "The vtree TREE returns when SHOW, and nothing otherwise.
TREE is a function of no arguments, called on each render that shows it."
  :render (when show (funcall tree)))

(defmacro vui-rr--with-maybe (inst tree &rest body)
  "Mount `vui-rr-maybe' showing TREE, run BODY in its buffer, clean up.
INST is bound to the root instance; BODY shows and hides the tree with
`vui-rr--show'.  The root is rendered once more before BODY: the mount
leaves no render record, the first re-render writes one."
  (declare (indent 2))
  `(let* ((vui-render-delay nil)
          (vui-rr-gone nil)
          (,inst (vui-mount (vui-component 'vui-rr-maybe :show t :tree ,tree)
                            "*rr-maybe*")))
     (unwind-protect
         (with-current-buffer "*rr-maybe*"
           (vui-rerender ,inst)
           ,@body)
       (kill-buffer "*rr-maybe*"))))

(defun vui-rr--show (inst show)
  "Re-render INST, a `vui-rr-maybe' root, with SHOW and the same tree."
  (vui-update inst (list :show show
                         :tree (plist-get (vui-instance-props inst) :tree))))

(defun vui-rr--widget-overlays ()
  "Return the overlays of widgets and placeholders in the current buffer."
  (seq-filter (lambda (ov)
                (or (overlay-get ov 'button) (overlay-get ov 'widget)
                    (overlay-get ov 'field) (overlay-get ov 'vui-placeholder)))
              (overlays-in (point-min) (point-max))))

(defun vui-rr--rows (&rest ids)
  "Return a vstack of keyed `vui-rr-gone-row' components, one per id in IDS."
  (apply #'vui-vstack
         (mapcar (lambda (id) (vui-component 'vui-rr-gone-row :key id :id id))
                 ids)))

(describe "a root that renders nothing"
  ;; The root commit owns the whole buffer, so it has to clear what the
  ;; last render wrote when the new tree is nil.  With
  ;; `vui-incremental-render' on, the shapes below leave each kind of
  ;; render record behind (wholesale, content, components, stream-tail),
  ;; and the next tree must be built from an empty buffer, not patched
  ;; against text that is gone.
  (dolist (flag '(nil t))
    (describe (format "with `vui-incremental-render' %s" flag)
      (it "empties the buffer"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda () (vui-text "hello"))
            (expect (vui-instance-render-record inst) :not :to-be nil)
            (vui-rr--show inst nil)
            (expect (buffer-string) :to-equal "")
            (expect (vui-instance-render-record inst) :to-be nil))))

      (it "empties the buffer of a list of text"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda () (vui-vstack (vui-text "a")
                                                          (vui-text "b")))
            (vui-rr--show inst nil)
            (expect (buffer-string) :to-equal ""))))

      (it "removes the text of its child components and unmounts them"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda () (vui-rr--rows "a" "b"))
            (expect (buffer-string) :to-equal "row a\nrow b")
            (vui-rr--show inst nil)
            (expect (buffer-string) :to-equal "")
            (expect (sort (copy-sequence vui-rr-gone) #'string<)
                    :to-equal '("a" "b"))
            (expect (vui-instance-children inst) :to-be nil))))

      (it "forgets its fields and removes the overlays of its widgets"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda ()
                                     (vui-vstack
                                      (vui-field :key 'name :value "x" :size 4)
                                      (vui-field :key 'note :value ""
                                                 :placeholder "note" :size 6)
                                      (vui-button "go")))
            (expect (vui-field-value 'name) :to-equal "x")
            (expect (vui-rr--widget-overlays) :not :to-be nil)
            ;; point is on a widget that goes away; the render must not
            ;; signal
            (goto-char (vui-rr--button-pos "go"))
            (vui-rr--show inst nil)
            (expect (buffer-string) :to-equal "")
            (expect widget-field-list :to-be nil)
            (expect (vui-field-value 'name) :to-be nil)
            (expect (vui-rr--widget-overlays) :to-be nil))))

      (it "releases the header line when its sticky table goes"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda ()
                                     (vui-table :sticky-header t
                                                :columns '((:header "H"))
                                                :rows '(("x") ("y"))))
            (expect (vui--sticky-live-p) :to-be-truthy)
            (vui-rr--show inst nil)
            (expect (vui--sticky-live-p) :to-be nil)
            ;; a header line of its own, which the table replaces and
            ;; which is not nil, so putting it back is not clearing it
            (setq header-line-format "mine")
            (vui-rr--show inst t)
            (expect (vui--sticky-live-p) :to-be-truthy)
            (vui-rr--show inst nil)
            (expect (vui--sticky-live-p) :to-be nil) (expect header-line-format :to-equal "mine")
            (expect (local-variable-p (quote vui--sticky-registry)) :to-be nil))))

      (it "builds the tree it shows again from an empty buffer"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda () (vui-vstack (vui-text "a")
                                                          (vui-text "b")))
            (vui-rr--show inst nil)
            (vui-rr--show inst t)
            (expect (buffer-string) :to-equal "a\nb")
            ;; and renders the next tree from there (a patch with the flag on)
            (vui-update inst (list :show t
                                   :tree (lambda () (vui-vstack (vui-text "a")
                                                                (vui-text "c")))))
            (expect (buffer-string) :to-equal "a\nc"))))

      (it "shows the same tree object again after showing nothing"
        ;; The tree it shows again is `eq' to the one of the last commit
        ;; that wrote text, which a stale record takes for a tree the
        ;; buffer already shows.
        (let ((vui-incremental-render flag)
              (tree (vui-vstack (vui-text "a") (vui-text "b"))))
          (vui-rr--with-maybe inst (lambda () tree)
            (vui-rr--show inst nil)
            (vui-rr--show inst t)
            (expect (buffer-string) :to-equal "a\nb"))))

      (it "mounts its child components again with their text"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda () (vui-rr--rows "a" "b"))
            (vui-rr--show inst nil)
            (setq vui-rr-gone nil)
            (vui-rr--show inst t)
            (expect (buffer-string) :to-equal "row a\nrow b")
            (expect (length (vui-instance-children inst)) :to-equal 2)
            ;; the next render of the list finds the components where they are
            (vui-update inst (list :show t
                                   :tree (lambda () (vui-rr--rows "a" "c"))))
            (expect (buffer-string) :to-equal "row a\nrow c")
            (expect vui-rr-gone :to-equal '("b")))))

      (it "brings back its fields, which take edits again"
        (let ((vui-incremental-render flag))
          (vui-rr--with-maybe inst (lambda ()
                                     (vui-vstack
                                      (vui-text "top")
                                      (vui-field :key 'name :value "x" :size 4)))
            (vui-rr--show inst nil)
            (vui-rr--show inst t)
            (expect (buffer-string) :to-equal "top\nx   ")
            (expect (length widget-field-list) :to-equal 1)
            (goto-char (point-max))
            (search-backward "x")
            (forward-char 1)
            (insert "y")
            (expect (vui-field-value 'name) :to-equal "xy"))))

      (it "brings back a stream with the items appended while it showed nothing"
        (let* ((vui-incremental-render flag)
               (stream (vui-make-stream))
               (tree (lambda () (vui-vstack (vui-stream stream)
                                            (vui-text "status")))))
          (vui-rr--with-maybe inst tree
            (vui-stream-append stream (vui-text "m0"))
            (vui-stream-append stream (vui-text "m1"))
            ;; the next render patches around the live stream
            (vui-rr--show inst t)
            (expect (buffer-string) :to-equal "m0\nm1\nstatus")
            (vui-rr--show inst nil)
            (expect (buffer-string) :to-equal "")
            (vui-stream-append stream (vui-text "m2"))
            (expect (buffer-string) :to-equal "")
            (vui-rr--show inst t)
            (expect (buffer-string) :to-equal "m0\nm1\nm2\nstatus")
            (vui-stream-append stream (vui-text "m3"))
            (expect (buffer-string) :to-equal "m0\nm1\nm2\nm3\nstatus"))))))

  (it "empties its region when it is mounted inline"
    ;; An inline root deletes its region before every render, so it did
    ;; not depend on the root commit for this.
    (let ((vui-render-delay nil)
          (vui-rr-gone nil))
      (with-temp-buffer
        (insert "HEAD\nTAIL\n")
        (let ((inst (vui-mount-inline
                     (vui-component
                      'vui-rr-maybe :show t
                      :tree (lambda ()
                              (vui-vstack
                               (vui-field :key 'name :value "x" :size 4)
                               (vui-rr--rows "a"))))
                     6)))
          (expect (buffer-string) :to-equal "HEAD\nx   \nrow aTAIL\n")
          (vui-rr--show inst nil)
          (expect (buffer-string) :to-equal "HEAD\nTAIL\n")
          (expect widget-field-list :to-be nil)
          (expect vui-rr-gone :to-equal '("a"))
          (vui-unmount inst))))))

(describe "the mark after a re-render"
  (vui-defcomponent mark-app (n)
    :render (vui-vstack (vui-text "alpha") (vui-text "beta gamma")
                        (vui-text (format "tick %s" n))))
  (vui-defcomponent mark-moving-app (n)
    :render (vui-vstack (vui-text (make-string n ?x))
                        (vui-button "one") (vui-button "two")))

  (it "stays on its text, and the region stays active"
    (let ((instance (save-window-excursion
                      (vui-mount (vui-component 'mark-app :n 1)
                                 "*test-mark*")))
          (transient-mark-mode t))
      (unwind-protect
          (with-current-buffer "*test-mark*"
            (goto-char (point-min))
            (search-forward "gamma")
            (set-mark (match-beginning 0))
            (vui-set-props instance :n 20)
            (expect (region-active-p) :to-be-truthy)
            (expect (buffer-substring-no-properties (mark) (point))
                    :to-equal "gamma"))
        (kill-buffer "*test-mark*"))))

  (it "goes with the widget it was on"
    (let ((instance (save-window-excursion
                      (vui-mount (vui-component 'mark-moving-app :n 1)
                                 "*test-mark*"))))
      (unwind-protect
          (with-current-buffer "*test-mark*"
            (goto-char (point-min))
            (search-forward "two")
            (set-marker (mark-marker) (match-beginning 0))
            (vui-set-props instance :n 9)
            (goto-char (mark t))
            (expect (looking-at "two") :to-be-truthy))
        (kill-buffer "*test-mark*"))))

  (it "is not set where there was none"
    (let ((instance (save-window-excursion
                      (vui-mount (vui-component 'mark-app :n 1)
                                 "*test-mark*"))))
      (unwind-protect
          (with-current-buffer "*test-mark*"
            (vui-set-props instance :n 2)
            (expect (mark t) :to-be nil))
        (kill-buffer "*test-mark*"))))

  (it "stays in an inline region, and in the text around it"
    (with-current-buffer (get-buffer-create "*test-mark*")
      (unwind-protect
          (progn
            (insert "head\n\ntail")
            (let ((instance (vui-mount-inline (vui-component 'mark-app :n 1)
                                              6)))
              (goto-char (point-min))
              (search-forward "gamma")
              (set-marker (mark-marker) (match-beginning 0))
              (vui-set-props instance :n 20)
              (goto-char (mark t))
              (expect (looking-at "gamma") :to-be-truthy)
              (search-forward "tail")
              (set-marker (mark-marker) (match-beginning 0))
              (vui-set-props instance :n 3)
              (goto-char (mark t))
              (expect (looking-at "tail") :to-be-truthy)))
        (kill-buffer "*test-mark*"))))

  (it "stays in a stream item that is written again"
    (let ((stream (vui-make-stream)))
      (vui-defcomponent mark-stream-app ()
        :render (vui-vstack (vui-stream stream) (vui-text "end")))
      (save-window-excursion
        (vui-mount (vui-component 'mark-stream-app) "*test-mark*"))
      (unwind-protect
          (with-current-buffer "*test-mark*"
            (vui-stream-append stream (vui-text "first line\nsecond"))
            (goto-char (point-min))
            (search-forward "line")
            (set-marker (mark-marker) (match-beginning 0))
            (vui-stream-update-last stream (vui-text "first line\nSECOND!"))
            (goto-char (mark t))
            (expect (looking-at "line") :to-be-truthy))
        (kill-buffer "*test-mark*")))))

(provide 'vui-rerender-test)
;;; vui-rerender-test.el ends here
