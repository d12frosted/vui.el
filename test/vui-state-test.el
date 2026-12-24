;;; vui-state-test.el --- State management tests for vui.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.

;;; Commentary:

;; Tests for vui.el state management: set-state, batch, flush-sync, should-update, memo.

;;; Code:

(require 'buttercup)
(require 'vui)
(require 'vui-test-helpers)

;; Helper to click buttons (button.el text buttons)
(defun vui-test--click-button-at (pos)
  "Invoke the text button at POS."
  (let ((button (button-at pos)))
    (when button
      (button-activate button))))

(describe "vui-set-state functional updates"
  (it "accepts function as value"
    (vui-defcomponent fn-update-test ()
      :state ((count 0))
      :render (vui-button "Inc" :on-click (lambda () (vui-set-state :count #'1+))))
    (let ((instance (vui-mount (vui-component 'fn-update-test) "*test-fn*")))
      (unwind-protect
          (progn
            (expect (plist-get (vui-instance-state instance) :count) :to-equal 0)
            (with-current-buffer "*test-fn*"
              (vui-test--click-button-at (point-min))
              (vui-test--click-button-at (point-min))
              (vui-test--click-button-at (point-min)))
            (expect (plist-get (vui-instance-state instance) :count) :to-equal 3))
        (kill-buffer "*test-fn*"))))

  (it "functional update receives current value"
    (vui-defcomponent fn-transform-test ()
      :state ((items '("a" "b")))
      :render (vui-button "Add"
                :on-click (lambda ()
                            (vui-set-state :items (lambda (old) (cons "new" old))))))
    (let ((instance (vui-mount (vui-component 'fn-transform-test) "*test-fn2*")))
      (unwind-protect
          (progn
            (expect (plist-get (vui-instance-state instance) :items)
                    :to-equal '("a" "b"))
            (with-current-buffer "*test-fn2*"
              (vui-test--click-button-at (point-min)))
            (expect (plist-get (vui-instance-state instance) :items)
                    :to-equal '("new" "a" "b")))
        (kill-buffer "*test-fn2*"))))

  (it "handles non-function values normally"
    (vui-defcomponent mixed-update-test ()
      :state ((value 10))
      :render (vui-hstack
               (vui-button "Set" :on-click (lambda () (vui-set-state :value 42)))
               (vui-button "Inc" :on-click (lambda () (vui-set-state :value #'1+)))))
    (let ((instance (vui-mount (vui-component 'mixed-update-test) "*test-fn3*")))
      (unwind-protect
          (with-current-buffer "*test-fn3*"
            ;; Click Set button (sets to 42)
            (goto-char (point-min))
            (search-forward "[Set]")
            (vui-test--click-button-at (match-beginning 0))
            (expect (plist-get (vui-instance-state instance) :value) :to-equal 42)
            ;; Click Inc button (increments using function)
            (goto-char (point-min))
            (search-forward "[Inc]")
            (vui-test--click-button-at (match-beginning 0))
            (expect (plist-get (vui-instance-state instance) :value) :to-equal 43))
        (kill-buffer "*test-fn3*"))))

  (it "avoids stale closure issue with functional update"
    ;; This demonstrates why functional updates are important:
    ;; Without them, closures capture stale values
    (vui-defcomponent stale-closure-test ()
      :state ((count 0))
      :render
      (progn
        ;; Use functional update to avoid stale closure
        (vui-button "Safe Inc" :on-click (lambda () (vui-set-state :count #'1+)))))
    (let ((instance (vui-mount (vui-component 'stale-closure-test) "*test-fn4*")))
      (unwind-protect
          (with-current-buffer "*test-fn4*"
            ;; Rapid clicks - all should increment properly with functional update
            (dotimes (_ 5)
              (vui-test--click-button-at (point-min)))
            (expect (plist-get (vui-instance-state instance) :count) :to-equal 5))
        (kill-buffer "*test-fn4*")))))

(describe "vui-set-state value vs updater disambiguation"
  ;; A functional update is a callable that takes the current value.  A value
  ;; that is `functionp' but cannot be called with one argument - e.g. a data
  ;; symbol like `cons', or `all' which became a builtin in Emacs 31 - must be
  ;; stored as data, not mistaken for an updater and called.
  (it "stores an fbound multi-argument symbol as data"
    (vui-defcomponent ss-data-symbol ()
      :state ((v nil))
      :render (vui-text "x"))
    (let ((instance (vui-mount (vui-component 'ss-data-symbol) "*ss-ds*")))
      (unwind-protect
          (let ((vui--current-instance instance))
            ;; `cons' is fboundp and needs two args; before the fix this
            ;; signalled (wrong-number-of-arguments cons 1)
            (vui-set-state :v 'cons)
            (expect (plist-get (vui-instance-state instance) :v) :to-equal 'cons))
        (kill-buffer "*ss-ds*"))))

  (it "still applies a one-argument function as a functional update"
    (vui-defcomponent ss-fn-update ()
      :state ((n 10))
      :render (vui-text "x"))
    (let ((instance (vui-mount (vui-component 'ss-fn-update) "*ss-fn*")))
      (unwind-protect
          (let ((vui--current-instance instance))
            (vui-set-state :n #'1+)
            (expect (plist-get (vui-instance-state instance) :n) :to-equal 11)
            (vui-set-state :n (lambda (old) (* old 2)))
            (expect (plist-get (vui-instance-state instance) :n) :to-equal 22))
        (kill-buffer "*ss-fn*")))))

(describe "vui-batch"
  (it "batches multiple state updates into single render"
    (let ((vui-render-delay nil)  ; Disable idle rendering
          (render-count 0))
      (vui-defcomponent batch-test ()
        :state ((a 0) (b 0))
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (format "a=%d b=%d" a b))))
      (let ((instance (vui-mount (vui-component 'batch-test) "*test-batch*")))
        (unwind-protect
            (progn
              ;; Initial render
              (expect render-count :to-equal 1)
              ;; Batch multiple updates
              (with-current-buffer "*test-batch*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-batch
                   (vui-set-state :a 1)
                   (vui-set-state :b 2))))
              ;; Should only have one additional render (total 2)
              (expect render-count :to-equal 2)
              (expect (with-current-buffer "*test-batch*" (buffer-string))
                      :to-equal "a=1 b=2"))
          (kill-buffer "*test-batch*")))))

  (it "handles nested batches correctly"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent nested-batch-test ()
        :state ((x 0))
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (number-to-string x))))
      (let ((instance (vui-mount (vui-component 'nested-batch-test) "*test-nested-batch*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              (with-current-buffer "*test-nested-batch*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-batch
                   (vui-set-state :x 1)
                   (vui-batch
                    (vui-set-state :x 2))
                   (vui-set-state :x 3))))
              ;; Only one render at the end of outermost batch
              (expect render-count :to-equal 2)
              (expect (with-current-buffer "*test-nested-batch*" (buffer-string))
                      :to-equal "3"))
          (kill-buffer "*test-nested-batch*")))))

  (it "does not render if no state changes"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent no-change-batch ()
        :state ((val 0))
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text "OK")))
      (let ((instance (vui-mount (vui-component 'no-change-batch) "*test-no-change*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              ;; Empty batch - no state changes
              (vui-batch)
              ;; Should not trigger re-render
              (expect render-count :to-equal 1))
          (kill-buffer "*test-no-change*"))))))

(vui-defcomponent batch-ready-on-mount ()
  :state ((ready nil))
  :on-mount (vui-set-state :ready t)
  :render (vui-text (if ready "ready" "not-ready")))

(vui-defcomponent batch-ready-by-effect ()
  :state ((ready nil))
  :render (progn
            (vui-use-effect ()
              (vui-set-state :ready t))
            (vui-text (if ready "ready" "not-ready"))))

(vui-defcomponent batch-counter (name)
  :state ((n 0))
  :render (vui-text (format "%s%d" name n)))

(describe "vui-batch and the trees it renders"
  ;; Each tree that a state change in the batch asks to render renders
  ;; once at its end, not only the tree of the code that started it
  (dolist (component '(batch-ready-on-mount batch-ready-by-effect))
    (it (format "renders a tree mounted in it (%s)" component)
      (let ((vui-render-delay nil))
        (unwind-protect
            (progn
              (vui-batch
                (vui-mount (vui-component component) "*test-batch-mount*"))
              (expect (with-current-buffer "*test-batch-mount*"
                        (buffer-string))
                      :to-equal "ready"))
          (kill-buffer "*test-batch-mount*")))))

  (it "renders a tree mounted in it with a render delay"
    (let ((vui-render-delay 0.01))
      (unwind-protect
          (progn
            (vui-batch
              (vui-mount (vui-component 'batch-ready-on-mount)
                         "*test-batch-mount*"))
            (vui-test--wait-for-render (vui-get-instance "*test-batch-mount*"))
            (expect (with-current-buffer "*test-batch-mount*"
                      (buffer-string))
                    :to-equal "ready"))
        (kill-buffer "*test-batch-mount*"))))

  (it "renders a tree that a handler of another tree mounts in it"
    (let ((vui-render-delay nil))
      (vui-defcomponent batch-mounting-button ()
        :render (vui-button "go"
                  :on-click (lambda ()
                              (vui-batch
                                (vui-mount (vui-component 'batch-ready-on-mount)
                                           "*test-batch-mount*")))))
      (save-window-excursion
        (vui-mount (vui-component 'batch-mounting-button) "*test-batch-button*"))
      (unwind-protect
          (progn
            (with-current-buffer "*test-batch-button*"
              (save-window-excursion
                (push-button (point-min))))
            (expect (with-current-buffer "*test-batch-mount*" (buffer-string))
                    :to-equal "ready"))
        (kill-buffer "*test-batch-button*")
        (when (get-buffer "*test-batch-mount*")
          (kill-buffer "*test-batch-mount*")))))

  (it "renders each tree whose state it changes"
    (let ((vui-render-delay nil))
      (let ((a (vui-mount (vui-component 'batch-counter :name "a")
                          "*test-batch-a*"))
            (b (vui-mount (vui-component 'batch-counter :name "b")
                          "*test-batch-b*")))
        (unwind-protect
            (progn
              (with-current-buffer "*test-batch-a*"
                (vui-batch
                  (let ((vui--current-instance a))
                    (vui-set-state :n 1))
                  (with-current-buffer "*test-batch-b*"
                    (let ((vui--current-instance b))
                      (vui-set-state :n 1)))))
              (expect (with-current-buffer "*test-batch-a*" (buffer-string))
                      :to-equal "a1")
              (expect (with-current-buffer "*test-batch-b*" (buffer-string))
                      :to-equal "b1"))
          (kill-buffer "*test-batch-a*")
          (kill-buffer "*test-batch-b*")))))

  (it "renders each tree once, in the order they asked"
    (let ((vui-render-delay nil)
          (renders nil))
      (vui-defcomponent batch-logged (name)
        :state ((n 0))
        :render (progn (push name renders)
                       (vui-text (format "%s%d" name n))))
      (let ((a (vui-mount (vui-component 'batch-logged :name "a")
                          "*test-batch-a*"))
            (b (vui-mount (vui-component 'batch-logged :name "b")
                          "*test-batch-b*")))
        (unwind-protect
            (cl-flet ((set (instance value)
                        (with-current-buffer (vui-instance-buffer instance)
                          (let ((vui--current-instance instance))
                            (vui-set-state :n value)))))
              (setq renders nil)
              (vui-batch (set b 1) (set a 1) (set b 2))
              (expect (reverse renders) :to-equal '("b" "a")))
          (kill-buffer "*test-batch-a*")
          (kill-buffer "*test-batch-b*")))))

  (it "leaves alone a tree unmounted in it"
    (let ((vui-render-delay nil)
          (renders 0))
      (vui-defcomponent batch-counted ()
        :state ((n 0))
        :render (progn (cl-incf renders) (vui-text (format "%d" n))))
      (let ((a (vui-mount (vui-component 'batch-counted) "*test-batch-a*")))
        (unwind-protect
            (with-current-buffer "*test-batch-a*"
              (setq renders 0)
              (vui-batch
                (let ((vui--current-instance a))
                  (vui-set-state :n 1))
                (vui-unmount "*test-batch-a*"))
              (expect renders :to-equal 0))
          (kill-buffer "*test-batch-a*")))))

  (it "renders the other trees when the render of one signals"
    (let ((vui-render-delay nil))
      (vui-defcomponent batch-failing ()
        :state ((n 0))
        :render (if (> n 0) (error "Boom") (vui-text "ok")))
      (let ((x (vui-mount (vui-component 'batch-failing) "*test-batch-a*"))
            (b (vui-mount (vui-component 'batch-counter :name "b")
                          "*test-batch-b*")))
        (unwind-protect
            (cl-flet ((set (instance)
                        (with-current-buffer (vui-instance-buffer instance)
                          (let ((vui--current-instance instance))
                            (vui-set-state :n 1)))))
              (expect (vui-batch (set x) (set b)) :to-throw 'error)
              (expect (with-current-buffer "*test-batch-b*" (buffer-string))
                      :to-equal "b1")
              (expect vui--batch-roots :to-be nil))
          (kill-buffer "*test-batch-a*")
          (kill-buffer "*test-batch-b*"))))))

(describe "vui-flush-sync"
  (it "forces immediate render"
    (let ((vui-render-delay 10)  ; Long delay
          (render-count 0))
      (vui-defcomponent flush-test ()
        :state ((val 0))
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (number-to-string val))))
      (let ((instance (vui-mount (vui-component 'flush-test) "*test-flush*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              ;; Change state (would be deferred)
              (with-current-buffer "*test-flush*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :val 42)))
              ;; Timer scheduled but not fired yet
              ;; Force sync render
              (let ((vui--root-instance instance))
                (vui-flush-sync))
              ;; Should have rendered
              (expect render-count :to-equal 2)
              (expect (with-current-buffer "*test-flush*" (buffer-string))
                      :to-equal "42"))
          (kill-buffer "*test-flush*"))))))

(describe "deferred rendering across buffers"
  (it "does not cancel pending renders in other buffers"
    (let ((vui-render-delay 0.01))
      (vui-defcomponent multi-buffer-tick (name)
        :state ((n 0))
        :render (vui-text (format "%s:%d" name n)))
      (let ((instance-a (vui-mount (vui-component 'multi-buffer-tick :name "A")
                                   "*test-defer-a*"))
            (instance-b (vui-mount (vui-component 'multi-buffer-tick :name "B")
                                   "*test-defer-b*")))
        (unwind-protect
            (progn
              ;; Update both buffers within the same delay window
              (with-current-buffer "*test-defer-a*"
                (let ((vui--current-instance instance-a))
                  (vui-set-state :n 1)))
              (with-current-buffer "*test-defer-b*"
                (let ((vui--current-instance instance-b))
                  (vui-set-state :n 1)))
              ;; Let both timers fire
              (vui-test--wait-for-timers 0.05)
              (expect (with-current-buffer "*test-defer-a*" (buffer-string))
                      :to-equal "A:1")
              (expect (with-current-buffer "*test-defer-b*" (buffer-string))
                      :to-equal "B:1"))
          (kill-buffer "*test-defer-a*")
          (kill-buffer "*test-defer-b*")))))

  (it "flush-sync does not cancel pending renders in other buffers"
    (let ((vui-render-delay 0.01))
      (vui-defcomponent flush-other-tick (name)
        :state ((n 0))
        :render (vui-text (format "%s:%d" name n)))
      (let ((instance-a (vui-mount (vui-component 'flush-other-tick :name "A")
                                   "*test-flush-a*"))
            (instance-b (vui-mount (vui-component 'flush-other-tick :name "B")
                                   "*test-flush-b*")))
        (unwind-protect
            (progn
              (with-current-buffer "*test-flush-a*"
                (let ((vui--current-instance instance-a))
                  (vui-set-state :n 1)))
              (with-current-buffer "*test-flush-b*"
                (let ((vui--current-instance instance-b))
                  (vui-set-state :n 1)))
              ;; Flush A synchronously; B's pending render must survive
              (with-current-buffer "*test-flush-a*"
                (vui-flush-sync))
              (expect (with-current-buffer "*test-flush-a*" (buffer-string))
                      :to-equal "A:1")
              (vui-test--wait-for-timers 0.05)
              (expect (with-current-buffer "*test-flush-b*" (buffer-string))
                      :to-equal "B:1"))
          (kill-buffer "*test-flush-a*")
          (kill-buffer "*test-flush-b*"))))))

(describe "state key warnings"
  (it "warns when setting a state key no component declares"
    (let ((vui-render-delay nil)
          (warnings nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (type message &rest _)
                   (when (eq type 'vui)
                     (push message warnings)))))
        (vui-defcomponent typo-state-test ()
          :state ((count 0))
          :render (vui-button "inc"
                    ;; Typo: :cout instead of :count
                    :on-click (lambda () (vui-set-state :cout (1+ count)))))
        (vui-mount (vui-component 'typo-state-test) "*test-typo-state*")
        (unwind-protect
            (with-current-buffer "*test-typo-state*"
              (vui-test--click-button-at (point-min))
              (expect (length warnings) :to-equal 1)
              (expect (car warnings) :to-match ":cout"))
          (kill-buffer "*test-typo-state*")))))

  (it "does not warn for declared keys, including inherited ones"
    (let ((vui-render-delay nil)
          (warnings nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (type message &rest _)
                   (when (eq type 'vui)
                     (push message warnings)))))
        (vui-defcomponent owned-state-child ()
          :render (vui-button "inc"
                    ;; :count lives on the parent
                    :on-click (lambda () (vui-set-state :count #'1+))))
        (vui-defcomponent owned-state-parent ()
          :state ((count 0))
          :render (vui-component 'owned-state-child))
        (let ((instance (vui-mount (vui-component 'owned-state-parent)
                                   "*test-owned-state*")))
          (unwind-protect
              (with-current-buffer "*test-owned-state*"
                (vui-test--click-button-at (point-min))
                (expect (plist-get (vui-instance-state instance) :count)
                        :to-equal 1)
                (expect warnings :to-equal nil))
            (kill-buffer "*test-owned-state*")))))))

(describe "re-entrant rendering"
  (it "does not corrupt the buffer when on-update sets state with immediate rendering"
    ;; vui-render-delay nil means vui-set-state renders immediately.
    ;; Calling it from :on-update used to start a nested render in the
    ;; middle of the outer render walk, erasing and re-rendering the
    ;; buffer while the outer walk kept appending siblings.
    (let ((vui-render-delay nil))
      (vui-defcomponent reentrant-inner (v)
        :state ((raw nil))
        :on-update (unless (equal raw v) (vui-set-state :raw v))
        :render (vui-text (format "[inner %S]" raw)))
      (vui-defcomponent reentrant-outer (v)
        :render (vui-fragment
                 (vui-component 'reentrant-inner :v v)
                 (vui-text "TAIL")))
      (let ((instance (vui-mount (vui-component 'reentrant-outer :v 1)
                                 "*test-reentrant*")))
        (unwind-protect
            (progn
              (vui-update-props instance '(:v 2))
              (expect (with-current-buffer "*test-reentrant*" (buffer-string))
                      :to-equal "[inner 2]TAIL"))
          (kill-buffer "*test-reentrant*")))))

  (it "applies state set from effects with immediate rendering"
    (let ((vui-render-delay nil))
      (vui-defcomponent reentrant-effect ()
        :state ((synced nil))
        :render (progn
                  (vui-use-effect ()
                    (vui-set-state :synced t)
                    nil)
                  (vui-text (format "synced=%s" synced))))
      (vui-mount (vui-component 'reentrant-effect) "*test-reentrant-effect*")
      (unwind-protect
          (expect (with-current-buffer "*test-reentrant-effect*"
                    (buffer-string))
                  :to-equal "synced=t")
        (kill-buffer "*test-reentrant-effect*"))))

  (it "runs the re-renders a render asked for before it signalled"
    (let ((vui-render-delay nil)
          (vui-lifecycle-error-handler 'signal)
          (failed nil))
      (vui-defcomponent reentrant-failing-hook ()
        :state ((n 0))
        ;; Asks for a render, then fails, the first time only
        :on-mount (progn
                    (vui-set-state :n 1)
                    (unless failed
                      (setq failed t)
                      (error "Boom")))
        :render (vui-text (format "n=%d" n)))
      (unwind-protect
          (progn
            (expect (save-window-excursion
                        (vui-mount (vui-component 'reentrant-failing-hook)
                                   "*test-reentrant-failing*"))
                    :to-throw 'error)
            (expect (with-current-buffer "*test-reentrant-failing*"
                      (buffer-string))
                    :to-equal "n=1")
            (expect vui--queued-rerenders :to-be nil))
        (kill-buffer "*test-reentrant-failing*"))))

  (it "runs the re-renders a re-render asked for before it signalled"
    (let ((vui-render-delay nil)
          (vui-lifecycle-error-handler 'signal)
          (fail nil))
      (vui-defcomponent reentrant-failing-update (v)
        :state ((n 0))
        ;; Asks for a render, then fails, once
        :on-update (when (and fail (= n 0))
                     (vui-set-state :n 1)
                     (setq fail nil)
                     (error "Boom"))
        :render (vui-text (format "%s n=%d" v n)))
      (dolist (inline '(nil t))
        (with-temp-buffer
          (let ((instance
                 (if inline
                     (vui-mount-inline (vui-component 'reentrant-failing-update
                                                      :v 'a))
                   (save-window-excursion
                     (vui-mount (vui-component 'reentrant-failing-update :v 'a)
                                (current-buffer))))))
            (setq fail t)
            (expect (vui-update-props instance '(:v b))
                    :to-throw 'error)
            (expect (buffer-string) :to-equal "b n=1")
            (expect vui--queued-rerenders :to-be nil))))))

  (it "runs the rest of the asked re-renders when one of them signals"
    (let ((vui-render-delay nil)
          (bad nil)
          (good nil))
      (vui-defcomponent reentrant-bad (go)
        :render (if go (error "Boom") (vui-text "bad")))
      (vui-defcomponent reentrant-good (k)
        :render (vui-text (format "good %s" k)))
      (vui-defcomponent reentrant-asker ()
        ;; The queue runs the last request first: the bad one
        :on-mount (progn
                    (vui-update-props good '(:k 7))
                    (vui-update-props bad '(:go t)))
        :render (vui-text "asker"))
      (unwind-protect
          (progn
            (setq bad (save-window-excursion
                        (vui-mount (vui-component 'reentrant-bad)
                                   "*test-reentrant-bad*"))
                  good (save-window-excursion
                         (vui-mount (vui-component 'reentrant-good :k 0)
                                    "*test-reentrant-good*")))
            ;; The error of the bad one still reaches the caller
            (expect (save-window-excursion
                        (vui-mount (vui-component 'reentrant-asker)
                                   "*test-reentrant-asker*"))
                    :to-throw 'error)
            (expect (with-current-buffer "*test-reentrant-good*"
                      (buffer-string))
                    :to-equal "good 7")
            (expect vui--queued-rerenders :to-be nil))
        (dolist (buffer '("*test-reentrant-bad*" "*test-reentrant-good*"
                          "*test-reentrant-asker*"))
          (when (get-buffer buffer)
            (kill-buffer buffer))))))

  (it "shows the errors of the other asked re-renders as warnings"
    (let ((vui-render-delay nil)
          (first nil)
          (second nil))
      (vui-defcomponent reentrant-bad-1 (go)
        :render (if go (error "Bad 1") (vui-text "bad 1")))
      (vui-defcomponent reentrant-bad-2 (go)
        :render (if go (error "Bad 2") (vui-text "bad 2")))
      (vui-defcomponent reentrant-two-asker ()
        :on-mount (progn
                    (vui-update-props second '(:go t))
                    (vui-update-props first '(:go t)))
        :render (vui-text "asker"))
      (spy-on 'display-warning)
      (unwind-protect
          (progn
            (setq first (save-window-excursion
                          (vui-mount (vui-component 'reentrant-bad-1)
                                     "*test-reentrant-bad-1*"))
                  second (save-window-excursion
                           (vui-mount (vui-component 'reentrant-bad-2)
                                      "*test-reentrant-bad-2*")))
            (expect (condition-case err
                        (save-window-excursion
                            (vui-mount (vui-component 'reentrant-two-asker)
                                       "*test-reentrant-two-asker*"))
                      (error (cadr err)))
                    :to-equal "Bad 1")
            (expect (spy-calls-count 'display-warning) :to-equal 1)
            (expect (nth 1 (spy-calls-args-for 'display-warning 0))
                    :to-match "Bad 2"))
        (dolist (buffer '("*test-reentrant-bad-1*" "*test-reentrant-bad-2*"
                          "*test-reentrant-two-asker*"))
          (when (get-buffer buffer)
            (kill-buffer buffer))))))

  (it "gives the caller the error of the render when an asked re-render fails too"
    (let ((vui-render-delay nil)
          ;; The error of an effect fails the render only then
          (vui-lifecycle-error-handler 'signal)
          (bad nil))
      (vui-defcomponent reentrant-bad-asked (go)
        :render (if go (error "Asked") (vui-text "bad")))
      (vui-defcomponent reentrant-failing-asker ()
        :render (progn
                  (vui-use-effect ()
                    (vui-update-props bad '(:go t))
                    (error "Own"))
                  (vui-text "asker")))
      (spy-on 'display-warning)
      (unwind-protect
          (progn
            (setq bad (save-window-excursion
                        (vui-mount (vui-component 'reentrant-bad-asked)
                                   "*test-reentrant-bad-asked*")))
            (expect (condition-case err
                        (save-window-excursion
                            (vui-mount (vui-component 'reentrant-failing-asker)
                                       "*test-reentrant-failing-asker*"))
                      (error (cadr err)))
                    :to-equal "Own")
            (expect (spy-calls-count 'display-warning) :to-equal 1)
            (expect (nth 1 (spy-calls-args-for 'display-warning 0))
                    :to-match "Asked"))
        (dolist (buffer '("*test-reentrant-bad-asked*"
                          "*test-reentrant-failing-asker*"))
          (when (get-buffer buffer)
            (kill-buffer buffer))))))

  (it "leaves the re-renders a failing mount asked for to the render around it"
    (let ((vui-render-delay nil)
          ;; The effect fails its mount, the hook that mounts only warns
          (vui-lifecycle-error-handler
           (lambda (hook err _instance)
             (if (equal hook "vui-use-effect")
                 (signal (car err) (cdr err))
               (display-warning 'vui (error-message-string err)))))
          (failed nil))
      (vui-defcomponent reentrant-inner-failing ()
        :state ((n 0))
        :render (progn
                  (vui-use-effect ()
                    (vui-set-state :n 1)
                    (unless failed
                      (setq failed t)
                      (error "Inner")))
                  (vui-text (format "inner n=%d" n))))
      (vui-defcomponent reentrant-outer-mounting ()
        ;; The error of the hook is a warning, and the render of this
        ;; tree goes on
        :on-mount (save-window-excursion
                    (vui-mount (vui-component 'reentrant-inner-failing)
                               "*test-reentrant-inner*"))
        :render (vui-text "outer"))
      (spy-on 'display-warning)
      (unwind-protect
          (progn
            (save-window-excursion
                (vui-mount (vui-component 'reentrant-outer-mounting)
                           "*test-reentrant-outer*"))
            (expect (with-current-buffer "*test-reentrant-inner*"
                      (buffer-string))
                    :to-equal "inner n=1")
            (expect vui--queued-rerenders :to-be nil))
        (dolist (buffer '("*test-reentrant-inner*" "*test-reentrant-outer*"))
          (when (get-buffer buffer)
            (kill-buffer buffer))))))

  (it "runs a failing re-render once when it asks for itself again"
    (let ((vui-render-delay nil)
          (vui-lifecycle-error-handler 'signal)
          (renders 0)
          (fail nil))
      (vui-defcomponent reentrant-always-failing (v)
        :state ((n 0))
        ;; Once it fails, it asks for a render and fails on every one
        :on-update (when fail
                     (vui-set-state :n (1+ n))
                     (error "Again"))
        :render (progn
                  (cl-incf renders)
                  (vui-text (format "%s-%s" v n))))
      (let ((instance (save-window-excursion
                        (vui-mount (vui-component 'reentrant-always-failing
                                                  :v 1)
                                   "*test-reentrant-always*"))))
        (spy-on 'display-warning)
        (unwind-protect
            (progn
              (setq renders 0
                    fail t)
              (expect (vui-update-props instance '(:v 2)) :to-throw 'error)
              ;; The render that failed, and the one it asked for
              (expect renders :to-equal 2)
              (expect (spy-calls-count 'display-warning) :to-equal 1)
              (expect vui--queued-rerenders :to-be nil))
          (kill-buffer "*test-reentrant-always*")))))

  (it "stops the asked re-renders of a failed render that never settle"
    (let ((vui-render-delay nil)
          ;; The error of an effect fails the render only then
          (vui-lifecycle-error-handler 'signal)
          (loop nil))
      (vui-defcomponent reentrant-never-settles (v)
        :state ((n 0))
        :on-update (vui-set-state :n (1+ n))
        :render (vui-text (format "%s-%s" v n)))
      (vui-defcomponent reentrant-failing-starter ()
        :render (progn
                  (vui-use-effect ()
                    (vui-update-props loop '(:v 2))
                    (error "Starter"))
                  (vui-text "starter")))
      (spy-on 'display-warning)
      (unwind-protect
          (progn
            (setq loop (save-window-excursion
                         (vui-mount (vui-component 'reentrant-never-settles
                                                   :v 1)
                                    "*test-reentrant-never*")))
            (expect (save-window-excursion
                      (vui-mount (vui-component 'reentrant-failing-starter)
                                 "*test-reentrant-starter*"))
                    :to-throw 'error)
            (expect (spy-calls-count 'display-warning) :to-equal 1)
            (expect (nth 1 (spy-calls-args-for 'display-warning 0))
                    :to-match "did not settle")
            (expect vui--queued-rerenders :to-be nil))
        (dolist (buffer '("*test-reentrant-never*" "*test-reentrant-starter*"))
          (when (get-buffer buffer)
            (kill-buffer buffer))))))

  (it "shows a signal that is not an error of an asked re-render as a warning"
    ;; A signal symbol of its own, not an `error'
    (put 'vui-state-test-odd 'error-conditions '(vui-state-test-odd))
    (put 'vui-state-test-odd 'error-message "Odd")
    (let ((vui-render-delay nil)
          ;; The error of an effect fails the render only then
          (vui-lifecycle-error-handler 'signal)
          (odd nil))
      (vui-defcomponent reentrant-odd (go)
        :render (if go (signal 'vui-state-test-odd nil) (vui-text "odd")))
      (vui-defcomponent reentrant-odd-asker ()
        :render (progn
                  (vui-use-effect ()
                    (vui-update-props odd '(:go t))
                    (error "Own"))
                  (vui-text "asker")))
      (spy-on 'display-warning)
      (unwind-protect
          (progn
            (setq odd (save-window-excursion
                        (vui-mount (vui-component 'reentrant-odd)
                                   "*test-reentrant-odd*")))
            (expect (condition-case err
                        (save-window-excursion
                          (vui-mount (vui-component 'reentrant-odd-asker)
                                     "*test-reentrant-odd-asker*"))
                      (error (cadr err)))
                    :to-equal "Own")
            (expect (spy-calls-count 'display-warning) :to-equal 1))
        (dolist (buffer '("*test-reentrant-odd*" "*test-reentrant-odd-asker*"))
          (when (get-buffer buffer)
            (kill-buffer buffer))))))

  (it "stops the asked re-renders on a quit"
    (let ((vui-render-delay nil)
          (renders 0))
      (vui-defcomponent reentrant-quitting (v)
        :state ((n 0))
        ;; Never settles, and quits on its tenth render
        :on-update (progn
                     (vui-set-state :n (1+ n))
                     (when (= n 10)
                       (signal 'quit nil)))
        :render (progn
                  (cl-incf renders)
                  (vui-text (format "%s-%s" v n))))
      (let ((instance (save-window-excursion
                        (vui-mount (vui-component 'reentrant-quitting :v 1)
                                   "*test-reentrant-quitting*"))))
        (unwind-protect
            (progn
              (setq renders 0)
              (expect (condition-case nil
                          (vui-update-props instance '(:v 2))
                        (quit 'quit))
                      :to-be 'quit)
              (expect renders :to-equal 11)
              (expect vui--queued-rerenders :to-be nil))
          (kill-buffer "*test-reentrant-quitting*")))))

  (it "signals an error instead of looping when state updates never settle"
    (let ((vui-render-delay nil))
      (vui-defcomponent reentrant-runaway (v)
        :state ((n 0))
        ;; Unconditionally sets a fresh value: never converges
        :on-update (vui-set-state :n (1+ n))
        :render (vui-text (format "%s-%s" v n)))
      (let ((instance (vui-mount (vui-component 'reentrant-runaway :v 1)
                                 "*test-reentrant-runaway*")))
        (unwind-protect
            (expect (vui-update-props instance '(:v 2)) :to-throw 'error)
          (kill-buffer "*test-reentrant-runaway*"))))))

(describe "should-update"
  (it "always renders on first render"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent always-skip ()
        :should-update nil  ; Always return nil - but first render still happens
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text "OK")))
      (vui-mount (vui-component 'always-skip) "*test-first-render*")
      (unwind-protect
          (expect render-count :to-equal 1)
        (kill-buffer "*test-first-render*"))))

  (it "skips render when should-update returns nil"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent skip-renders ()
        :state ((count 0))
        :should-update nil  ; Always skip re-renders
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (number-to-string count))))
      (let ((instance (vui-mount (vui-component 'skip-renders) "*test-skip*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              (expect (with-current-buffer "*test-skip*" (buffer-string))
                      :to-equal "0")
              ;; Change state and trigger re-render
              (with-current-buffer "*test-skip*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :count 42)))
              ;; Render function should not have been called
              (expect render-count :to-equal 1)
              ;; But content is still there (cached vtree)
              (expect (with-current-buffer "*test-skip*" (buffer-string))
                      :to-equal "0"))
          (kill-buffer "*test-skip*")))))

  (it "renders when should-update returns t"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent always-render ()
        :state ((count 0))
        :should-update t  ; Always re-render
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (number-to-string count))))
      (let ((instance (vui-mount (vui-component 'always-render) "*test-always*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              ;; Trigger re-render
              (with-current-buffer "*test-always*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :count 42)))
              ;; Should have re-rendered
              (expect render-count :to-equal 2)
              (expect (with-current-buffer "*test-always*" (buffer-string))
                      :to-equal "42"))
          (kill-buffer "*test-always*")))))

  (it "can compare prev values in should-update"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent smart-update ()
        :state ((important 0) (unimportant 0))
        ;; Only re-render when important changes
        :should-update (not (equal important (plist-get prev-state :important)))
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (format "i=%d u=%d" important unimportant))))
      (let ((instance (vui-mount (vui-component 'smart-update) "*test-smart*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              ;; Change unimportant - should NOT re-render
              (with-current-buffer "*test-smart*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :unimportant 999)))
              (expect render-count :to-equal 1)
              ;; Change important - SHOULD re-render
              (with-current-buffer "*test-smart*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :important 42)))
              (expect render-count :to-equal 2)
              (expect (with-current-buffer "*test-smart*" (buffer-string))
                      :to-equal "i=42 u=999"))
          (kill-buffer "*test-smart*")))))

  (it "exposes the raw props and state plists (as documented)"
    ;; api.org promises `props'/`state' (the full plists) inside
    ;; :should-update and :on-update; guard that they are actually bound.
    (let ((vui-render-delay nil)
          (render-count 0)
          (seen-props nil)
          (seen-state nil))
      (vui-defcomponent raw-plists (label)
        :state ((n 0))
        :should-update (progn
                         (setq seen-props props seen-state state)
                         (not (equal (plist-get state :n)
                                     (plist-get prev-state :n))))
        :render (progn (setq render-count (1+ render-count))
                       (vui-text (format "%s-%d" label n))))
      (let ((instance (vui-mount (vui-component 'raw-plists :label "x")
                                 "*test-raw*")))
        (unwind-protect
            (progn
              (with-current-buffer "*test-raw*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :n 1)))
              (expect render-count :to-equal 2)
              (expect (plist-get seen-props :label) :to-equal "x")
              (expect (plist-get seen-state :n) :to-equal 1))
          (kill-buffer "*test-raw*")))))

  (it "does not call on-update when render skipped"
    (let ((vui-render-delay nil)
          (update-count 0))
      (vui-defcomponent no-update-call ()
        :state ((val 0))
        :should-update nil
        :on-update (setq update-count (1+ update-count))
        :render (vui-text "OK"))
      (let ((instance (vui-mount (vui-component 'no-update-call) "*test-no-update*")))
        (unwind-protect
            (progn
              (expect update-count :to-equal 0)
              ;; Trigger re-render (but should be skipped)
              (with-current-buffer "*test-no-update*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :val 42)))
              ;; on-update should not have been called
              (expect update-count :to-equal 0))
          (kill-buffer "*test-no-update*"))))))

(describe "vui-rerender"
  (it "re-renders instance preserving state"
    (let ((vui-render-delay nil)
          (render-count 0))
      (vui-defcomponent rerender-test ()
        :state ((count 0))
        :render (progn
                  (setq render-count (1+ render-count))
                  (vui-text (number-to-string count))))
      (let ((instance (vui-mount (vui-component 'rerender-test) "*test-rerender*")))
        (unwind-protect
            (progn
              (expect render-count :to-equal 1)
              ;; Manually set state (bypassing set-state to avoid auto-render)
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :count 42))
              ;; Use vui-rerender to re-render
              (vui-rerender instance)
              (expect render-count :to-equal 2)
              (expect (with-current-buffer "*test-rerender*" (buffer-string))
                      :to-equal "42"))
          (kill-buffer "*test-rerender*")))))

  (it "returns instance for chaining"
    (vui-defcomponent chain-test ()
      :render (vui-text "OK"))
    (let ((instance (vui-mount (vui-component 'chain-test) "*test-chain*")))
      (unwind-protect
          (expect (vui-rerender instance) :to-be instance)
        (kill-buffer "*test-chain*"))))

  (it "preserves memoized values"
    (let ((vui-render-delay nil)
          (compute-count 0))
      (vui-defcomponent memo-preserve-test ()
        :state ((data "hello"))
        :render (let ((result (vui-use-memo (data)
                                (cl-incf compute-count)
                                (upcase data))))
                  (vui-text result)))
      (let ((instance (vui-mount (vui-component 'memo-preserve-test) "*test-memo-pres*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              ;; Re-render without changing deps - memo should be preserved
              (vui-rerender instance)
              (expect compute-count :to-equal 1)
              (expect (with-current-buffer "*test-memo-pres*" (buffer-string))
                      :to-equal "HELLO"))
          (kill-buffer "*test-memo-pres*"))))))

(describe "vui-update"
  (it "updates props and re-renders"
    (let ((vui-render-delay nil))
      (vui-defcomponent update-props-test (message)
        :render (vui-text message))
      (let ((instance (vui-mount (vui-component 'update-props-test :message "old")
                                 "*test-update-props*")))
        (unwind-protect
            (progn
              (expect (with-current-buffer "*test-update-props*" (buffer-string))
                      :to-equal "old")
              (vui-update instance '(:message "new"))
              (expect (with-current-buffer "*test-update-props*" (buffer-string))
                      :to-equal "new"))
          (kill-buffer "*test-update-props*")))))

  (it "returns instance for chaining"
    (vui-defcomponent update-chain-test ()
      :render (vui-text "OK"))
    (let ((instance (vui-mount (vui-component 'update-chain-test) "*test-up-chain*")))
      (unwind-protect
          (expect (vui-update instance '()) :to-be instance)
        (kill-buffer "*test-up-chain*"))))

  (it "invalidates memos forcing recomputation"
    (let ((vui-render-delay nil)
          (compute-count 0))
      (vui-defcomponent memo-invalidate-test (data)
        :render (let ((result (vui-use-memo (data)
                                (cl-incf compute-count)
                                (upcase data))))
                  (vui-text result)))
      (let ((instance (vui-mount (vui-component 'memo-invalidate-test :data "hello")
                                 "*test-memo-inv*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              ;; Update with same data - memo would normally be preserved
              ;; but vui-update invalidates it
              (vui-update instance '(:data "hello"))
              (expect compute-count :to-equal 2)
              (expect (with-current-buffer "*test-memo-inv*" (buffer-string))
                      :to-equal "HELLO"))
          (kill-buffer "*test-memo-inv*")))))

  (it "invalidates memos in child components"
    (let ((vui-render-delay nil)
          (child-compute-count 0))
      (vui-defcomponent memo-child (value)
        :render (let ((result (vui-use-memo (value)
                                (cl-incf child-compute-count)
                                (format "child:%s" value))))
                  (vui-text result)))
      (vui-defcomponent memo-parent (data)
        :render (vui-component 'memo-child :value data))
      (let ((instance (vui-mount (vui-component 'memo-parent :data "x")
                                 "*test-memo-child*")))
        (unwind-protect
            (progn
              (expect child-compute-count :to-equal 1)
              ;; Update parent with same data - child memo should be invalidated
              (vui-update instance '(:data "x"))
              (expect child-compute-count :to-equal 2))
          (kill-buffer "*test-memo-child*")))))

  (it "does not re-seed state initialized from a prop"
    ;; State initializers run once, at mount.  A component that seeds
    ;; :state from a prop therefore ignores every later `vui-update':
    ;; the props change, the render still reads the old state.  This is
    ;; the silent failure behind driving a mounted tree from outside -
    ;; see docs/guide/12-external-updates.org.
    (let ((vui-render-delay nil))
      (vui-defcomponent update-seeded-state-test (payload)
        :state ((cached payload))
        :render (vui-text (format "%S" cached)))
      (let ((instance (vui-mount (vui-component 'update-seeded-state-test
                                   :payload "old")
                                 "*test-update-seeded*")))
        (unwind-protect
            (progn
              (expect (with-current-buffer "*test-update-seeded*" (buffer-string))
                      :to-equal "\"old\"")
              (vui-update instance '(:payload "new"))
              ;; Props updated, state did not
              (expect (plist-get (vui-instance-props instance) :payload)
                      :to-equal "new")
              (expect (with-current-buffer "*test-update-seeded*" (buffer-string))
                      :to-equal "\"old\""))
          (kill-buffer "*test-update-seeded*")))))

  (it "re-renders a prop read directly by the render function"
    ;; The counterpart: read the prop in :render and `vui-update' works.
    (let ((vui-render-delay nil))
      (vui-defcomponent update-direct-prop-test (payload)
        :render (vui-text (format "%S" payload)))
      (let ((instance (vui-mount (vui-component 'update-direct-prop-test
                                   :payload "old")
                                 "*test-update-direct*")))
        (unwind-protect
            (progn
              (vui-update instance '(:payload "new"))
              (expect (with-current-buffer "*test-update-direct*" (buffer-string))
                      :to-equal "\"new\""))
          (kill-buffer "*test-update-direct*")))))

  (it "preserves component state (not memos)"
    (let ((vui-render-delay nil))
      (vui-defcomponent state-preserve-test (label)
        :state ((internal-count 0))
        :render (vui-vstack
                 (vui-text (format "count:%d" internal-count))
                 (vui-text (format "prop:%s" label))))
      (let ((instance (vui-mount (vui-component 'state-preserve-test :label "a")
                                 "*test-state-pres*")))
        (unwind-protect
            (progn
              ;; Set internal state
              (with-current-buffer "*test-state-pres*"
                (let ((vui--current-instance instance)
                      (vui--root-instance instance))
                  (vui-set-state :internal-count 42)))
              (expect (with-current-buffer "*test-state-pres*" (buffer-string))
                      :to-match "count:42")
              ;; Update props - internal state should be preserved
              (vui-update instance '(:label "b"))
              (expect (with-current-buffer "*test-state-pres*" (buffer-string))
                      :to-match "count:42")
              (expect (with-current-buffer "*test-state-pres*" (buffer-string))
                      :to-match "prop:b"))
          (kill-buffer "*test-state-pres*"))))))

(describe "memo comparison modes"
  (it "uses equal by default"
    ;; Default should use equal (structural comparison)
    (expect (vui--deps-equal-p '(1 2 3) '(1 2 3) 'equal) :to-be-truthy)
    (expect (vui--deps-equal-p '(1 2 3) '(1 2 4) 'equal) :to-be nil)
    (expect (vui--deps-equal-p '("a" "b") '("a" "b") 'equal) :to-be-truthy))

  (it "supports eq comparison mode"
    (let ((sym1 'foo)
          (sym2 'foo)
          (list1 '(1 2))
          (list2 '(1 2)))
      ;; Symbols are eq
      (expect (vui--deps-equal-p (list sym1) (list sym2) 'eq) :to-be-truthy)
      ;; Lists are not eq (different objects)
      (expect (vui--deps-equal-p (list list1) (list list2) 'eq) :to-be nil)
      ;; But lists are equal
      (expect (vui--deps-equal-p (list list1) (list list2) 'equal) :to-be-truthy)))

  (it "supports custom comparison function"
    ;; Custom comparator that only checks first element
    (let ((first-only (lambda (old new)
                        (equal (car old) (car new)))))
      (expect (vui--deps-equal-p '(1 2) '(1 99) first-only) :to-be-truthy)
      (expect (vui--deps-equal-p '(1 2) '(2 2) first-only) :to-be nil)))

  (it "works with use-memo* macro"
    (let ((vui-render-delay nil)
          (compute-count 0))
      (vui-defcomponent memo-compare-test ()
        :state ((mode 'view))
        :render (let ((result (vui-use-memo* (mode)
                                :compare 'eq
                                (cl-incf compute-count)
                                (symbol-name mode))))
                  (vui-text result)))
      (let ((instance (vui-mount (vui-component 'memo-compare-test) "*test-memo-cmp*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              ;; Re-render with same symbol - should use cached value
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 1)
              ;; Change to different symbol - should recompute
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :mode 'edit))
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 2))
          (kill-buffer "*test-memo-cmp*"))))))


(describe "vui-set-props"
  (it "changes the props it is given and keeps the rest"
    (let ((vui-render-delay nil))
      (vui-defcomponent set-props-page (query sort)
        :render (vui-text (format "query=%S sort=%S" query sort)))
      (let ((inst (vui-mount (vui-component 'set-props-page
                               :query "is:open" :sort 'newest)
                             "*test-set-props*" t)))
        (unwind-protect
            (with-current-buffer "*test-set-props*"
              (expect (vui-set-props inst :query "is:closed") :to-be inst)
              (expect (buffer-string)
                      :to-equal "query=\"is:closed\" sort=newest")
              (vui-set-props inst :sort 'oldest :query "all")
              (expect (buffer-string) :to-equal "query=\"all\" sort=oldest"))
          (kill-buffer "*test-set-props*")))))

  (it "adds a prop the instance did not have and keeps one set to nil"
    (let ((vui-render-delay nil))
      (vui-defcomponent set-props-add (a b)
        :render (vui-text (format "a=%S b=%S" a b)))
      (let ((inst (vui-mount (vui-component 'set-props-add :a 1)
                             "*test-set-props-add*" t)))
        (unwind-protect
            (with-current-buffer "*test-set-props-add*"
              (vui-set-props inst :b 2)
              (expect (buffer-string) :to-equal "a=1 b=2")
              (vui-set-props inst :a nil)
              (expect (buffer-string) :to-equal "a=nil b=2")
              (expect (plist-member (vui-instance-props inst) :a) :to-be-truthy))
          (kill-buffer "*test-set-props-add*")))))

  (it "does not change the props list it replaces"
    (let ((vui-render-delay nil))
      (vui-defcomponent set-props-copy (a b)
        :render (vui-text (format "a=%S b=%S" a b)))
      (let* ((inst (vui-mount (vui-component 'set-props-copy :a 1 :b 2)
                              "*test-set-props-copy*" t))
             (old (vui-instance-props inst))
             (before (copy-sequence old)))
        (unwind-protect
            (progn
              (vui-set-props inst :a 10)
              (expect old :to-equal before))
          (kill-buffer "*test-set-props-copy*")))))

  (it "keeps memos whose deps did not change"
    (let ((vui-render-delay nil)
          (computed 0))
      (vui-defcomponent set-props-memo (value label)
        :render (let ((result (vui-use-memo (value)
                                (setq computed (1+ computed))
                                (* value 10))))
                  (vui-text (format "%s %d" label result))))
      (let ((inst (vui-mount (vui-component 'set-props-memo :value 3 :label "x")
                             "*test-set-props-memo*" t)))
        (unwind-protect
            (with-current-buffer "*test-set-props-memo*"
              (vui-set-props inst :label "y")
              (expect (buffer-string) :to-equal "y 30")
              (expect computed :to-equal 1))
          (kill-buffer "*test-set-props-memo*")))))

  (it "signals when a prop has no value"
    (let ((vui-render-delay nil))
      (vui-defcomponent set-props-odd (a)
        :render (vui-text (format "a=%S" a)))
      (let ((inst (vui-mount (vui-component 'set-props-odd :a 1)
                             "*test-set-props-odd*" t)))
        (unwind-protect
            (progn
              (expect (vui-set-props inst :a) :to-throw 'wrong-number-of-arguments)
              (expect (with-current-buffer "*test-set-props-odd*" (buffer-string))
                      :to-equal "a=1"))
          (kill-buffer "*test-set-props-odd*"))))))


(describe "vui-get-state"
  (it "reads a state key of an instance from outside its render"
    (let ((vui-render-delay nil))
      (vui-defcomponent get-state-list ()
        :state ((marks nil) (sort 'newest))
        :render (vui-button "mark"
                  :on-click (lambda () (vui-set-state :marks (cons 1 marks)))))
      (let ((inst (vui-mount (vui-component 'get-state-list) "*test-get-state*" t)))
        (unwind-protect
            (with-current-buffer "*test-get-state*"
              (expect (vui-get-state inst :marks) :to-be nil)
              (expect (vui-get-state inst :sort) :to-be 'newest)
              (button-activate (button-at (point-min)))
              (expect (vui-get-state inst :marks) :to-equal '(1)))
          (kill-buffer "*test-get-state*")))))

  (it "sees a change before it renders"
    (let ((vui-render-delay 0.05))
      (vui-defcomponent get-state-pending ()
        :state ((n 0))
        :render (vui-text (number-to-string n)))
      (let ((inst (vui-mount (vui-component 'get-state-pending)
                             "*test-get-state-pending*" t)))
        (unwind-protect
            (with-current-buffer "*test-get-state-pending*"
              (let ((vui--current-instance inst))
                (vui-set-state :n 5))
              (expect (buffer-string) :to-equal "0")
              (expect (vui-get-state inst :n) :to-equal 5))
          (kill-buffer "*test-get-state-pending*")))))

  (it "returns nil for a nil instance"
    ;; As (vui-get-instance) gives in a buffer with nothing mounted
    (expect (vui-get-state nil :marks) :to-be nil))

  (it "reads the instance's own state, not a parent's"
    (let ((vui-render-delay nil)
          (child nil))
      (vui-defcomponent get-state-child ()
        :render (progn (setq child vui--current-instance)
                       (vui-text "child")))
      (vui-defcomponent get-state-parent ()
        :state ((marks '(7)))
        :render (vui-component 'get-state-child))
      (let ((inst (vui-mount (vui-component 'get-state-parent)
                             "*test-get-state-own*" t)))
        (unwind-protect
            (progn
              (expect (vui-get-state inst :marks) :to-equal '(7))
              (expect (vui-get-state child :marks) :to-be nil))
          (kill-buffer "*test-get-state-own*"))))))


(describe "vui-set-state with an instance"
  (it "sets state of the instance from a command and re-renders"
    (let ((vui-render-delay nil))
      (vui-defcomponent set-inst-page ()
        :state ((marks nil))
        :render (vui-text (format "marks=%S" marks)))
      (let ((inst (vui-mount (vui-component 'set-inst-page) "*test-set-inst*" t)))
        (unwind-protect
            (progn
              ;; From another buffer, with no component around
              (with-temp-buffer
                (vui-set-state :marks '(3 7) inst)
                (vui-set-state :marks (lambda (old) (cons 1 old)) inst))
              (expect (vui-get-state inst :marks) :to-equal '(1 3 7))
              (expect (with-current-buffer "*test-set-inst*" (buffer-string))
                      :to-equal "marks=(1 3 7)"))
          (kill-buffer "*test-set-inst*")))))

  (it "sets the instance's own key, not a parent's, and warns"
    (let ((vui-render-delay nil)
          (child nil)
          (warned nil))
      (vui-defcomponent set-inst-child ()
        :render (progn (setq child vui--current-instance) (vui-text "c")))
      (vui-defcomponent set-inst-parent ()
        :state ((marks '(1)))
        :render (vui-component 'set-inst-child))
      (let ((inst (vui-mount (vui-component 'set-inst-parent) "*test-set-inst-own*" t)))
        (unwind-protect
            (cl-letf (((symbol-function 'display-warning)
                       (lambda (&rest _) (setq warned t))))
              (vui-set-state :marks '(9) child)
              (expect warned :to-be-truthy)
              (expect (vui-get-state inst :marks) :to-equal '(1))
              (expect (vui-get-state child :marks) :to-equal '(9)))
          (kill-buffer "*test-set-inst-own*")))))

  (it "re-renders a stream row, not the tree around it"
    (let ((vui-render-delay nil)
          (stream (vui-make-stream))
          (row nil)
          (renders 0))
      (vui-defcomponent set-inst-row ()
        :state ((n 0))
        :render (progn (setq row vui--current-instance)
                       (vui-text (format "row%d" n))))
      (vui-defcomponent set-inst-feed ()
        :render (progn (setq renders (1+ renders))
                       (vui-stream stream)))
      (vui-mount (vui-component 'set-inst-feed) "*test-set-inst-row*" t)
      (unwind-protect
          (with-current-buffer "*test-set-inst-row*"
            (vui-stream-append stream (vui-component 'set-inst-row))
            (setq renders 0)
            (vui-set-state :n 5 row)
            (expect (buffer-string) :to-equal "row5")
            (expect renders :to-equal 0))
        (kill-buffer "*test-set-inst-row*"))))

  (it "batches with other changes"
    (let ((vui-render-delay nil)
          (renders 0))
      (vui-defcomponent set-inst-batch ()
        :state ((a 0) (b 0))
        :render (progn (setq renders (1+ renders))
                       (vui-text (format "%d %d" a b))))
      (let ((inst (vui-mount (vui-component 'set-inst-batch) "*test-set-inst-batch*" t)))
        (unwind-protect
            (progn
              (setq renders 0)
              (vui-batch
                (vui-set-state :a 1 inst)
                (vui-set-state :b 2 inst))
              (expect renders :to-equal 1)
              (expect (with-current-buffer "*test-set-inst-batch*" (buffer-string))
                      :to-equal "1 2"))
          (kill-buffer "*test-set-inst-batch*")))))

  (it "does nothing to a tree that is unmounted"
    (let ((vui-render-delay nil)
          (renders 0))
      (vui-defcomponent set-inst-gone ()
        :state ((n 0))
        :render (progn (setq renders (1+ renders))
                       (vui-text (number-to-string n))))
      (let ((inst (vui-mount (vui-component 'set-inst-gone) "*test-set-inst-gone*" t)))
        (unwind-protect
            (progn
              (vui-unmount "*test-set-inst-gone*")
              (setq renders 0)
              (expect (vui-set-state :n 1 inst) :not :to-throw)
              (expect renders :to-equal 0)
              (expect (with-current-buffer "*test-set-inst-gone*" (buffer-string))
                      :to-equal ""))
          (kill-buffer "*test-set-inst-gone*")))))

  (it "leaves a child that the tree dropped as it is"
    (let ((vui-render-delay nil)
          (child nil)
          (renders 0)
          (set-show nil))
      (vui-defcomponent set-inst-dropped ()
        :state ((n 0))
        :render (progn (setq child vui--current-instance)
                       (vui-text (number-to-string n))))
      (vui-defcomponent set-inst-holder ()
        :state ((show t))
        :render (progn (setq renders (1+ renders))
                       (setq set-show (vui-async-callback (v) (vui-set-state :show v)))
                       (if show (vui-component 'set-inst-dropped) (vui-text "none"))))
      (vui-mount (vui-component 'set-inst-holder) "*test-set-inst-dropped*" t)
      (unwind-protect
          (let ((old child))
            (funcall set-show nil)
            (setq renders 0)
            (vui-set-state :n 3 old)
            (expect renders :to-equal 0)
            (expect (vui-get-state old :n) :to-equal 0)
            (expect (with-current-buffer "*test-set-inst-dropped*" (buffer-string))
                    :to-equal "none"))
        (kill-buffer "*test-set-inst-dropped*"))))

  (it "still signals without an instance outside a component"
    (expect (vui-set-state :n 1) :to-throw 'error)))


;;; vui-state-test.el ends here
