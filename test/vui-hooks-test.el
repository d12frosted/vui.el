;;; vui-hooks-test.el --- Hook tests for vui.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.

;;; Commentary:

;; Tests for vui.el hooks: use-effect, use-memo, use-ref, use-callback, use-async,
;; use-interval.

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

(describe "use-effect"
  (it "runs effect after first render"
    (let ((effect-ran nil))
      (vui-defcomponent effect-test ()
        :render (progn
                  (vui-use-effect ()
                    (setq effect-ran t))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'effect-test) "*test-effect1*")))
        (unwind-protect
            (expect effect-ran :to-be-truthy)
          (kill-buffer "*test-effect1*")))))

  (it "runs effect when deps change"
    (let ((effect-count 0)
          (show-alt nil))
      (vui-defcomponent effect-deps ()
        :state ((value 1))
        :render (progn
                  (vui-use-effect (value)
                    (setq effect-count (1+ effect-count)))
                  (vui-text (number-to-string value))))
      (let ((instance (vui-mount (vui-component 'effect-deps) "*test-effect2*")))
        (unwind-protect
            (progn
              ;; Effect should run once on mount
              (expect effect-count :to-equal 1)
              ;; Change state and re-render
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :value 2))
              (vui--rerender-instance instance)
              ;; Effect should run again because dep changed
              (expect effect-count :to-equal 2)
              ;; Re-render without changing value
              (vui--rerender-instance instance)
              ;; Effect should NOT run (deps unchanged)
              (expect effect-count :to-equal 2))
          (kill-buffer "*test-effect2*")))))

  (it "does not run effect when deps are unchanged"
    (let ((effect-count 0))
      (vui-defcomponent effect-stable ()
        :state ((count 0) (other 0))
        :render (progn
                  (vui-use-effect (count)
                    (setq effect-count (1+ effect-count)))
                  (vui-text (format "%d-%d" count other))))
      (let ((instance (vui-mount (vui-component 'effect-stable) "*test-effect3*")))
        (unwind-protect
            (progn
              (expect effect-count :to-equal 1)
              ;; Change 'other' but not 'count'
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :other 5))
              (vui--rerender-instance instance)
              ;; Effect should NOT run (count unchanged)
              (expect effect-count :to-equal 1))
          (kill-buffer "*test-effect3*")))))

  (it "runs cleanup before next effect"
    (let ((cleanup-ran nil)
          (effect-value nil))
      (vui-defcomponent effect-cleanup ()
        :state ((value 1))
        :render (progn
                  (vui-use-effect (value)
                    (setq effect-value value)
                    (lambda () (setq cleanup-ran value)))
                  (vui-text (number-to-string value))))
      (let ((instance (vui-mount (vui-component 'effect-cleanup) "*test-effect4*")))
        (unwind-protect
            (progn
              (expect effect-value :to-equal 1)
              (expect cleanup-ran :to-be nil)
              ;; Change state
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :value 2))
              (vui--rerender-instance instance)
              ;; Cleanup from previous effect should have run
              (expect cleanup-ran :to-equal 1)
              (expect effect-value :to-equal 2))
          (kill-buffer "*test-effect4*")))))

  (it "runs cleanup on unmount"
    (let ((cleanup-ran nil)
          (show-child t))
      (vui-defcomponent effect-unmount-child ()
        :render (progn
                  (vui-use-effect ()
                    (lambda () (setq cleanup-ran t)))
                  (vui-text "child")))
      (vui-defcomponent effect-unmount-parent ()
        :render (if show-child
                    (vui-component 'effect-unmount-child)
                  (vui-text "no child")))
      (let ((instance (vui-mount (vui-component 'effect-unmount-parent) "*test-effect5*")))
        (unwind-protect
            (progn
              (expect cleanup-ran :to-be nil)
              ;; Remove child
              (setq show-child nil)
              (vui--rerender-instance instance)
              ;; Cleanup should have run
              (expect cleanup-ran :to-be-truthy))
          (kill-buffer "*test-effect5*")))))

  (it "allows vui-set-state inside effect body"
    (vui-defcomponent effect-set-state ()
      :state ((count 0) (doubled nil))
      :render (progn
                (vui-use-effect (count)
                  ;; Should be able to call vui-set-state directly in effect
                  (vui-set-state :doubled (* 2 count)))
                (vui-text (format "count=%d doubled=%s" count doubled))))
    (let ((instance (vui-mount (vui-component 'effect-set-state) "*test-effect-state*")))
      (unwind-protect
          (progn
            ;; Effect should have set doubled to 0
            (expect (plist-get (vui-instance-state instance) :doubled) :to-equal 0)
            ;; Change count
            (setf (vui-instance-state instance)
                  (plist-put (vui-instance-state instance) :count 5))
            (vui--rerender-instance instance)
            ;; Effect should have set doubled to 10
            (expect (plist-get (vui-instance-state instance) :doubled) :to-equal 10))
        (kill-buffer "*test-effect-state*"))))

  (it "fails to set state from timer callback with arguments (demonstrates need for vui-async-callback)"
    ;; This test demonstrates the problem: when an async callback receives
    ;; arguments, we can't use vui-with-async-context because it's evaluated
    ;; when the callback runs (context already nil), not when created.
    (let ((error-occurred nil)
          (result-value nil))
      (vui-defcomponent async-callback-problem ()
        :state ((data nil))
        :render (progn
                  (vui-use-effect ()
                    ;; Start async operation that will call back with data
                    (run-with-timer
                     0.01 nil
                     (lambda ()
                       ;; This is called OUTSIDE component context
                       ;; We have result data: "async-result"
                       ;; We need to pass it to vui-set-state
                       ;; But vui-with-async-context is evaluated HERE
                       ;; when vui--current-instance is nil!
                       (condition-case err
                           (let ((result "async-result"))
                             (funcall (vui-with-async-context
                                        (vui-set-state :data result))))
                         (error (setq error-occurred (error-message-string err)))))))
                  (vui-text (or data "loading"))))
      (let ((instance (vui-mount (vui-component 'async-callback-problem) "*test-async-cb*")))
        (unwind-protect
            (progn
              ;; Wait for timer to fire
              (vui-test--wait-until error-occurred)
              ;; Error should have occurred because vui-with-async-context
              ;; was evaluated outside component context
              (expect error-occurred :to-match "outside of component context"))
          (kill-buffer "*test-async-cb*")))))

  (it "vui-with-async-context works when evaluated inside component"
    ;; Positive test: vui-with-async-context works correctly when the macro
    ;; is evaluated INSIDE component context (during render/effect)
    (let ((timer-fired nil)
          (state-updated nil))
      (vui-defcomponent async-context-positive ()
        :state ((ticks 0))
        :render
        (progn
          (vui-use-effect ()
            ;; Capture context NOW while inside component
            (let ((update-fn (vui-with-async-context
                               (setq timer-fired t)
                               (vui-set-state :ticks #'1+))))
              (run-with-timer 0.02 nil update-fn)
              ;; Return cleanup
              (lambda () nil)))
          (setq state-updated ticks)
          (vui-text (number-to-string ticks))))
      (let ((instance (vui-mount (vui-component 'async-context-positive)
                                 "*test-async-ctx*")))
        (unwind-protect
            (progn
              ;; Initially 0
              (expect (plist-get (vui-instance-state instance) :ticks) :to-equal 0)
              ;; Wait for timer
              (vui-test--wait-until timer-fired)
              ;; State should have been updated via async context
              (expect timer-fired :to-be-truthy)
              (expect (plist-get (vui-instance-state instance) :ticks) :to-equal 1))
          (kill-buffer "*test-async-ctx*")))))

  (it "drives a mounted tree from a caller with no component context"
    ;; The documented recipe for updates that originate outside the tree
    ;; (a process sentinel, a global timer): the component publishes a
    ;; context-restoring closure from `:on-mount', and the outside caller
    ;; just funcalls it - from another buffer, with no vui state bound.
    ;; See docs/guide/12-external-updates.org.
    (let ((vui-render-delay nil)
          (commit nil)
          (staged nil))
      (vui-defcomponent async-ctx-external ()
        :state ((payload nil))
        :on-mount (progn
                    (setq commit (vui-with-async-context
                                   (vui-set-state :payload staged)))
                    ;; Not the closure: a function returned from :on-mount
                    ;; is stored as the unmount cleanup.
                    nil)
        :render (vui-text (format "%S" payload)))
      (let ((instance (vui-mount (vui-component 'async-ctx-external)
                                 "*test-async-external*")))
        (unwind-protect
            (progn
              (expect (plist-get (vui-instance-state instance) :payload) :to-be nil)
              ;; Call it the way a sentinel would: unrelated buffer, no context
              (setq staged '(:load 1.25))
              (with-temp-buffer (funcall commit))
              (expect (plist-get (vui-instance-state instance) :payload)
                      :to-equal '(:load 1.25))
              (expect (with-current-buffer "*test-async-external*" (buffer-string))
                      :to-equal "(:load 1.25)")
              ;; Still valid after a re-render: the captured instance survives
              (setq staged '(:load 2.5))
              (with-temp-buffer (funcall commit))
              (expect (with-current-buffer "*test-async-external*" (buffer-string))
                      :to-equal "(:load 2.5)"))
          (kill-buffer "*test-async-external*"))))))

(describe "vui-async-callback"
  (it "allows setting state from async callback with arguments"
    (let ((result-value nil))
      (vui-defcomponent async-callback-test ()
        :state ((data nil))
        :render (progn
                  (vui-use-effect ()
                    ;; Create callback while context exists, call later with args
                    (let ((callback (vui-async-callback (result)
                                      (vui-set-state :data result))))
                      (run-with-timer 0.01 nil
                        (lambda ()
                          ;; Callback receives data and sets state
                          (funcall callback "async-result")))))
                  (setq result-value data)
                  (vui-text (or data "loading"))))
      (let ((instance (vui-mount (vui-component 'async-callback-test) "*test-async-cb2*")))
        (unwind-protect
            (progn
              ;; Initially loading
              (expect result-value :to-be nil)
              ;; Wait for timer to fire
              (vui-test--wait-until
               (plist-get (vui-instance-state instance) :data))
              ;; State should have been updated
              (expect (plist-get (vui-instance-state instance) :data) :to-equal "async-result"))
          (kill-buffer "*test-async-cb2*"))))))

(describe "use-ref"
  (it "creates a ref with initial value"
    (let ((ref-value nil))
      (vui-defcomponent ref-test ()
        :render (let ((my-ref (vui-use-ref 42)))
                  (setq ref-value (car my-ref))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'ref-test) "*test-ref1*")))
        (unwind-protect
            (expect ref-value :to-equal 42)
          (kill-buffer "*test-ref1*")))))

  (it "preserves ref value across re-renders"
    (let ((ref-values nil))
      (vui-defcomponent ref-persist ()
        :state ((count 0))
        :render (let ((my-ref (vui-use-ref 0)))
                  ;; On first render, set ref to 100
                  (when (= (car my-ref) 0)
                    (setcar my-ref 100))
                  (push (car my-ref) ref-values)
                  (vui-text (number-to-string count))))
      (let ((instance (vui-mount (vui-component 'ref-persist) "*test-ref2*")))
        (unwind-protect
            (progn
              ;; First render - ref should be 100 (we set it)
              (expect (car ref-values) :to-equal 100)
              ;; Re-render
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :count 1))
              (vui--rerender-instance instance)
              ;; Ref should still be 100 (preserved)
              (expect (car ref-values) :to-equal 100)
              (expect (length ref-values) :to-equal 2))
          (kill-buffer "*test-ref2*")))))

  (it "does not trigger re-render when modified"
    (let ((render-count 0))
      (vui-defcomponent ref-no-rerender ()
        :render (let ((my-ref (vui-use-ref 0)))
                  (setq render-count (1+ render-count))
                  ;; Modify ref - should NOT cause re-render
                  (setcar my-ref (1+ (car my-ref)))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'ref-no-rerender) "*test-ref3*")))
        (unwind-protect
            (progn
              ;; Only one render should have occurred
              (expect render-count :to-equal 1))
          (kill-buffer "*test-ref3*")))))

  (it "works with use-effect for storing timers"
    (let ((cleanup-called nil)
          (timer-value nil))
      (vui-defcomponent ref-with-effect ()
        :render (let ((timer-ref (vui-use-ref nil)))
                  (vui-use-effect ()
                    ;; Store a value (simulating timer)
                    (setcar timer-ref 'my-timer)
                    (lambda ()
                      (setq cleanup-called t)
                      (setq timer-value (car timer-ref))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'ref-with-effect) "*test-ref4*")))
        (unwind-protect
            (progn
              ;; Initially, cleanup not called
              (expect cleanup-called :to-be nil)
              ;; Force unmount by killing buffer (via vui--call-unmount-recursive)
              (vui--call-unmount-recursive instance)
              ;; Cleanup should have run and accessed the ref
              (expect cleanup-called :to-be-truthy)
              (expect timer-value :to-equal 'my-timer))
          (when (get-buffer "*test-ref4*")
            (kill-buffer "*test-ref4*")))))))

(describe "use-callback"
  (it "returns same function reference when deps unchanged"
    (let ((captured-fns nil))
      (vui-defcomponent callback-stable ()
        :state ((count 0))
        :render (let ((cb (vui-use-callback ()
                            (message "clicked"))))
                  (push cb captured-fns)
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'callback-stable) "*test-cb1*")))
        (unwind-protect
            (progn
              ;; First render
              (expect (length captured-fns) :to-equal 1)
              ;; Re-render
              (vui--rerender-instance instance)
              ;; Same function should be returned (eq)
              (expect (length captured-fns) :to-equal 2)
              (expect (eq (nth 0 captured-fns) (nth 1 captured-fns)) :to-be-truthy))
          (kill-buffer "*test-cb1*")))))

  (it "returns new function when deps change"
    (let ((captured-fns nil))
      (vui-defcomponent callback-deps ()
        :state ((id 1))
        :render (let ((cb (vui-use-callback (id)
                            (delete-item id))))
                  (push cb captured-fns)
                  (vui-text (number-to-string id))))
      (let ((instance (vui-mount (vui-component 'callback-deps) "*test-cb2*")))
        (unwind-protect
            (progn
              ;; First render
              (expect (length captured-fns) :to-equal 1)
              ;; Re-render with same deps
              (vui--rerender-instance instance)
              (expect (length captured-fns) :to-equal 2)
              (expect (eq (nth 0 captured-fns) (nth 1 captured-fns)) :to-be-truthy)
              ;; Change deps and re-render
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :id 2))
              (vui--rerender-instance instance)
              ;; Should get a NEW function (not eq)
              (expect (length captured-fns) :to-equal 3)
              (expect (eq (nth 0 captured-fns) (nth 2 captured-fns)) :to-be nil))
          (kill-buffer "*test-cb2*")))))

  (it "captures correct closure values"
    (let ((result nil))
      (vui-defcomponent callback-closure ()
        :state ((value 42))
        :render (let ((cb (vui-use-callback (value)
                            (setq result value))))
                  ;; Call the callback
                  (funcall cb)
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'callback-closure) "*test-cb3*")))
        (unwind-protect
            (expect result :to-equal 42)
          (kill-buffer "*test-cb3*"))))))

(describe "use-callback* and use-memo* comparison modes"
  (it "vui-use-callback* accepts bare eq as documented"
    ;; The documented syntax: :compare eq (unquoted)
    (let ((captured-fns nil))
      (vui-defcomponent callback-star-bare ()
        :state ((mode 'view))
        :render (let ((cb (vui-use-callback* (mode)
                            :compare eq
                            (ignore mode))))
                  (push cb captured-fns)
                  (vui-text "x")))
      (let ((instance (vui-mount (vui-component 'callback-star-bare)
                                 "*test-cbs1*")))
        (unwind-protect
            (progn
              (vui--rerender-instance instance)
              (expect (length captured-fns) :to-equal 2)
              (expect (nth 0 captured-fns) :to-be (nth 1 captured-fns)))
          (kill-buffer "*test-cbs1*")))))

  (it "vui-use-callback* works without :compare"
    (let ((captured-fns nil))
      (vui-defcomponent callback-star-default ()
        :state ((n 0))
        :render (let ((cb (vui-use-callback* (n)
                            (ignore n))))
                  (push cb captured-fns)
                  (vui-text "x")))
      (let ((instance (vui-mount (vui-component 'callback-star-default)
                                 "*test-cbs2*")))
        (unwind-protect
            (progn
              (vui--rerender-instance instance)
              (expect (length captured-fns) :to-equal 2)
              (expect (nth 0 captured-fns) :to-be (nth 1 captured-fns)))
          (kill-buffer "*test-cbs2*")))))

  (it "vui-use-memo* accepts bare eq as documented"
    (let ((compute-count 0))
      (vui-defcomponent memo-star-bare ()
        :state ((mode 'view))
        :render (let ((result (vui-use-memo* (mode)
                                :compare eq
                                (cl-incf compute-count)
                                (symbol-name mode))))
                  (vui-text result)))
      (let ((instance (vui-mount (vui-component 'memo-star-bare)
                                 "*test-memo-bare*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              ;; Same symbol - cached
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 1)
              ;; Different symbol - recompute
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :mode 'edit))
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 2))
          (kill-buffer "*test-memo-bare*")))))

  (it "vui-use-memo* works without :compare"
    (let ((compute-count 0))
      (vui-defcomponent memo-star-default ()
        :state ((n 0))
        :render (let ((result (vui-use-memo* (n)
                                (cl-incf compute-count)
                                (number-to-string n))))
                  (vui-text result)))
      (let ((instance (vui-mount (vui-component 'memo-star-default)
                                 "*test-memo-default*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 1))
          (kill-buffer "*test-memo-default*")))))

  (it "vui-use-memo* accepts a custom comparison function"
    (let ((compute-count 0))
      (vui-defcomponent memo-star-custom ()
        :state ((n 0))
        :render (let ((result (vui-use-memo* (n)
                                ;; Treat all deps as equal: never recompute
                                :compare (lambda (_old _new) t)
                                (cl-incf compute-count)
                                (number-to-string n))))
                  (ignore result)
                  (vui-text (number-to-string n))))
      (let ((instance (vui-mount (vui-component 'memo-star-custom)
                                 "*test-memo-custom*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              ;; Change deps; custom comparator says equal, so cached
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :n 1))
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 1))
          (kill-buffer "*test-memo-custom*"))))))

(describe "use-memo"
  (it "caches computed value across re-renders"
    (let ((compute-count 0))
      (vui-defcomponent memo-test ()
        :state ((count 0))
        :render (let ((expensive (vui-use-memo ()
                                   (setq compute-count (1+ compute-count))
                                   (* 2 42))))
                  (vui-text (format "%d-%d" count expensive))))
      (let ((instance (vui-mount (vui-component 'memo-test) "*test-memo1*")))
        (unwind-protect
            (progn
              ;; First render computes
              (expect compute-count :to-equal 1)
              (expect (buffer-string) :to-equal "0-84")
              ;; Re-render should NOT recompute (deps empty)
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :count 1))
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 1)
              (expect (buffer-string) :to-equal "1-84"))
          (kill-buffer "*test-memo1*")))))

  (it "recomputes when deps change"
    (let ((compute-count 0))
      (vui-defcomponent memo-deps ()
        :state ((multiplier 2))
        :render (let ((result (vui-use-memo (multiplier)
                                (setq compute-count (1+ compute-count))
                                (* multiplier 10))))
                  (vui-text (number-to-string result))))
      (let ((instance (vui-mount (vui-component 'memo-deps) "*test-memo2*")))
        (unwind-protect
            (progn
              ;; First render
              (expect compute-count :to-equal 1)
              (expect (buffer-string) :to-equal "20")
              ;; Re-render with same deps
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 1)
              ;; Change deps
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :multiplier 5))
              (vui--rerender-instance instance)
              (expect compute-count :to-equal 2)
              (expect (buffer-string) :to-equal "50"))
          (kill-buffer "*test-memo2*")))))

  (it "can memoize filtered lists"
    (let ((filter-count 0))
      (vui-defcomponent memo-filter ()
        :state ((items '("apple" "banana" "apricot")) (filter "ap"))
        :render (let ((filtered (vui-use-memo (items filter)
                                  (setq filter-count (1+ filter-count))
                                  (seq-filter (lambda (i) (string-prefix-p filter i)) items))))
                  (vui-text (string-join filtered ", "))))
      (let ((instance (vui-mount (vui-component 'memo-filter) "*test-memo3*")))
        (unwind-protect
            (progn
              (expect filter-count :to-equal 1)
              (expect (buffer-string) :to-equal "apple, apricot")
              ;; Re-render without changing filter deps
              (vui--rerender-instance instance)
              (expect filter-count :to-equal 1))
          (kill-buffer "*test-memo3*")))))

  (it "preserves cache with vui-update-props when deps unchanged"
    (let ((compute-count 0))
      (vui-defcomponent memo-update-props-test (value)
        :render (let ((result (vui-use-memo (value)
                                (setq compute-count (1+ compute-count))
                                (* value 10))))
                  (vui-text (number-to-string result))))
      (let ((instance (vui-mount (vui-component 'memo-update-props-test :value 3)
                                 "*test-memo-up1*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              (expect (buffer-string) :to-equal "30")
              ;; vui-update-props with same value - memo should NOT recompute
              (vui-update-props instance (list :value 3))
              (expect compute-count :to-equal 1)
              (expect (buffer-string) :to-equal "30")
              ;; vui-update-props with different value - memo should recompute
              (vui-update-props instance (list :value 7))
              (expect compute-count :to-equal 2)
              (expect (buffer-string) :to-equal "70"))
          (kill-buffer "*test-memo-up1*")))))

  (it "invalidates cache with vui-update even when deps unchanged"
    (let ((compute-count 0))
      (vui-defcomponent memo-update-test (value)
        :render (let ((result (vui-use-memo (value)
                                (setq compute-count (1+ compute-count))
                                (* value 10))))
                  (vui-text (number-to-string result))))
      (let ((instance (vui-mount (vui-component 'memo-update-test :value 3)
                                 "*test-memo-up2*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              (expect (buffer-string) :to-equal "30")
              ;; vui-update with same value - memo IS invalidated, recomputes
              (vui-update instance (list :value 3))
              (expect compute-count :to-equal 2)
              (expect (buffer-string) :to-equal "30"))
          (kill-buffer "*test-memo-up2*"))))))

(describe "deps comparison and text properties"
  (it "vui-use-memo recomputes when a dep string changes only in text properties"
    (let ((compute-count 0))
      (vui-defcomponent memo-face-dep (label)
        :render (let ((result (vui-use-memo (label)
                                (setq compute-count (1+ compute-count))
                                (substring-no-properties label))))
                  (vui-text result)))
      (let ((instance (vui-mount (vui-component 'memo-face-dep
                                   :label (propertize "hot" 'face 'error))
                                 "*test-memo-props*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              ;; same characters, different face: the dep DID change
              (vui-update-props instance
                                (list :label (propertize "hot" 'face 'success)))
              (expect compute-count :to-equal 2)
              ;; a fresh string with the same characters AND properties
              ;; is unchanged: stays cached
              (vui-update-props instance
                                (list :label (propertize "hot" 'face 'success)))
              (expect compute-count :to-equal 2))
          (kill-buffer "*test-memo-props*")))))

  (it "vui-use-callback regenerates when a dep string changes only in text properties"
    (let ((fns nil))
      (vui-defcomponent cb-face-dep (label)
        :render (progn
                  (push (vui-use-callback (label) (ignore label)) fns)
                  (vui-text "x")))
      (let ((instance (vui-mount (vui-component 'cb-face-dep
                                   :label (propertize "hot" 'face 'error))
                                 "*test-cb-props*")))
        (unwind-protect
            (progn
              (expect (length fns) :to-equal 1)
              ;; same characters, different face: must yield a NEW callback
              (vui-update-props instance
                                (list :label (propertize "hot" 'face 'success)))
              (expect (length fns) :to-equal 2)
              (expect (nth 0 fns) :not :to-be (nth 1 fns))
              ;; equal characters and properties: cached callback returned
              (vui-update-props instance
                                (list :label (propertize "hot" 'face 'success)))
              (expect (length fns) :to-equal 3)
              (expect (nth 0 fns) :to-be (nth 1 fns)))
          (kill-buffer "*test-cb-props*")))))

  (it "fresh but equal closures in deps still hit the cache"
    ;; A dep that is a closure built fresh on every render: `equal'
    ;; treats same-source closures with equal captured environments as
    ;; equal, so the memo stays cached.  This locks that behavior in -
    ;; the text-property-aware comparison must not regress it by
    ;; comparing functions with `eq'.
    (let ((compute-count 0))
      (vui-defcomponent memo-closure-dep (value)
        :render (let ((result (vui-use-memo ((lambda () (+ 1 2)))
                                (setq compute-count (1+ compute-count))
                                value)))
                  (vui-text (format "%s" result))))
      (let ((instance (vui-mount (vui-component 'memo-closure-dep :value "a")
                                 "*test-memo-closure*")))
        (unwind-protect
            (progn
              (expect compute-count :to-equal 1)
              (vui-update-props instance '(:value "b"))
              (expect compute-count :to-equal 1))
          (kill-buffer "*test-memo-closure*"))))))

(describe "use-async"
  (it "ignores resolve and reject from superseded loads"
    (let ((vui-render-delay nil)
          (loads nil)                   ; (KEY RESOLVE REJECT) per load
          (rendered nil))
      (vui-defcomponent async-supersede-test (k)
        :render (progn
                  (setq rendered (vui-use-async k
                                   (lambda (resolve reject)
                                     (push (list k resolve reject) loads))))
                  (vui-text (format "%s" (plist-get rendered :status)))))
      (let ((instance (vui-mount (vui-component 'async-supersede-test :k 'a)
                                 "*test-async-supersede*")))
        (unwind-protect
            (progn
              (expect (length loads) :to-equal 1)
              ;; Key changes before the first load settles
              (vui-update-props instance '(:k b))
              (expect (length loads) :to-equal 2)
              (expect (plist-get rendered :status) :to-be 'pending)
              ;; The superseded load rejecting must not clobber the new
              ;; entry, and must not start a churn of new loads
              (funcall (nth 2 (assq 'a loads)) "boom")
              (vui--rerender-instance instance)
              (expect (length loads) :to-equal 2)
              (expect (plist-get rendered :status) :to-be 'pending)
              (expect (plist-get rendered :error) :to-be nil)
              ;; A late resolve from the superseded load is ignored too
              (funcall (nth 1 (assq 'a loads)) "stale-data")
              (vui--rerender-instance instance)
              (expect (plist-get rendered :status) :to-be 'pending)
              ;; The current load still settles normally
              (funcall (nth 1 (assq 'b loads)) "fresh")
              (expect (plist-get rendered :status) :to-be 'ready)
              (expect (plist-get rendered :data) :to-equal "fresh"))
          (kill-buffer "*test-async-supersede*")))))

  (it "returns ready status when resolve called synchronously"
    (let ((result nil))
      (vui-defcomponent async-test-sync ()
        :render (progn
                  (setq result (vui-use-async 'test-key
                                 (lambda (resolve _reject)
                                   (funcall resolve "loaded data"))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-sync) "*test-async1*")))
        (unwind-protect
            (progn
              ;; Should be ready immediately since resolve was called synchronously
              (expect (plist-get result :status) :to-equal 'ready)
              (expect (plist-get result :data) :to-equal "loaded data"))
          (kill-buffer "*test-async1*")))))

  (it "returns pending then ready for async resolve"
    (let ((vui-render-delay nil)
          (result nil)
          (render-count 0)
          (stored-resolve nil))
      (vui-defcomponent async-test-ready ()
        :render (progn
                  (setq render-count (1+ render-count))
                  (setq result (vui-use-async 'test-key
                                 (lambda (resolve _reject)
                                   ;; Store resolve to call later (simulate async)
                                   (setq stored-resolve resolve))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-ready) "*test-async2*")))
        (unwind-protect
            (progn
              ;; Initially pending
              (expect (plist-get result :status) :to-equal 'pending)
              (expect render-count :to-equal 1)
              ;; Call resolve asynchronously
              (funcall stored-resolve "loaded data")
              ;; Should be ready now with data
              (expect (plist-get result :status) :to-equal 'ready)
              (expect (plist-get result :data) :to-equal "loaded data")
              (expect render-count :to-equal 2))
          (kill-buffer "*test-async2*")))))

  (it "returns cached result on re-render with same key"
    (let ((load-count 0)
          (result nil))
      (vui-defcomponent async-test-cache ()
        :state ((counter 0))
        :render (progn
                  (setq result (vui-use-async 'test-key
                                 (lambda (resolve _reject)
                                   (setq load-count (1+ load-count))
                                   (funcall resolve "data"))))
                  (vui-text (number-to-string counter))))
      (let ((instance (vui-mount (vui-component 'async-test-cache) "*test-async3*")))
        (unwind-protect
            (progn
              ;; First load should complete immediately (sync resolve)
              (expect load-count :to-equal 1)
              (expect (plist-get result :status) :to-equal 'ready)
              ;; Re-render by changing state
              (setf (vui-instance-state instance)
                    (plist-put (vui-instance-state instance) :counter 1))
              (vui--rerender-instance instance)
              ;; Should NOT trigger another load (cached)
              (expect load-count :to-equal 1)
              (expect (plist-get result :status) :to-equal 'ready))
          (kill-buffer "*test-async3*")))))

  (it "reloads when key changes"
    (let ((load-count 0)
          (key-value 1)
          (result nil))
      (vui-defcomponent async-test-key-change ()
        :render (progn
                  (setq result (vui-use-async (list 'data key-value)
                                 (lambda (resolve _reject)
                                   (setq load-count (1+ load-count))
                                   (funcall resolve (format "data-%d" key-value)))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-key-change) "*test-async4*")))
        (unwind-protect
            (progn
              ;; First load completes immediately
              (expect load-count :to-equal 1)
              (expect (plist-get result :data) :to-equal "data-1")
              ;; Change key and re-render
              (setq key-value 2)
              (vui--rerender-instance instance)
              ;; Should have loaded new data
              (expect load-count :to-equal 2)
              (expect (plist-get result :data) :to-equal "data-2"))
          (kill-buffer "*test-async4*")))))

  (it "handles reject callback"
    (let ((result nil))
      (vui-defcomponent async-test-reject ()
        :render (progn
                  (setq result (vui-use-async 'test-key
                                 (lambda (_resolve reject)
                                   (funcall reject "Something went wrong"))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-reject) "*test-async5*")))
        (unwind-protect
            (progn
              (expect (plist-get result :status) :to-equal 'error)
              (expect (plist-get result :error) :to-equal "Something went wrong"))
          (kill-buffer "*test-async5*")))))

  (it "handles errors thrown in loader"
    (let ((result nil))
      (vui-defcomponent async-test-error ()
        :render (progn
                  (setq result (vui-use-async 'test-key
                                 (lambda (_resolve _reject)
                                   (error "Test error"))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-error) "*test-async6*")))
        (unwind-protect
            (progn
              (expect (plist-get result :status) :to-equal 'error)
              (expect (plist-get result :error) :to-match "Test error"))
          (kill-buffer "*test-async6*")))))

  (it "supports multiple async calls in same component"
    (let ((result1 nil)
          (result2 nil))
      (vui-defcomponent async-test-multiple ()
        :render (progn
                  (setq result1 (vui-use-async 'key1
                                  (lambda (resolve _reject) (funcall resolve "data1"))))
                  (setq result2 (vui-use-async 'key2
                                  (lambda (resolve _reject) (funcall resolve "data2"))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-multiple) "*test-async7*")))
        (unwind-protect
            (progn
              (expect (plist-get result1 :status) :to-equal 'ready)
              (expect (plist-get result1 :data) :to-equal "data1")
              (expect (plist-get result2 :status) :to-equal 'ready)
              (expect (plist-get result2 :data) :to-equal "data2"))
          (kill-buffer "*test-async7*")))))

  (it "supports truly async operations with make-process"
    (let ((result nil))
      (vui-defcomponent async-test-process ()
        :render (progn
                  (setq result (vui-use-async 'echo-test
                                 (lambda (resolve reject)
                                   (make-process
                                    :name "test-echo"
                                    :command '("echo" "hello from process")
                                    :buffer nil
                                    :sentinel (lambda (proc _event)
                                                (if (eq 0 (process-exit-status proc))
                                                    (funcall resolve "process completed")
                                                  (funcall reject "process failed")))))))
                  (vui-text "test")))
      (let ((instance (vui-mount (vui-component 'async-test-process) "*test-async8*")))
        (unwind-protect
            (progn
              ;; Initially pending (process not finished yet)
              (expect (plist-get result :status) :to-equal 'pending)
              ;; Wait for process to complete, and for the render that
              ;; follows it
              (vui-test--wait-until
               (not (eq (plist-get result :status) 'pending)))
              ;; Should be ready now
              (expect (plist-get result :status) :to-equal 'ready)
              (expect (plist-get result :data) :to-equal "process completed"))
          (kill-buffer "*test-async8*"))))))

(describe "lifecycle hooks"
  ;; Disable idle rendering for tests - idle timers don't fire in batch mode
  (before-each
    (setq vui-render-delay nil))
  (after-each
    (setq vui-render-delay 0.01))

  (describe "on-mount"
    (it "is called when component first renders"
      (let ((mount-called nil))
        (vui-defcomponent test-mount-basic ()
          :on-mount (setq mount-called t)
          :render (vui-text "test"))
        (let ((instance (vui-mount (vui-component 'test-mount-basic) "*test-mount1*")))
          (unwind-protect
              (expect mount-called :to-be-truthy)
            (kill-buffer "*test-mount1*")))))

    (it "cleanup function is called when component unmounts"
      (let ((mount-called nil)
            (cleanup-called nil))
        (vui-defcomponent test-mount-cleanup ()
          :on-mount (progn
                      (setq mount-called t)
                      (lambda () (setq cleanup-called t)))
          :render (vui-text "child"))
        (vui-defcomponent test-mount-parent ()
          :state ((show-child t))
          :render (if show-child
                      (vui-component 'test-mount-cleanup)
                    (vui-text "hidden")))
        (let ((instance (vui-mount (vui-component 'test-mount-parent) "*test-mount2*")))
          (unwind-protect
              (progn
                (expect mount-called :to-be-truthy)
                (expect cleanup-called :to-be nil)
                ;; Hide the child
                (with-current-buffer "*test-mount2*"
                  (let ((vui--current-instance instance))
                    (vui-set-state :show-child nil)))
                ;; Cleanup should have been called
                (expect cleanup-called :to-be-truthy))
            (kill-buffer "*test-mount2*"))))))

  (describe "on-unmount"
    (it "is called when component is removed from tree"
      (let ((unmount-called nil))
        (vui-defcomponent test-unmount-child ()
          :on-unmount (setq unmount-called t)
          :render (vui-text "child"))
        (vui-defcomponent test-unmount-parent ()
          :state ((show-child t))
          :render (if show-child
                      (vui-component 'test-unmount-child)
                    (vui-text "hidden")))
        (let ((instance (vui-mount (vui-component 'test-unmount-parent) "*test-unmount1*")))
          (unwind-protect
              (progn
                (expect unmount-called :to-be nil)
                ;; Hide the child - should trigger unmount
                (with-current-buffer "*test-unmount1*"
                  (let ((vui--current-instance instance))
                    (vui-set-state :show-child nil)))
                ;; on-unmount should have been called
                (expect unmount-called :to-be-truthy))
            (kill-buffer "*test-unmount1*")))))

    (it "is called for nested children when parent unmounts"
      (let ((parent-unmount nil)
            (child-unmount nil))
        (vui-defcomponent test-nested-child ()
          :on-unmount (setq child-unmount t)
          :render (vui-text "nested"))
        (vui-defcomponent test-nested-parent ()
          :on-unmount (setq parent-unmount t)
          :render (vui-component 'test-nested-child))
        (vui-defcomponent test-nested-root ()
          :state ((show t))
          :render (if show
                      (vui-component 'test-nested-parent)
                    (vui-text "hidden")))
        (let ((instance (vui-mount (vui-component 'test-nested-root) "*test-unmount2*")))
          (unwind-protect
              (progn
                (expect parent-unmount :to-be nil)
                (expect child-unmount :to-be nil)
                ;; Hide parent - should unmount both parent and child
                (with-current-buffer "*test-unmount2*"
                  (let ((vui--current-instance instance))
                    (vui-set-state :show nil)))
                (expect parent-unmount :to-be-truthy)
                (expect child-unmount :to-be-truthy))
            (kill-buffer "*test-unmount2*")))))

    (it "does not remount when showing again after unmount"
      (let ((mount-count 0)
            (unmount-count 0))
        (vui-defcomponent test-toggle-child ()
          :on-mount (cl-incf mount-count)
          :on-unmount (cl-incf unmount-count)
          :render (vui-text "child"))
        (vui-defcomponent test-toggle-parent ()
          :state ((show t))
          :render (if show
                      (vui-component 'test-toggle-child)
                    (vui-text "hidden")))
        (let ((instance (vui-mount (vui-component 'test-toggle-parent) "*test-toggle*")))
          (unwind-protect
              (progn
                ;; Initial mount
                (expect mount-count :to-equal 1)
                (expect unmount-count :to-equal 0)
                ;; Hide
                (with-current-buffer "*test-toggle*"
                  (let ((vui--current-instance instance))
                    (vui-set-state :show nil)))
                (expect mount-count :to-equal 1)
                (expect unmount-count :to-equal 1)
                ;; Show again - should mount fresh
                (with-current-buffer "*test-toggle*"
                  (let ((vui--current-instance instance))
                    (vui-set-state :show t)))
                (expect mount-count :to-equal 2)
                (expect unmount-count :to-equal 1))
            (kill-buffer "*test-toggle*")))))))


(describe "renders for use-async loads that settle"
  (defvar vui-hooks-test--loads nil)
  (defvar vui-hooks-test--renders 0)
  (before-each
    (setq vui-hooks-test--loads nil
          vui-hooks-test--renders 0)
    (vui-defcomponent async-many ()
      :render (progn
                (cl-incf vui-hooks-test--renders)
                (vui-text
                 (format "%d" (cl-loop
                               for i below 5
                               count (eq 'ready
                                         (plist-get
                                          (vui-use-async i
                                            (lambda (resolve _)
                                              (push resolve
                                                    vui-hooks-test--loads)))
                                          :status)))))))
    (save-window-excursion
      (vui-mount (vui-component 'async-many) "*test-async-many*"))
    (setq vui-hooks-test--renders 0))
  (after-each
    (kill-buffer "*test-async-many*"))

  (it "is one in a batch"
    (let ((vui-render-delay nil))
      (vui-batch
        (dolist (resolve vui-hooks-test--loads)
          (funcall resolve t))
        (expect vui-hooks-test--renders :to-equal 0))
      (expect vui-hooks-test--renders :to-equal 1)
      (expect (with-current-buffer "*test-async-many*" (buffer-string))
              :to-equal "5")))

  (it "is one after `vui-render-delay'"
    ;; From another buffer, as a process sentinel runs
    (with-temp-buffer
      (let ((vui-render-delay 0.01))
        (dolist (resolve vui-hooks-test--loads)
          (funcall resolve t))
        (expect vui-hooks-test--renders :to-equal 0)
        (vui-test--wait-for-timers 0.03)
        (expect vui-hooks-test--renders :to-equal 1)))
    (expect (with-current-buffer "*test-async-many*" (buffer-string))
            :to-equal "5"))

  (it "is one each, right away, without a delay"
    (let ((vui-render-delay nil))
      (dolist (resolve vui-hooks-test--loads)
        (funcall resolve t))
      (expect vui-hooks-test--renders :to-equal 5))))

(describe "use-interval"
  (it "runs BODY in the component, from the latest render, until it returns :stop"
    (let ((vui-render-delay nil)
          (ticks 0))
      (vui-defcomponent interval-count ()
        :state ((n 0))
        :render (progn
                  (vui-use-interval () 0.01
                    (setq ticks (1+ ticks))
                    (vui-set-state :n (1+ n))
                    (when (>= (1+ n) 3) :stop))
                  (vui-text (number-to-string n))))
      (vui-mount (vui-component 'interval-count) "*test-interval-count*")
      (unwind-protect
          (with-current-buffer "*test-interval-count*"
            (vui-test--wait-until (equal (buffer-string) "3"))
            (expect (buffer-string) :to-equal "3")
            (expect ticks :to-equal 3)
            (vui-test--wait-for-timers 0.05)
            (expect ticks :to-equal 3))
        (kill-buffer "*test-interval-count*"))))

  (it "reaches :stop when SECONDS is below the render delay"
    (let ((vui-render-delay 0.03))
      (vui-defcomponent interval-slow-render ()
        :state ((n 0))
        :render (progn
                  (vui-use-interval () 0.01
                    (vui-set-state :n (1+ n))
                    (when (>= (1+ n) 3) :stop))
                  (vui-text (number-to-string n))))
      (vui-mount (vui-component 'interval-slow-render) "*test-interval-slow*")
      (unwind-protect
          (with-current-buffer "*test-interval-slow*"
            (vui-test--wait-until (equal (buffer-string) "3"))
            (expect (buffer-string) :to-equal "3"))
        (kill-buffer "*test-interval-slow*"))))

  (it "keeps ticking while BODY returns nil"
    (let ((vui-render-delay nil)
          (ticks 0))
      (vui-defcomponent interval-nil ()
        :render (progn
                  (vui-use-interval () 0.01
                    (setq ticks (1+ ticks))
                    nil)
                  (vui-text "x")))
      (vui-mount (vui-component 'interval-nil) "*test-interval-nil*")
      (unwind-protect
          (progn
            (vui-test--wait-until (>= ticks 3))
            (expect ticks :to-be-greater-than 2))
        (kill-buffer "*test-interval-nil*"))))

  (it "starts no timer while SECONDS is nil, and starts one when it is a number"
    (let ((vui-render-delay nil)
          (ticks 0)
          (set-secs nil))
      (vui-defcomponent interval-toggle ()
        :state ((secs nil))
        :render (progn
                  (setq set-secs (vui-async-callback (v) (vui-set-state :secs v)))
                  (vui-use-interval () secs
                    (setq ticks (1+ ticks)))
                  (vui-text "x")))
      (vui-mount (vui-component 'interval-toggle) "*test-interval-toggle*")
      (unwind-protect
          (progn
            (vui-test--wait-for-timers 0.05)
            (expect ticks :to-equal 0)
            (funcall set-secs 0.01)
            (vui-test--wait-until (>= ticks 2))
            (expect ticks :to-be-greater-than 1)
            ;; Back to nil stops it
            (funcall set-secs nil)
            (let ((seen ticks))
              (vui-test--wait-for-timers 0.05)
              (expect ticks :to-equal seen)))
        (kill-buffer "*test-interval-toggle*"))))

  (it "starts again when DEPS change after a :stop"
    (let ((vui-render-delay nil)
          (ticks 0)
          (set-round nil))
      (vui-defcomponent interval-deps ()
        :state ((round 0))
        :render (progn
                  (setq set-round (vui-async-callback (v) (vui-set-state :round v)))
                  (vui-use-interval (round) 0.01
                    (setq ticks (1+ ticks))
                    :stop)
                  (vui-text "x")))
      (vui-mount (vui-component 'interval-deps) "*test-interval-deps*")
      (unwind-protect
          (progn
            (vui-test--wait-until (= ticks 1))
            (vui-test--wait-for-timers 0.05)
            (expect ticks :to-equal 1)
            (funcall set-round 1)
            (vui-test--wait-until (= ticks 2))
            (vui-test--wait-for-timers 0.05)
            (expect ticks :to-equal 2))
        (kill-buffer "*test-interval-deps*"))))

  (it "stops on unmount"
    (let ((vui-render-delay nil)
          (ticks 0))
      (vui-defcomponent interval-unmount ()
        :render (progn
                  (vui-use-interval () 0.01
                    (setq ticks (1+ ticks)))
                  (vui-text "x")))
      (vui-mount (vui-component 'interval-unmount) "*test-interval-unmount*")
      (unwind-protect
          (progn
            (vui-test--wait-until (>= ticks 1))
            (vui-unmount "*test-interval-unmount*")
            (let ((seen ticks))
              (vui-test--wait-for-timers 0.05)
              (expect ticks :to-equal seen)))
        (kill-buffer "*test-interval-unmount*"))))

  (it "signals at render when SECONDS is not a positive number"
    (vui-defcomponent interval-zero ()
      :render (progn
                (vui-use-interval () 0 nil)
                (vui-text "x")))
    (unwind-protect
        (expect (vui-mount (vui-component 'interval-zero) "*test-interval-zero*")
                :to-throw 'wrong-type-argument)
      (kill-buffer "*test-interval-zero*")))

  (it "stops and reports once when BODY signals"
    (let* ((vui-render-delay nil)
           (ticks 0)
           (reports nil)
           (vui-event-error-handler
            (lambda (hook err _instance) (push (list hook err) reports))))
      (vui-defcomponent interval-error ()
        :render (progn
                  (vui-use-interval () 0.01
                    (setq ticks (1+ ticks))
                    (error "Tick failed"))
                  (vui-text "x")))
      (vui-mount (vui-component 'interval-error) "*test-interval-error*")
      (unwind-protect
          (progn
            (vui-test--wait-until (>= ticks 1))
            (vui-test--wait-for-timers 0.05)
            (expect ticks :to-equal 1)
            (expect (length reports) :to-equal 1)
            (expect (car (car reports)) :to-equal "vui-use-interval")
            (expect (cadr (car reports)) :to-equal '(error "Tick failed")))
        (kill-buffer "*test-interval-error*")))))

(describe "use-async in a component that skips renders"
  (defvar vui-hooks-test--resolve nil)
  (defvar vui-hooks-test--reject nil)
  (before-each
    (vui-defcomponent async-memo-leaf ()
      :memo t
      :render (let ((load (vui-use-async 'k
                            (lambda (resolve reject)
                              (setq vui-hooks-test--resolve resolve
                                    vui-hooks-test--reject reject)))))
                (vui-text (format "%s %s" (plist-get load :status)
                                  (or (plist-get load :data)
                                      (plist-get load :error))))))
    (vui-defcomponent async-plain-leaf ()
      :render (vui-component 'async-memo-leaf))
    (vui-defcomponent async-memo-parent ()
      :memo t
      :render (vui-component 'async-plain-leaf))
    (vui-defcomponent async-never-updates ()
      :should-update nil
      :render (vui-component 'async-memo-leaf))
    (vui-defcomponent async-memo-list (type)
      :render (vui-vstack (vui-component type) (vui-component type)))
    (vui-defcomponent async-memo-flex ()
      :render (vui-flex :width 40 :justify :end
                (vui-component 'async-memo-leaf))))

  (defun vui-hooks-test--settle (vnode settle)
    "Mount VNODE, call SETTLE, and return the text once it rendered."
    (save-window-excursion
      (vui-mount vnode "*test-async-memo*"))
    (unwind-protect
        (with-current-buffer "*test-async-memo*"
          (funcall settle)
          (vui-flush-sync)
          (buffer-substring-no-properties (point-min) (point-max)))
      (kill-buffer "*test-async-memo*")))

  (dolist (incremental '(nil t))
    (dolist (type '(async-memo-leaf async-memo-parent async-never-updates))
      (it (format "shows the data (%s, incremental %s)" type incremental)
        ;; Not inside `expect': on Emacs 29 it replaces a :type written in
        ;; it (`oclosure-lambda' does)
        (let ((vui-incremental-render incremental)
              (in-list (vui-component 'async-memo-list :type type)))
          (expect (vui-hooks-test--settle
                   (vui-component type)
                   (lambda () (funcall vui-hooks-test--resolve "data")))
                  :to-equal "ready data")
          (expect (vui-hooks-test--settle
                   in-list
                   (lambda () (funcall vui-hooks-test--resolve "data")))
                  :to-match "ready data"))))

    (it (format "shows the error (incremental %s)" incremental)
      (let ((vui-incremental-render incremental))
        (expect (vui-hooks-test--settle
                 (vui-component 'async-memo-leaf)
                 (lambda () (funcall vui-hooks-test--reject "no")))
                :to-equal "error no"))))

  (it "is laid out for the width of the data"
    (expect (vui-hooks-test--settle
             (vui-component 'async-memo-flex)
             (lambda () (funcall vui-hooks-test--resolve "much longer data")))
            :to-equal (string-pad "ready much longer data" 40 nil t)))

  (it "still skips the render once the data is shown"
    (let ((renders 0))
      (vui-defcomponent async-memo-counted ()
        :memo t
        :render (progn
                  (cl-incf renders)
                  (vui-use-async 'k
                    (lambda (resolve _) (setq vui-hooks-test--resolve resolve)))
                  (vui-text "x")))
      (vui-defcomponent async-memo-host (n)
        :render (vui-vstack (vui-text (format "%s" n))
                            (vui-component 'async-memo-counted)))
      (let ((instance (save-window-excursion
                        (vui-mount (vui-component 'async-memo-host :n 1)
                                   "*test-async-memo*"))))
        (unwind-protect
            (with-current-buffer "*test-async-memo*"
              (funcall vui-hooks-test--resolve 1)
              (vui-flush-sync)
              (expect renders :to-equal 2)
              (vui-set-props instance :n 2)
              (expect renders :to-equal 2))
          (kill-buffer "*test-async-memo*"))))))

;;; vui-hooks-test.el ends here
