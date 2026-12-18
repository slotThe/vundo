;;; vundo-test.el --- Tests for vundo  -*- lexical-binding: t; -*-

;; Author: Yuan Fu <casouri@gmail.com>

;;; This file is NOT part of GNU Emacs

;;; Commentary:

;;; Code:

(require 'ert)
(require 'vundo)
(require 'vundo-diff)
(require 'subr-x)
(require 'cl-lib)

(ert-deftest vundo-test--mod-list ()
  "Tests for mod-list generation and incremental extension."
  (let* ((ul3 '(m3 m2 m1))
         (ul6 (append '(m6 m5 m4 nil) ul3))
         (ul9 (append '(m9 m8 m7 nil) ul6))
         (ml6 (vundo--mod-list-from ul6 7 nil))
         (ml9 (vundo--mod-list-from ul9 4 ml6)))
    (should (equal (mapcar #'vundo-m-undo-list ml6)
                   (list nil ul3 ul6)))
    (should (equal (mapcar #'vundo-m-undo-list ml9)
                   (list nil ul3 ul6 ul9)))

    (let ((ht6 (vundo--update-mapping ml6 nil 0)))
      (should (eq (gethash ul3 ht6) (aref ml6 1)))
      (should (eq (gethash ul6 ht6) (aref ml6 2)))

      (let ((ht9 (vundo--update-mapping ml9 ht6 3)))
        (should (eq (gethash ul9 ht9) (aref ml9 3))))

      (should (equal (mapcar #'vundo-m-idx ml9)
                     '(0 1 2 3))))))

(ert-deftest vundo-test--position-only-p ()
  "Tests for ‘vundo--position-only-p’."
  (let* ((ul1 '(9 nil 8 nil 7 nil))
         (ul2 '(9 nil 8 stuff nil 7 nil)))
    (should (vundo--position-only-p ul1))
    (should (vundo--position-only-p (nthcdr 2 ul1)))
    (should (vundo--position-only-p (nthcdr 4 ul1)))
    (should (vundo--position-only-p (last ul1)))

    (should (vundo--position-only-p ul2))
    (should (not (vundo--position-only-p (nthcdr 2 ul2))))
    (should (vundo--position-only-p (nthcdr 5 ul2)))))

(ert-deftest vundo-test--skip-position-only ()
  "Tests for skipping position-only records."
  (let* ((ul2 '(stuff nil 9 nil 8 stuff nil 7 nil)))
    (should (equal (length (vundo--mod-list-from ul2))
                   3))))

(defsubst vundo-test--buf-str-np ()
  "(buffer-substring-no-properties (point-min) (point-max))."
  (buffer-substring-no-properties
   (point-min) (point-max)))

(defsubst vundo-test--current-idx ()
  "(vundo-m-idx (vundo--current-node vundo--prev-mod-list))."
  (vundo-m-idx (vundo--current-node vundo--prev-mod-list)))

(defsubst vundo-test--last-idx ()
  "(vundo-m-idx (car (last vundo--prev-mod-list)))."
  (vundo-m-idx (aref vundo--prev-mod-list (1- (length vundo--prev-mod-list)))))

(defmacro vundo-test--setup (&rest body)
  "Setup and evaluate BODY."
  `(with-temp-buffer
     (buffer-enable-undo)
     (let ((vundo-glyph-alist vundo-unicode-symbols))
       ,@body)))

(ert-deftest vundo-test--1 ()
  "Tests for simple movements.
Tests backward/forward, previous/next, undo list trimming."
  (vundo-test--setup
   (insert "a")
   (undo-boundary)
   (undo)
   (undo-boundary)
   (insert "a")
   (undo-boundary)

   (with-current-buffer (vundo-1 (current-buffer))
     (should (equal (vundo-test--buf-str-np)
                    "○──○\n└──○"))
     (should (eq (vundo-test--current-idx) 3))

     (vundo-next 1)
     (should (eq (vundo-test--current-idx) 1))

     (vundo-backward 1)
     (should (eq (vundo-test--current-idx) 0))

     (vundo-forward 1)
     (should (eq (vundo-test--current-idx) 3))

     (dotimes (_ 20)
       (vundo-backward 1)
       (vundo-forward 1))
     (should (eq (length vundo--prev-mod-list) 4))

     (dotimes (_ 20)
       (vundo-next 1)
       (vundo-previous 1))
     (should (eq (length vundo--prev-mod-list) 4)))))

(defun vundo--file-content (file)
  "Return the content of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (vundo-test--buf-str-np)))

(defvar vundo--test-directory
  (or (and load-file-name
           (file-name-directory load-file-name))
      default-directory)
  "Path to test directory under project root.")

(defun vundo--test-file (file)
  "Return the content of FILE under test directory.
Sans ending newline."
  (string-trim (vundo--file-content
                (expand-file-name file vundo--test-directory))
               "\n"))

(defun vundo-test--insert (&rest strings)
  "Insert STRINGS, delimit them with (undo-boundary)."
  (let ((inhibit-read-only t))
    (dolist (str strings)
      (insert str)
      (undo-boundary))))

(ert-deftest vundo-test--truncated-before-navigation ()
  "An undo to a discarded root must not hide the remaining edits."
  (dolist (initial '("" "xy"))
    (vundo-test--setup
     (let ((buffer-undo-list t)) (insert initial))
     (delete-region (point-min) (point-max))
     (vundo-test--insert "ab")
     (let ((oldest buffer-undo-list))
       (vundo-test--insert "c")
       (let ((last-command nil)
             (this-command nil)
             (pending-undo-list nil))
         (undo 2))
       (undo-boundary)
       (with-current-buffer (vundo-1 (current-buffer))
         (should (= (vundo-test--current-idx) 0)))
       (setcdr (last buffer-undo-list (1+ (length oldest))) nil))
     (let ((tree (vundo-1 (current-buffer))))
       (with-current-buffer tree (vundo-backward 1))
       (should (equal (buffer-string) "abc"))
       (with-current-buffer tree (vundo-backward 1))
       (should (equal (buffer-string) "ab"))
       (with-current-buffer tree (vundo-forward 2))
       (should (equal (buffer-string) initial))))))

(ert-deftest vundo-test--truncated-during-navigation ()
  "Undo a whole replacement even if GC detached the preceding edit."
  (vundo-test--setup
   (vundo-test--insert "AAA")
   (let ((oldest buffer-undo-list))
     (delete-region 1 4)
     (vundo-test--insert "B" "C")
     (with-current-buffer (vundo-1 (current-buffer))
       (vundo-backward 1)
       (with-current-buffer vundo--orig-buffer
         (setcdr (last buffer-undo-list (1+ (length oldest))) nil))
       (vundo-backward 1)
       (with-current-buffer vundo--orig-buffer
         (should (equal (buffer-string) "AAA")))
       (vundo-backward 1)
       (with-current-buffer vundo--orig-buffer
         (should (equal (buffer-string) "")))
       (vundo-forward 3)))
   (should (equal (buffer-string) "BC"))))

(ert-deftest vundo-test--jump-over-empty-and-position-only ()
  "Count edits when jumping over extra boundaries and point records."
  (vundo-test--setup
   (vundo-test--insert "a" "b")
   (push nil buffer-undo-list)
   (push 1 buffer-undo-list)
   (undo-boundary)
   (vundo-test--insert "c")
   (with-current-buffer (vundo-1 (current-buffer))
     (vundo-backward 2)
     (with-current-buffer vundo--orig-buffer
       (should (equal (buffer-string) "a")))
     (vundo-forward 2))
   (should (equal (buffer-string) "abc"))))

(ert-deftest vundo-test--gc-during-jump ()
  "Keep the reverse path when GC runs during a multi-edit jump."
  (vundo-test--setup
   (vundo-test--insert "a" "b" "c")
   (let ((tree (vundo-1 (current-buffer))))
     (setq-local undo-limit 1)
     (add-hook 'after-change-functions (lambda (&rest _) (garbage-collect)) nil t)
     (with-current-buffer tree (vundo-backward 3))
     (should (equal (buffer-string) ""))
     (with-current-buffer tree (vundo-forward 3))
     (should (equal (buffer-string) "abc")))))

(ert-deftest vundo-test--failed-jump ()
  "An invalid undo position must not leave a partial edit."
  (vundo-test--setup
   (vundo-test--insert "abc")
   (push '(5 . 6) buffer-undo-list)
   (undo-boundary)
   (vundo-test--insert "d")
   (let ((history buffer-undo-list))
     (with-current-buffer (vundo-1 (current-buffer))
       (should-error (vundo-backward 2)))
     (should (equal (buffer-string) "abcd"))
     (should (eq buffer-undo-list history)))))

(ert-deftest vundo-test--interrupted-jump ()
  "Cancel the whole jump when interrupted between edits."
  (vundo-test--setup
   (vundo-test--insert "a" "b" "c")
   (let ((history buffer-undo-list)
         interrupted)
     (add-hook 'after-change-functions
               (lambda (&rest _)
                 (unless interrupted (setq interrupted t quit-flag t)))
               nil t)
     (with-current-buffer (vundo-1 (current-buffer))
       (should (condition-case nil (progn (vundo-backward 3) nil)
                 (quit t))))
     (should (equal (buffer-string) "abc"))
     (should (= (point) 4))
     (should (eq buffer-undo-list history)))))

(ert-deftest vundo-test--respect-narrowing ()
  "Allow local undo and cancel a jump that crosses the restriction."
  (vundo-test--setup
   (vundo-test--insert "a" "b" "c")
   (narrow-to-region 2 4)
   (let ((tree (vundo-1 (current-buffer)))
         (history buffer-undo-list)
         (vundo-widen-on-undo nil))
     (with-current-buffer tree
       (should-error (vundo-stem-root) :type 'user-error)
       (should (= (vundo-test--current-idx) 3)))
     (should (eq buffer-undo-list history))
     (should (equal (buffer-string) "bc"))
     (with-current-buffer tree (vundo-backward 1))
     (should (equal (buffer-string) "b")))))

(ert-deftest vundo-test--temporary-widening ()
  "Undo and redo outside the restriction without losing the visible text."
  (vundo-test--setup
   (vundo-test--insert "a" "b" "c" "d")
   (narrow-to-region 2 3)
   (let ((tree (vundo-1 (current-buffer)))
         (vundo-widen-on-undo t))
     (with-current-buffer tree (vundo-backward 1))
     (should (equal (buffer-string) "b"))
     (should (equal (save-restriction (widen) (buffer-string)) "abc"))
     (with-current-buffer tree (vundo-forward 1))
     (should (equal (buffer-string) "b"))
     (should (equal (save-restriction (widen) (buffer-string)) "abcd")))))

(defun vundo-test--exec (cmds)
  "Run commands in CMDS like interactive commands."
  (dolist (cmd cmds)
    (setq last-command this-command)
    (setq this-command cmd)
    (run-hooks 'pre-command-hook)
    (command-execute cmd)
    (run-hooks 'post-command-hook)
    (undo-boundary)))

(ert-deftest vundo-test--2 ()
  "This tests high trees (100 nodes tall)."
  (vundo-test--setup
   (dotimes (_ 100)
     (vundo-test--insert "a"))
   (with-current-buffer (vundo-1 (current-buffer))
     (vundo-backward 50))
   (dotimes (_ 50)
     (vundo-test--insert "a"))

   (with-current-buffer (vundo-1 (current-buffer))
     (should (equal (vundo-test--buf-str-np)
                    (vundo--test-file "test-2.txt")))
     (should (eq (vundo-test--last-idx) 200))

     (vundo-backward 50)
     (should (eq (vundo-test--last-idx) 250))

     (vundo-forward 1)
     (vundo-next 1)
     (should (eq (vundo--get-node-at-point)
                 (aref vundo--prev-mod-list 51)))

     (dotimes (_ 20)
       (vundo-previous 1)
       (vundo-next 1))
     (should (eq (vundo--get-node-at-point)
                 (aref vundo--prev-mod-list 51)))

     (dotimes (_ 20)
       (vundo-forward 49)
       (vundo-backward 49))
     (should (eq (vundo--get-node-at-point)
                 (aref vundo--prev-mod-list 51))))))

(ert-deftest vundo-test--3 ()
  "This tests regional undos."
  ;; Emacs do weird things with region and mark in batch mode. Not
  ;; sure the reason, but in batch mode the first undo we perform is
  ;; not regional, and the test will fail.
  (ert--skip-unless (not noninteractive))
  (vundo-test--setup
   (vundo-test--insert "a" "b" "c" "d" "e")
   ;; Undo in region that covers "ab".
   (vundo-test--exec '(move-beginning-of-line
                       push-mark-command
                       forward-char
                       forward-char
                       undo))
   (should (equal (vundo-test--buf-str-np) "acde"))
   ;; The regional undo should create a new node.
   (with-current-buffer (vundo-1 (current-buffer))
     (should (equal (vundo-test--buf-str-np)
                    "○──○──○──○──○──○──○"))
     (vundo-backward 1))
   (should (equal (vundo-test--buf-str-np) "abcde"))

   (vundo-test--exec '(move-end-of-line))
   (vundo-test--insert "f" "g" "h")
   (with-current-buffer (vundo-1 (current-buffer))
     (should (eq (vundo-test--current-idx) 10)))))

(defun vundo-test--count (string buffer)
  "Return the count of STRING in BUFFER."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((count 0))
      (while (search-forward string nil t)
        (cl-incf count))
      count)))

(ert-deftest vundo-test--4 ()
  "This tests large buffers."
  (vundo-test--setup
   (let ((undo-limit most-positive-fixnum)
         (undo-strong-limit most-positive-fixnum)
         (inhibit-read-only t))
     (dotimes (_1 100)
       (dotimes (_2 5000)
         ;; Not DRY, but I like to write it.
         (insert "TANK!THE!BEST!"))
       (insert "\n")
       (undo-boundary))
     (should (eq (vundo-test--count
                  "TANK!THE!BEST!" (current-buffer))
                 500000))
     (with-current-buffer (vundo-1 (current-buffer))
       (should (eq (length vundo--prev-mod-list) 101))
       (dotimes (_ 50)
         (vundo-backward 1)))
     ;; Test if the buffer content is as expected.
     (should (eq (vundo-test--count
                  "TANK!THE!BEST!" (current-buffer))
                 250000))
     ;; Create a new branch
     (dotimes (_1 50)
       (dotimes (_2 5000)
         (insert "WO QUI NON COIN"))
       (insert "\n")
       (undo-boundary))
     ;; Go back to the tip of the original branch.
     (with-current-buffer (vundo-1 (current-buffer))
       (should (eq (length vundo--prev-mod-list) 201))
       (dotimes (_ 49)
         (vundo-backward 1))
       (vundo-next 1)
       (dotimes (_ 50)
         (vundo-forward 1)))
     ;; And check if the buffer content is as expected.
     (should (eq (vundo-test--count
                  "TANK!THE!BEST!" (current-buffer))
                 500000)))
   (garbage-collect)))

(ert-deftest vundo-test--goto-last-saved-refresh ()
  "On stale vundo buffers, goto-last-saved should just refresh."
  (vundo-test--setup
   (insert "A") (undo-boundary)
   (push (cons t (current-time)) buffer-undo-list) (undo-boundary)
   (insert "B") (undo-boundary)
   (with-current-buffer (vundo-1 (current-buffer))
     (with-current-buffer vundo--orig-buffer
       (goto-char (point-max))
       (insert "C")
       (undo-boundary))
     (should (equal (vundo-goto-last-saved 1) "Refresh")))))

(ert-deftest vundo-test--diff-refresh-stale-marked-node ()
  "`vundo-diff' should refresh and not produce a diff on stale vundo buffer."
  (vundo-test--setup
   (insert "A") (undo-boundary)
   (insert "B") (undo-boundary)
   (with-current-buffer (vundo-1 (current-buffer))
     (let* ((oname (buffer-name vundo--orig-buffer))
            (diff-buf-name (concat "*vundo-diff-" oname "*")))
       ;; Mark tip (B), move back to (A).
       (vundo-diff-mark)
       (vundo-backward 1)
       ;; Make vundo buffer stale.
       (with-current-buffer vundo--orig-buffer
         (push (cons t (current-time)) buffer-undo-list))
       ;; Ensure we start clean.
       (when-let ((buf (get-buffer diff-buf-name)))
         (kill-buffer buf))
       (should-not (get-buffer diff-buf-name))
       ;; Make sure entire command is skipped after refresh.
       (should (equal (vundo-diff) "Refresh"))
       (should-not (get-buffer diff-buf-name))))))

(ert-deftest vundo-test--diff-stale-marked-node-no-possible-route ()
  "`vundo-diff' should tolerate stale marked nodes."
  (vundo-test--setup
   (insert "A") (undo-boundary)
   (insert "B") (undo-boundary)
   (with-current-buffer (vundo-1 (current-buffer))
     ;; Make vundo buffer stale by editing the original buffer.
     (with-current-buffer vundo--orig-buffer
       (let ((inhibit-read-only t))
         (setq-local buffer-read-only nil)
         (goto-char (point-max))
         (insert "C")
         (undo-boundary)))
     ;; Mark while stale.
     (vundo-diff-mark)
     ;; Run a normal vundo command to trigger refresh.
     (should (equal (vundo-backward 1) "Refresh"))
     ;; Should not error.  Regression test -- previously,
     ;; vundo signalled (error "No possible route").
     (should-not (condition-case err
                     (progn (vundo-diff) nil)
                   (error err))))))

(provide 'vundo-test)

;;; vundo-test.el ends here
