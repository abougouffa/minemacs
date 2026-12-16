;;; bisect-packages.el --- Find the package causing a bug, like git bisect -*- lexical-binding: t; -*-

;; Author: Abdelhak Bougouffa
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint, convenience
;; URL: https://github.com/abougouffa/minemacs

;;; Commentary:

;; When a bug goes away with "emacs -Q" but happens with your configuration,
;; `bisect-packages' finds the installed package responsible for it.
;;
;; It starts new Emacs instances with your usual configuration, but with half of
;; the remaining suspect packages disabled each time. After each test, close the
;; instance and tell whether the bug was present. About log2(N) tests are needed
;; for N packages.
;;
;; The suspects are the packages activated by package.el in the current session.
;; In the test instances, they are disabled via `package-load-list', and their
;; `use-package' blocks get `:disabled' (blocks named after a disabled package,
;; or that `:ensure' one). The dependencies of the enabled packages are always
;; enabled with them. Code outside `use-package' that requires a disabled package
;; will still fail in the test instances; ignore those errors.

;;; Code:

(require 'package)
(require 'seq)

(defgroup bisect-packages nil "Find the package causing a bug." :group 'maint)

(defcustom bisect-packages-emacs-args nil
  "Extra command line arguments for the Emacs test instances."
  :type '(repeat string))

(defcustom bisect-packages-env-vars '("MINEMACS_DISABLED_PACKAGES")
  "Extra environment variables that get the list of disabled packages.
The space-separated list of disabled packages is appended to their value in the
test instances. For example, MinEmacs users can add
\"MINEMACS_DISABLED_PACKAGES\", so MinEmacs knows about the disabled packages."
  :type '(repeat string))

(defvar bisect-packages--suspects nil "Packages that may cause the bug.")
(defvar bisect-packages--base nil "Packages kept enabled (the bug needs more than these).")
(defvar bisect-packages--tested nil "Suspects enabled in the current test, nil for the first test.")
(defvar bisect-packages--all nil "All the packages being bisected.")
(defvar bisect-packages--file nil "File to visit in the test instances.")
(defvar bisect-packages--dir nil "Directory of the wrapper init files.")
(defvar bisect-packages--step 0 "Number of the current test.")

(defun bisect-packages--log (fmt &rest args)
  "Log FMT with ARGS to the *bisect-packages* buffer and the echo area."
  (let ((msg (apply #'format fmt args)))
    (with-current-buffer (get-buffer-create "*bisect-packages*")
      (goto-char (point-max))
      (insert msg "\n"))
    (message "bisect-packages: %s" msg)))

(defun bisect-packages--with-deps (packages)
  "Return the suspects among PACKAGES and their (recursive) dependencies."
  (let (result)
    (while packages
      (let ((pkg (pop packages)))
        (unless (memq pkg result)
          (push pkg result)
          (when-let* ((desc (cadr (assq pkg package-alist))))
            (setq packages (append (mapcar #'car (package-desc-reqs desc)) packages))))))
    (seq-intersection bisect-packages--all result)))

(defun bisect-packages--write-wrapper ()
  "Write the init files of the test instances, return their directory.
They load your init files, disabling the packages listed in the environment
variable BISECT_PACKAGES_DISABLED."
  (let ((dir (make-temp-file "bisect-packages-" t))
        (disable '(dolist (pkg (split-string (or (getenv "BISECT_PACKAGES_DISABLED") "")))
                    (push (list (intern pkg) nil) package-load-list))))
    (with-temp-file (expand-file-name "early-init.el" dir)
      (insert ";; -*- lexical-binding: t; -*-\n")
      (pp `(progn
             (setq user-emacs-directory ,user-emacs-directory
                   package-user-dir ,package-user-dir)
             (defvar package-load-list '(all))
             ,disable
             ,(when (and early-init-file (file-exists-p early-init-file))
                `(load ,early-init-file nil t))
             ,disable ; Again, in case your early-init file changed it
             (setq package-quickstart nil) ; The quickstart file ignores `package-load-list'
             ;; Disable the `use-package' blocks of the disabled packages
             (with-eval-after-load 'use-package-core
               (advice-add
                'use-package :around
                (lambda (fn name &rest args)
                  (let ((disabled (mapcar #'intern (split-string (or (getenv "BISECT_PACKAGES_DISABLED") ""))))
                        (ensure (cadr (memq :ensure args))))
                    (when (or (memq name disabled) (memq (car-safe ensure) disabled) (memq ensure disabled))
                      (push :disabled args))
                    (apply fn name args))))))
          (current-buffer)))
    (with-temp-file (expand-file-name "init.el" dir)
      (insert ";; -*- lexical-binding: t; -*-\n")
      (pp `(progn
             (setq user-init-file ,user-init-file)
             ,(when (and user-init-file (file-exists-p user-init-file))
                `(load ,user-init-file nil t)))
          (current-buffer)))
    dir))

(defun bisect-packages--run-test ()
  "Start an Emacs instance with only the base and tested packages enabled."
  (let* ((others (seq-difference (mapcar #'car package-alist) bisect-packages--all)) ; Never disabled
         (enabled (bisect-packages--with-deps (append bisect-packages--base bisect-packages--tested others)))
         (disabled (mapconcat #'symbol-name (seq-difference bisect-packages--all enabled) " "))
         (process-environment
          (append (mapcar (lambda (var) (format "%s=%s %s" var (or (getenv var) "") disabled))
                          (cons "BISECT_PACKAGES_DISABLED" bisect-packages-env-vars))
                  process-environment))
         (program (expand-file-name invocation-name invocation-directory))
         (args (append (list (concat "--init-directory=" bisect-packages--dir))
                       (unless (display-graphic-p) '("-nw"))
                       bisect-packages-emacs-args
                       (and bisect-packages--file (list bisect-packages--file))))
         (proc (if (display-graphic-p)
                   (make-process :name "bisect-packages" :command (cons program args) :noquery t)
                 (require 'term) ; In a terminal, run the instance in a terminal emulator
                 (get-buffer-process (pop-to-buffer (apply #'make-term "bisect-packages-test" program nil args))))))
    (setq bisect-packages--step (1+ bisect-packages--step))
    (bisect-packages--log "Test #%d: %s" bisect-packages--step
                          (if bisect-packages--tested
                              (format "%d suspects left, enabling: %s" (length bisect-packages--suspects)
                                      (mapconcat #'symbol-name bisect-packages--tested " "))
                            "all packages disabled"))
    (message "bisect-packages: Check for the bug in the new Emacs instance, then close it.")
    (add-function :after (process-sentinel proc)
                  (lambda (proc _event)
                    (unless (process-live-p proc) (run-at-time 0 nil #'bisect-packages--ask))))))

(defun bisect-packages--ask ()
  "Ask whether the bug was present in the last test, and continue."
  (pcase (car (read-multiple-choice (format "Test #%d, was the bug present?" bisect-packages--step)
                                    '((?b "bad" "The bug was present")
                                      (?g "good" "The bug wasn't present")
                                      (?r "rerun" "Run the same test again")
                                      (?q "quit" "Abort the bisection"))))
    (?r (setq bisect-packages--step (1- bisect-packages--step)) (bisect-packages--run-test))
    (?q (bisect-packages--log "Aborted."))
    (answer (bisect-packages--next (eq answer ?b)))))

(defun bisect-packages--next (bad)
  "Update the suspects after a test (BAD when the bug was present), continue."
  (cond
   ;; First test, all packages disabled: the bug shouldn't be present
   ((and (null bisect-packages--tested) bad)
    (bisect-packages--log "The bug happens with all packages disabled, it isn't caused by a package."))
   ;; The culprit is in the tested half
   (bad (setq bisect-packages--suspects bisect-packages--tested))
   ;; The culprit is in the other half, keep the tested half enabled (in case
   ;; the bug needs two packages)
   (bisect-packages--tested
    (setq bisect-packages--base (append bisect-packages--base bisect-packages--tested)
          bisect-packages--suspects (seq-difference bisect-packages--suspects bisect-packages--tested))))
  (unless (and (null bisect-packages--tested) bad)
    (if (cdr bisect-packages--suspects)
        (progn (setq bisect-packages--tested (seq-take bisect-packages--suspects (/ (1+ (length bisect-packages--suspects)) 2)))
               (bisect-packages--run-test))
      (bisect-packages--log "The bug is caused by `%s'." (car bisect-packages--suspects))
      (display-buffer "*bisect-packages*"))))

;;;###autoload
(defun bisect-packages (file)
  "Find the package causing a bug, like \"git bisect\".
Emacs instances are started with your configuration and half of the suspect
packages disabled, visiting FILE when non-nil. Close each instance after
checking for the bug, then tell whether it was present."
  (interactive (list (let ((file (read-file-name "File to open in the test instances (empty for none): "
                                                 nil "" nil (and buffer-file-name (file-name-nondirectory buffer-file-name)))))
                       (unless (string-empty-p file) (expand-file-name file)))))
  (setq bisect-packages--all (reverse package-activated-list)
        bisect-packages--suspects bisect-packages--all
        bisect-packages--base nil
        bisect-packages--tested nil
        bisect-packages--file file
        bisect-packages--step 0
        bisect-packages--dir (bisect-packages--write-wrapper))
  (unless bisect-packages--all (user-error "No package is activated in this session"))
  (with-current-buffer (get-buffer-create "*bisect-packages*") (erase-buffer))
  (bisect-packages--log "Bisecting %d packages" (length bisect-packages--all))
  (bisect-packages--run-test))

(provide 'bisect-packages)
;;; bisect-packages.el ends here
