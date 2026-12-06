;;; gdtoolkit.el --- Install and update gdtoolkit with uv -*- lexical-binding: t; -*-

;;; Commentary:

;; Helpers to install and update `gdtoolkit' (`gdformat', `gdlint', etc.)
;; via `uv tool'.

;;; Code:

(defgroup gdtoolkit nil
  "Manage `gdtoolkit' via `uv'."
  :group 'tools)

(defcustom gdtoolkit-package "gdtoolkit==4.*"
  "Package specifier passed to `uv tool'."
  :type 'string
  :group 'gdtoolkit)

(defun gdtoolkit--run (&rest args)
  "Run `uv' with ARGS in a compilation buffer."
  (unless (executable-find "uv")
    (user-error "Cannot find `uv' on `exec-path'"))
  (let ((default-directory (expand-file-name "~/")))
    (compilation-start
     (mapconcat #'shell-quote-argument
                (append '("uv") args '("--color=always"))
                " ")
     nil
     (lambda (_mode) "*gdtoolkit*"))))

;;;###autoload
(defun gdtoolkit-ensure ()
  "Install `gdtoolkit', or upgrade it if already installed."
  (interactive)
  (gdtoolkit--run "tool" "install" "--upgrade" gdtoolkit-package))

;;;###autoload
(defun gdtoolkit-install ()
  "Install `gdtoolkit' via `uv'."
  (interactive)
  (gdtoolkit--run "tool" "install" gdtoolkit-package))

;;;###autoload
(defun gdtoolkit-update ()
  "Upgrade `gdtoolkit' via `uv'."
  (interactive)
  (gdtoolkit--run "tool" "upgrade" gdtoolkit-package))

(provide 'gdtoolkit)
;;; gdtoolkit.el ends here
