;;; my-utils.el
;;; Commentary:

;; personal util functions, etc.

;;; Code:

(defun latrokles/utils/now-isoformat ()
  (format-time-string "%Y-%m-%dT%T%Z"
		      (truncate (float-time))))

(defun latrokles/utils/grep (dir regex)
  (let* ((dir-path (concat (expand-file-name dir) "/*"))
	 (cmd (concat "grep -li '" regex "' " dir-path)))
    (split-string (shell-command-to-string cmd)
		  "\n"
		  t)))

(provide 'my-utils)
