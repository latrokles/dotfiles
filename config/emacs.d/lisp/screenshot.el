;;; screenshot.el
;;; Commentary:

;; screenshot management

;;; Code:

(setq screenshots-img-dir "~/Desktop/screenshots")
(setq screenshots-txt-dir "~/Desktop/screenshots/_txt")

;; ensure the screenshot directories exist
(make-directory (expand-file-name screenshots-img-dir) t)
(make-directory (expand-file-name screenshots-txt-dir) t)


(defun latrokles/screenshot ()
  (interactive)
  (let* ((filename (concat "screenshot-" (latrokles/utils/now-isoformat)))
	 (img-filename (concat filename ".png"))
	 (img-filepath (file-name-concat (expand-file-name screenshots-img-dir)
					 img-filename))
	 (txt-filename (concat filename ".txt"))
	 (txt-filepath (file-name-concat (expand-file-name screenshots-txt-dir)
					 txt-filename)))
    (latrokles/screenshot-take img-filepath)
    (latrokles/screenshot>txt img-filepath txt-filepath)

    ; return img-filepath and txt-filepath
    (list img-filepath txt-filepath)))

(defun latrokles/screenshot>txt ()
  (interactive)
  (find-file (nth 1 (latrokles/screenshot))))

(defun latrokles/screenshot-insert-text ()
  )

(defun latrokles/screenshot-take (img-filepath)
  (cond
   ((eq system-type 'darwin)
    (latrokles/screenshot-take-darwin img-filepath))
   ((eq system-type 'berkeley-unix)
    (latrokles/screenshot-take-bsd img-filepath))))

(defun latrokles/screenshot-take-darwin (img-filepath)
  (shell-command (concat "screencapture -is "
			 (expand-file-name img-filepath))))

(defun latrokles/screenshot-take-bsd (img-filepath)
  (shell-command (concat "scrot -s -f "
			 (expand-file-name img-filepath))))

(defun latrokles/screenshot>txt (img-filepath txt-filepath)
  ;; tesseract FILE OUTPUTBASE
  ;; maybe default to vision framework script on macos
  (shell-command (concat "tesseract "
			 (expand-file-name img-filepath)
			 " "
			 (expand-file-name (file-name-sans-extension txt-filepath)))))

(defun latrokles/screenshot-find (regex)
  (interactive "sEnter regext (string): ")
  (let* ((txt-files (latrokles/utils/grep screenshots-txt-dir regex))       ; find regex match on each img>txt file
	 (img-files (latrokles/_screenshot-txt-files>img-files txt-files))) ; convert the match txt file into the img file name
    ;; open every img found in a buffer
    (dolist (img img-files)
      (find-file img))))

(defun latrokles/_screenshot-txt-files>img-files (txt-files)
  (let* ((txt-file-names (mapcar (lambda (txt-path) (file-name-nondirectory txt-path)) txt-files))
	 (img-file-names (mapcar (lambda (txt-file-name) (string-replace ".txt" ".png" txt-file-name)) txt-file-names)))
    (mapcar (lambda (img-file-name) (expand-file-name (file-name-concat screenshots-img-dir img-file-name)))
	    img-file-names)))

(provide 'screenshot)
