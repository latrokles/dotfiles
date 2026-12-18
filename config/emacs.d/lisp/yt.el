
(setq yt/user-agent "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/70.0.3538.77 Safari/537.36")
(setq yt/url "https://www.youtube.com/youtubei/v1/search?")

(defun yt/search (query)
  (shell-command


(provide 'yt)
