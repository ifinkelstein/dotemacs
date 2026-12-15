;;; my-setup-shell.el -*- lexical-binding: t -*-

(message "Setting up the shells...")

;;** dwim-shell-command
;; convenient commands for working with the CLI
(use-package dwim-shell-command
  :defer 30 ;; wait to load, but I want the dwim commands available
  :bind (([remap shell-command] . dwim-shell-command)
         :map dired-mode-map
         ([remap dired-do-async-shell-command] . dwim-shell-command)
         ([remap dired-do-shell-command] . dwim-shell-command)
         ([remap dired-smart-shell-command] . dwim-shell-command))
  :config

  (defun dwim-shell-split-cue-to-flac ()
    "Convert all selected cue files to FLAC.

This function uses xld to convert marked cue files to FLAC

The function operates on marked files in Dired mode or the current file when
called interactively. Original files are preserved.
"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert cue to FLAC"
     "xld -f flac --profile 'ilya' -c '<<fne>>.cue' '<<fne>>.flac'"
     :utils "xld"))

  (defun dwim-shell-command-convert-movie-mp4 ()
    "Convert and compress video files to MP4 format using H.265 codec.

This function uses FFmpeg to convert marked video files to MP4 format with
H.265 (libx265) encoding for optimal compression. The conversion uses:
- CRF (Constant Rate Factor) of 25 for good quality/size balance
- 'slow' preset for better compression efficiency at the cost of encoding time
- Output files are named with '_compressed' suffix

The function operates on marked files in Dired mode or the current file when
called interactively. Original files are preserved.

Requires FFmpeg to be installed and available in PATH.

Example output: 'movie.avi' becomes 'movie_compressed.mp4'"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Compresses MP4s with libx265 using slow preset to bring down size"
     "ffmpeg -i '<<f>>' -c:v libx265 -crf 25 -preset slow '<<fne>>_compressed.mp4'"
     :utils "ffmpeg"))

  (defun dwim-shell-commands-video-to-h265 ()
    "Convert videos to h.265 format. Useful for compressing."
    (interactive)
    (dwim-shell-command-on-marked-files
     "video to h.265 compressed format"
     "ffmpeg -i '<<f>>' -c:v libx265 -crf 28 -c:a aac -b:a 128k '<<fne>>.mp4'"
     :utils "ffmpeg"))

  (defun dwim-shell-commands-docx-to-org ()
    "Convert docx(s)) to org."
    (interactive)
    (dwim-shell-command-on-marked-files
     "docx to org"
     "pandoc --extract-media=. --from=docx --to=org '<<f>>' > '<<fne>>.org'"
     :extensions "docx"
     :utils "pandoc"))

  (defun dwim-shell-commands-xls-to-csv ()
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert" "ssconvert '<<f>>' '<<fne>>.csv'"
     :utils "ssconvert"))

  (defun dwim-shell-command-print ()
    "Convert selected files to PDF (pandoc: org, md; soffice: others)
Spool to default printer using lp with double-sided printing on."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert to PDF via soffice and print file(s) to default printer."
     "if [[ '<<e>>' == 'pdf' ]]; then
  :
elif [[ '<<e>>' == 'org' || '<<e>>' == 'md' ]]; then
  pandoc '<<f>>' -o '<<fne>>.pdf'
else
  soffice --headless --convert-to pdf '<<f>>'
fi
lp -o sides=two-sided-long-edge '<<fne>>.pdf'
"
     :utils '("lp" "soffice" "pandoc")))

  (defun dwim-shell-command-ai-to-pdf ()
    "Convert AI files to PDF."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert AI to PDF"
     "gs -dNOPAUSE -dBATCH -sDEVICE=pdfwrite -sOutputFile=\"<<fne>>.pdf\" \"<<f>>\""
     :utils "gs"))

  (defun dwim-shell-command-reduce-PDF-size ()
    "Reduce PDF file size; images downsampled to 150 dpi.

If this doesn't work, then the file can be reduced further in Adobe Acrobat."
    (interactive)
    ;; https://askubuntu.com/questions/113544/how-can-i-reduce-the-file-size-of-a-scanned-pdf-file
    (dwim-shell-command-on-marked-files
     "Reduce PDF file size"
     "  gs -sDEVICE=pdfwrite -dCompatibilityLevel=1.4 -dPDFSETTINGS=/printer -dNOPAUSE -dQUIET -dBATCH -sOutputFile=\"<<fne>>.reduced.pdf\" \"<<f>>\""
     :utils "gs"))

  ;; Helper: convert to DOCX using a given reference template.
  ;; TEMPLATE is an expanded path string; LABEL is used in messages.
  (defun my--dwim-shell-commands-convert-to-docx (template label)
    "Convert file(s) to docx using TEMPLATE (full path).
LABEL appears in completion messages.
In dired buffers, convert marked files.
In org-mode, markdown-mode, or text-mode derivatives, convert current buffer.
For virtual buffers, output is saved to ~/Downloads with date-time.docx."
    (cond
     ;; Dired mode: use original behavior
     ((derived-mode-p 'dired-mode)
      (dwim-shell-command-on-marked-files
       (format "Convert to DOCX (%s)" label)
       (format "pandoc --reference-doc '%s' -i '<<f>>' -o '<<fne>>.docx'" template)
       :utils "pandoc"))
     ;; Text-based modes (org, markdown, text, etc.)
     ((derived-mode-p 'text-mode 'org-mode 'markdown-mode)
      (let* ((input-format (cond
                            ((derived-mode-p 'org-mode) "org")
                            ((derived-mode-p 'markdown-mode) "markdown")
                            (t "markdown")))
             (has-file (and buffer-file-name (file-exists-p buffer-file-name)))
             (input-file (if has-file
                             buffer-file-name
                           (let ((temp (make-temp-file "pandoc-input-" nil
                                                       (concat "." input-format))))
                             (write-region (point-min) (point-max) temp)
                             temp)))
             (output-file (if has-file
                              (concat (file-name-sans-extension buffer-file-name) ".docx")
                            (expand-file-name
                             (format-time-string "%Y-%m-%d-%H%M%S.docx")
                             "~/Downloads")))
             (command (format "pandoc --reference-doc '%s' -f %s -i '%s' -o '%s'"
                              template input-format input-file output-file)))
        (message "Converting to DOCX (%s)..." label)
        (if (zerop (call-process-shell-command command))
            (progn
              (unless has-file (delete-file input-file))
              (message "Created: %s" output-file))
          (error "Pandoc conversion failed"))))
     (t
      (user-error "Not in a supported mode (dired, org, markdown, or text)"))))

  (defun dwim-shell-commands-convert-to-nih-docx ()
    "Convert file(s) to docx using NIH template."
    (interactive)
    (my--dwim-shell-commands-convert-to-docx
     (expand-file-name "~/Work/80 other writing/80 letter-templates/nih-reference.docx")
     "NIH template"))
  ) ;;dwim-shell-command

;;* eshell and helpers

;;** eat
(use-package eat
  :commands (eat eat-eshell-mode)
  :custom-face
  (ansi-color-bright-blue ((t (:foreground "#00afff" :background "#00afff")))))

;;* ghostel (libghostty terminal)
(use-package ghostel
  :commands (ghostel ghostel-project ghostel-other)
  :bind (:map ghostel-mode-map
         ("C-g" . ghostel-send-C-c))
  :config
  ;; Click on a local file link opens it in its macOS default app;
  ;; shift-click opens it in Emacs (ghostel's stock behavior).
  (defun my-ghostel-link-local-file (url)
    "Return the local file path URL points to, or nil."
    (cond ((string-match ghostel--fileref-regex url)
           (match-string 1 url))
          ((string-match "\\`file://\\([^/]*\\)\\(/.*\\)" url)
           (and (ghostel--local-host-p (downcase (match-string 1 url)))
                (ghostel--file-uri-decode (match-string 2 url))))))

  (defun my-ghostel-open-link-externally (event)
    "Open the file link at EVENT with macOS `open'; other links as usual."
    (interactive "e")
    (let* ((url (ghostel--uri-at-pos (posn-point (event-start event))))
           (file (and url (my-ghostel-link-local-file url))))
      (if (and file (file-exists-p file))
          (call-process "open" nil 0 nil file)
        (ghostel--open-link url))))

  (keymap-set ghostel-link-map "<mouse-1>" #'my-ghostel-open-link-externally)
  ;; Suppress the global S-down-mouse-1 font menu over links.
  (keymap-set ghostel-link-map "S-<down-mouse-1>" #'ignore)
  (keymap-set ghostel-link-map "S-<mouse-1>" #'ghostel-open-link-at-click))

;;* Tramp
;; An easy way to manage files over ssh/scp
(use-package tramp
  :ensure nil
  :defer t
  :custom
  ;; set before tramp-cache loads so the cache is read from here
  (tramp-persistency-file-name (concat my-cache-dir "tramp"))
  ;; the most reliable tramp setup I have found (used at work every day...)
  (tramp-default-method "ssh")
  (tramp-copy-size-limit nil)
  (tramp-use-connection-share nil))

;; I recommend the following ~/.ssh/config settings be used with the tramp settings in this cfg:
;; Host *
;; ForwardAgent yes
;; AddKeysToAgent yes
;; ControlMaster auto
;; ControlPath ~/.ssh/master-%r@%h:%p
;; ControlPersist yes
;; ServerAliveInterval 10
;; ServerAliveCountMax 10
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(provide 'my-setup-shell)
