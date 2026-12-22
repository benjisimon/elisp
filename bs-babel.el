;;; bs-babel.el --- Additions to org-babel  -*- lexical-binding: t; -*-

(require 'subr-x)

(defvar org-babel-remote-temporary-directory)

(defvar bs-babel-remote-temp-directories (make-hash-table :test #'equal)
  "The temp directory chosen for each remote host, keyed by TRAMP prefix.")

(defun bs-babel-remote-tmpdir (host)
  "Return HOST's $TMPDIR as a directory name, or nil if it has none.
HOST is a TRAMP prefix such as \"/ssh:me@box:\"."
  (let* ((default-directory host)
         (tmpdir (string-trim (shell-command-to-string "echo $TMPDIR"))))
    (unless (string-empty-p tmpdir)
      (file-name-as-directory tmpdir))))

(defun bs-babel-remote-temp-directory (host)
  "Return the directory on HOST where org-babel should write temp files.
That's `org-babel-remote-temporary-directory' when HOST has it, and
otherwise HOST's $TMPDIR.  HOST is a TRAMP prefix such as
\"/ssh:me@box:\".  The answer is remembered for each HOST."
  (or (gethash host bs-babel-remote-temp-directories)
      (puthash host
               (if (file-directory-p
                    (concat host org-babel-remote-temporary-directory))
                   org-babel-remote-temporary-directory
                 (or (bs-babel-remote-tmpdir host)
                     org-babel-remote-temporary-directory))
               bs-babel-remote-temp-directories)))

;;;###autoload
(defun bs-babel-temp-file-on-host (fn &rest args)
  "Call FN, `org-babel-temp-file', with ARGS, using a temp directory
that exists on the remote host.

Org-babel writes remote temp files to /tmp, so blocks that run on a
host without /tmp (Termux, say) fail.  Use as :around advice on
`org-babel-temp-file'."
  (let* ((host (file-remote-p default-directory))
         (org-babel-remote-temporary-directory
          (if host
              (bs-babel-remote-temp-directory host)
            org-babel-remote-temporary-directory)))
    (apply fn args)))

(provide 'bs-babel)
