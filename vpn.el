;;; vpn.el --- Manage VPN connections via nmcli -*- lexical-binding: t -*-

;; Author: Hien Huynh-Minh
;; Version: 0.1
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools, network
;; URL: https://github.com/hienhm2212/vpn.el

;;; Commentary:

;; Simple VPN management for Emacs using NetworkManager (nmcli).
;; Provides commands to list, connect and disconnect VPNs.

;;; Code:

(require 'seq)
(require 'tabulated-list)

(defgroup vpn nil
  "VPN management via NetworkManager."
  :group 'tools)

;;; ============================================================================
;;; Helper Functions
;;; ============================================================================

(defun vpn--nmcli (args)
  "Run nmcli with ARGS and return output."
  (with-temp-buffer
    (apply #'call-process "nmcli" nil t nil args)
    (buffer-string)))

(defun vpn--run-nmcli-async (args message)
  "Run nmcli with ARGS asynchronously and refresh VPN buffer on exit.
Display MESSAGE while running."
  (message "%s" message)
  (make-process
   :name "vpn-nmcli"
   :buffer "*vpn*"
   :command (cons "nmcli" args)
   :sentinel
   (lambda (_proc _event)
     (vpn--refresh-buffer))))

(defun vpn--parse-vpn-list (output)
  "Parse nmcli OUTPUT and return list of VPN connection names."
  (mapcar
   (lambda (line) (car (split-string line ":")))
   (seq-filter
    (lambda (line) (string-suffix-p ":vpn" line))
    (split-string output "\n" t))))

;;; ============================================================================
;;; Core API Functions
;;; ============================================================================

;;;###autoload
(defun vpn-list ()
  "Return list of all VPN connection names."
  (vpn--parse-vpn-list
   (vpn--nmcli '("-t" "-f" "NAME,TYPE" "con" "show"))))

;;;###autoload
(defun vpn-active ()
  "Return the active VPN name, or nil if none."
  (car (vpn--active-vpns)))

(defun vpn--active-vpns ()
  "Return a list of active VPN names."
  (vpn--parse-vpn-list
   (vpn--nmcli '("-t" "-f" "NAME,TYPE" "con" "show" "--active"))))

;;;###autoload
(defun vpn-connect (vpn-name)
  "Connect to VPN-NAME."
  (interactive
   (list (completing-read "Connect to VPN: " (vpn-list) nil t)))
  (vpn--run-nmcli-async
   (list "con" "up" vpn-name)
   (format "Connecting to %s..." vpn-name)))

;;;###autoload
(defun vpn-disconnect (vpn-name)
  "Disconnect VPN-NAME."
  (interactive
   (let ((active (vpn-active)))
     (list (if active
               (completing-read "Disconnect VPN: " (list active) nil t nil nil active)
             (user-error "No active VPN")))))
  (vpn--run-nmcli-async
   (list "con" "down" vpn-name)
   (format "Disconnecting %s..." vpn-name)))

;;; ============================================================================
;;; UI - Faces
;;; ============================================================================

(defface vpn-name-face
  '((t :weight bold))
  "Face for VPN names."
  :group 'vpn)

(defface vpn-status-connected
  '((t :inherit success))
  "Face for connected VPN status."
  :group 'vpn)

(defface vpn-status-disconnected
  '((t :inherit warning))
  "Face for disconnected VPN status."
  :group 'vpn)

;;; ============================================================================
;;; UI - Buffer Mode
;;; ============================================================================

(defvar vpn-buffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "c") #'vpn-connect-at-point)
    (define-key map (kbd "d") #'vpn-disconnect-current)
    (define-key map (kbd "g") #'vpn-show-buffer)
    (define-key map (kbd "?") #'vpn-toggle-help)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `vpn-buffer-mode'.")

(defvar-local vpn--show-help t
  "Whether to show help text in the VPN buffer.")

(define-derived-mode vpn-buffer-mode tabulated-list-mode "VPN"
  "Major mode for VPN management buffer.
\\<vpn-buffer-mode-map>
\\[vpn-connect-at-point] Connect VPN at point
\\[vpn-disconnect-current] Disconnect active VPN
\\[vpn-show-buffer] Refresh list
\\[vpn-toggle-help] Toggle help
\\[quit-window] Quit"
  (setq-local revert-buffer-function #'vpn--revert-buffer)
  (setq tabulated-list-format
        [("Name" 30 t)
         ("Status" 15 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

;;; ============================================================================
;;; UI - Buffer Commands
;;; ============================================================================

;;;###autoload
(defun vpn-show-buffer ()
  "Show VPN connections in a buffer."
  (interactive)
  (let ((buf (get-buffer-create "*VPNs*")))
    (with-current-buffer buf
      (vpn-buffer-mode)
      (setq tabulated-list-entries (vpn--tabulated-entries))
      (tabulated-list-print t))
    (pop-to-buffer buf)))

(defun vpn-connect-at-point ()
  "Connect to VPN at point."
  (interactive)
  (if-let ((vpn (tabulated-list-get-id)))
      (vpn--run-nmcli-async
       (list "con" "up" vpn)
       (format "Connecting to %s..." vpn))
    (user-error "No VPN on this line")))

(defun vpn-disconnect-current ()
  "Disconnect current active VPN."
  (interactive)
  (if-let ((vpn (vpn-active)))
      (vpn--run-nmcli-async
       (list "con" "down" vpn)
       (format "Disconnecting %s..." vpn))
    (user-error "No active VPN")))

(defun vpn-toggle-help ()
  "Toggle help text in the VPN buffer."
  (interactive)
  (setq vpn--show-help (not vpn--show-help))
  (revert-buffer))

;;; ============================================================================
;;; UI - Buffer Rendering
;;; ============================================================================

(defun vpn--insert-help ()
  "Insert help text at the top of the VPN buffer."
  (insert
   "Available VPN connections\n"
   "--------------------------\n\n"
   "Keys:\n"
   "  c  Connect VPN at point\n"
   "  d  Disconnect active VPN\n"
   "  g  Refresh list\n"
   "  ?  Toggle help\n"
   "  q  Quit\n\n"))

(defun vpn--tabulated-entries ()
  "Return tabulated entries for VPN buffer."
  (let ((active (vpn--active-vpns)))
    (mapcar
     (lambda (vpn)
       (let ((connected (member vpn active)))
         (list vpn
               (vector
                (propertize vpn 'face 'vpn-name-face)
                (propertize
                 (if connected "connected" "disconnected")
                 'face (if connected
                           'vpn-status-connected
                         'vpn-status-disconnected))))))
     (vpn-list))))

(defun vpn--refresh-buffer ()
  "Refresh VPN buffer if it exists."
  (when-let ((buf (get-buffer "*VPNs*")))
    (with-current-buffer buf
      (vpn-show-buffer))))

(defun vpn--revert-buffer (_ignore-auto _noconfirm)
  "Revert function for VPN buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (when vpn--show-help
      (vpn--insert-help))
    (setq tabulated-list-entries (vpn--tabulated-entries))
    (tabulated-list-print t)))

(provide 'vpn)
;;; vpn.el ends here
