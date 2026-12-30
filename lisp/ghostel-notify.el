;;; ghostel-notify.el --- Native desktop notifications for ghostel -*- lexical-binding: t; -*-

;; Author: Vagn Johansen <gonz808@hotmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Desktop notifications without the alert package, through what Emacs
;; has built in: a tray notification on Windows
;; (`w32-notification-notify') and a D-Bus notification elsewhere
;; (`notifications-notify', in an Emacs built with D-Bus).
;; `ghostel-default-notify' uses `ghostel-native-notify' when alert is
;; not installed.

;;; Code:

(declare-function notifications-notify "notifications")
(declare-function notifications-get-capabilities "notifications")
(declare-function w32-notification-close "w32fns.c")
(declare-function w32-notification-notify "w32fns.c")
(declare-function xml-escape-string "xml")

(defvar ghostel-notify--last nil
  "(FRAME . ID) of the last Windows notification, or nil.
FRAME is the selected frame when it was shown, which Windows needs to
close it.  D-Bus notifications are left on screen, so the last one is
not remembered for that.")

(defun ghostel-notify--w32-close (frame id)
  "Close notification ID, shown when FRAME was selected, unless FRAME is gone.
Windows removes a deleted frame's notification itself."
  (when (frame-live-p frame)
    (with-selected-frame frame (w32-notification-close id))))

(defun ghostel-notify--w32 (title body)
  "Show TITLE and BODY as a Windows tray notification.
Set `ghostel-notify--last' to it.  Only one is shown at a time, so the
previous one is closed first, from the frame that showed it, as Windows
requires.  Each one adds a tray icon, which stays after the popup has
gone, until it is closed, so it is closed after 30 seconds.  That also
removes it from the Notification Center."
  (pcase-let ((`(,frame . ,id) ghostel-notify--last))
    (when frame
      (ghostel-notify--w32-close frame id)))
  (let* ((frame (selected-frame))
         (id (w32-notification-notify :title title :body body))
         (notification (setq ghostel-notify--last (cons frame id))))
    ;; Windows dismisses the popup itself, after "Dismiss notifications
    ;; after this amount of time" (Accessibility > Visual effects, 5 s
    ;; by default, longer while hovered), but the tray icon stays until
    ;; it is closed, so the icon outlives the popup.
    ;; Emacs can't close it with the popup: it asks for the tray icon's
    ;; messages but w32fns.c ignores them, so Lisp never learns the
    ;; popup is gone.  Closing it removes the popup too, so the delay
    ;; must outlast the setting, which can be 5, 7, 15 or 30 s, 1 or 5
    ;; min.  30 s leaves the popup its time up to 15 s, even while
    ;; hovered; a longer setting has its popup cut short.
    (run-at-time 30 nil
                 (lambda ()
                   ;; Unless a newer one has closed it already.  `eq',
                   ;; not `equal': the newer one can have the same frame
                   ;; and id.  Emacs 30 gives every notification id 42,
                   ;; reused after a close (at most one per frame);
                   ;; Emacs 31 counts ids up from 42 for all frames, so
                   ;; a program can track each one and close it from its
                   ;; frame (Bug#79400).
                   ;; With `equal', on Emacs 30 this timer would close
                   ;; a newer one from the same frame early.
                   (when (eq ghostel-notify--last notification)
                     (ghostel-notify--w32-close frame id)
                     (setq ghostel-notify--last nil))))
    id))

(defun ghostel-notify--dbus (title body)
  "Show TITLE and BODY as a D-Bus notification.
Unlike Windows, earlier notifications are not closed when a new one
arrives, so the notification server can stack them and expire them on
its own timeout.  BODY is escaped when the server takes it as markup,
so text like <b> or &amp; in it shows as is."
  (require 'notifications)
  (require 'xml)
  ;; Per the freedesktop Desktop Notifications spec, servers with the
  ;; `body-markup' capability parse `:body' as XML/HTML markup (<b>,
  ;; <i>, <a href>, &amp;, etc.) — unescaped `<' or `&' from terminal
  ;; output can be interpreted as tags or fail markup parsing.  Servers
  ;; without it display `:body' verbatim, so only escape when advertised.
  (notifications-notify
   :title title
   :body (if (memq :body-markup (notifications-get-capabilities))
             (xml-escape-string body t)
           body)))

;;;###autoload
(defun ghostel-native-notify (title body)
  "Show TITLE and BODY as a native desktop notification.
A tray notification on Windows, in a graphical frame; a D-Bus
notification in an Emacs built with D-Bus.  Return non-nil if one
was shown, nil if neither is available, as in a terminal frame on
Windows or without a D-Bus session bus."
  (cond
   ((and (eq system-type 'windows-nt)
         (fboundp 'w32-notification-notify)
         (display-graphic-p))
    (ghostel-notify--w32 title body))
   ((featurep 'dbusbind)
    (condition-case nil
        (ghostel-notify--dbus title body)
      (dbus-error nil)))))

(provide 'ghostel-notify)
;;; ghostel-notify.el ends here
