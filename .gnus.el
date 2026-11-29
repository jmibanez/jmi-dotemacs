;; .gnus.el -- Gnus startup   -*- lexical-binding: t; -*-
;;

;; Some per-group overrides. We set a large nov-cache-size to speed
;; up opening some groups where we expect to have a large amount of
;; messages. Also, don't discourage HTML when viewing tickets and
;; CRs
(setq gnus-parameters
      '(;; Default match: Assume not gmail, so expire directly to archive misc
        (".*"                               (total-expire  . t)
                                            (expiry-wait   . 7)
                                            (expire-group  . "nnml+archive:archive.jmibanez.misc"))
        ("^nnmaildir\\+gmail:"              (expiry-wait   . 90)
                                            (total-expire  . t)
                                            (nnmail-expiry-target . delete)
                                            (expire-group  . nil))
        ("^INBOX$"                          (nov-cache-size . 5000)
                                            (expiry-wait   . 90)
                                            (total-expire  . t)
                                            (expire-group  . "nnml+archive:archive.jmibanez"))
        ("^Archive$"                        (expiry-wait   . 7)
                                            (total-expire  . t)
                                            (expire-group  . "nnml+archive:archive.jmibanez"))
        ("^Misc$"                           (expiry-wait   . 7)
                                            (total-expire  . t)
                                            (expire-group  . "nnml+archive:archive.jmibanez.misc"))
        ("^Monitoring$"                     (expiry-wait   . 365)
                                            (total-expire  . t)
                                            (expiry-target . nil)
                                            (expire-group  . nil))
        ;; Ensure Spam folder _doesn't_ get archived -- after 30 days delete
        ("^Spam$"                           (total-expire  . t)
                                            (expiry-wait   . 30)
                                            (expire-group  . nil))
        ;; Ensure Gmail Junk folder also _doesn't_ get archived -- after 30 days delete
        ("\\[Gmail\\].Spam$"                (total-expire  . t)
                                            (expiry-wait   . 30)
                                            (expire-group  . nil))
        ;; DO NOT EXPIRE inbox.all
        ("inbox.all"                        (total-expire    . nil)
                                            (nnselect-rescan . t))
        ;; Archive groups: Make all messages visible by default, don't expire, sort by date, disable scoring
        ("nnml\\+archive:.*"                (total-expire  . nil)
                                            (expire-group  . nil)
                                            (gnus-article-sort-functions '(gnus-article-sort-by-date))
                                            (gnus-use-adaptive-scoring   . nil)
                                            (gnus-use-scoring            . nil)
                                            (display       . all))))

;; Ensure inbox.all is always visible
(setq gnus-permanently-visible-groups "nnselect:inbox\\.all")

(setq gnus-nov-is-evil nil)

(setq message-send-mail-function           'sendmail-send-it
      send-mail-function                   'sendmail-send-it
      sendmail-program                     "msmtp"
      mail-specify-envelope-from           t
      mail-envelope-from                   'header
      imap-enable-exchange-bug-workaround  t)


;; Primary: jmibanez.com

;; NB: We're using Maildirs + mbsync to decouple ourselves from the
;; vagaries of nnimap and the network/VPN.
(setq gnus-select-method
      '(nnmaildir "jmibanez.com"
                  (directory             "~/Maildir/jmibanez.com")
                  (gnus-search-engine    gnus-search-notmuch
                                         (remove-prefix "~/.notmuch/jmibanez.com/"))))

;; Search via notmuch
(require 'gnus-search)
(setq gnus-secondary-select-methods
      '((nnmaildir "gmail"
                   (directory             "~/Maildir/gmail")
                   (gnus-search-engine    gnus-search-notmuch
                                          (remove-prefix "~/.notmuch/gmail/")))
        (nnml      "archive"
                   (nnml-directory             "~/Mail.archive")
                   ;; Don't expire messages in the archive!
                   (nnml-inhibit-expiry        t))))


(setq gnus-search-default-engines '((nnmaildir . gnus-search-notmuch)
                                    (nnml      . gnus-search-notmuch)
                                    (nnvirtual . gnus-search-notmuch)))

(setq gnus-search-notmuch-remove-prefix "~/.notmuch")


(setq gnus-group-line-format "%M%S%p%5y:%B%(%G%)%O\n")
(setq gnus-user-date-format-alist
      (list (cons '(gnus-seconds-today) (concat (propertize
                                                 (all-the-icons-nerd-fa "calendar-day"))
                                                " Today, %H:%M"))
            (cons '(+ 86400 (gnus-seconds-today)) (concat (propertize
                                                           (all-the-icons-nerd-fa "calendar-minus"))
                                                          " Yesterday, %H:%M"))
            (cons 604800  (concat (propertize
                                   (all-the-icons-nerd-fa "calendar-days"))
                                  " %a %H:%M"))
            (cons '(gnus-seconds-month) (concat (propertize
                                                 (all-the-icons-nerd-fa "calendar-days"))
                                                " %a %d"))
            (cons '(gnus-seconds-year)  (concat (propertize
                                                 (all-the-icons-nerd-fa "calendar-days"))
                                                " %b %d"))
            (cons t (concat (propertize
                             (all-the-icons-nerd-fa "history"))
                            " %b %d %Y"))))

(setq gnus-topic-line-format (concat "%i[ "
                                     (propertize
                                      (all-the-icons-nerd-fa "folder-minus")
                                      'display '(raise 0.0))
                                     " %(%{%n -- %A%}%) ]%v\n"))
(setq gnus-summary-line-format "%~(pad-right 20)&user-date; %U%R%z%(%[ %4i: %-23,23f% ]%)%B %s\n")

;; Enable Gnus agent
(setq gnus-agent t)

;; HTML renderer
(setq mm-text-html-renderer 'w3m)
(setq mm-html-inhibit-images nil)
(setq mm-html-blocked-images nil)
;; Make sure to open URLs externally
(setq mm-url-use-external t)

(setq mm-discouraged-alternatives
      '("text/html" "text/richtext" "text/enriched"))

;; Frame configuration/layout
(setq gnus-use-full-window t)
(gnus-add-configuration
 '(article
   (vertical 1.0
             (horizontal 0.25
                         (summary 1.0 point)
                         (group 0.25))
             (article 1.0))))
(gnus-add-configuration
 '(summary
   (horizontal 1.0
               (summary 1.0 point)
               (group 0.25))))

;; Article marks as nerd-font icon codepoints.
;; Kept as characters so Gnus equality checks (eq mark gnus-*-mark) work;
;; jmi/gnus-summary-setup-mark-font in communication.init.el applies the
;; correct font face so they render as icons in the summary buffer.
(setq gnus-unread-mark    ?\xf003   ; nf-fa-envelope
      gnus-read-mark      ?\xf2b7   ; nf-fa-envelope-open
      gnus-ticked-mark    ?\xf024   ; nf-fa-flag
      gnus-dormant-mark   ?\xf017   ; nf-fa-clock
      gnus-del-mark       ?\xf1f8   ; nf-fa-trash
      gnus-ancient-mark   ?\xf187   ; nf-fa-archive
      gnus-replied-mark   ?\xf112   ; nf-fa-reply
      gnus-forwarded-mark ?\xf064   ; nf-fa-share
      gnus-low-score-mark ?\xf078)  ; nf-fa-chevron-down 

;; Scoring
;; Adaptive scoring
(setq gnus-use-adaptive-scoring '(word line))
(setq gnus-default-adaptive-score-alist
      '((gnus-unread-mark)
        (gnus-ticked-mark (from 4))
        (gnus-dormant-mark (from 7))
        (gnus-del-mark (from -4) (subject -15))
        (gnus-read-mark (from 5) (subject 30))
        (gnus-expirable-mark (from -3) (subject -3))
        (gnus-killed-mark (from -4) (subject -20))
        (gnus-kill-file-mark)
        (gnus-ancient-mark (subject -10))
        (gnus-low-score-mark)
        (gnus-catchup-mark (from -1) (subject -10))))


;; Make sure to not score short (3 or fewer letter) words
(setq gnus-adaptive-word-length-limit 4)

;; Don't include words in the group
(setq gnus-adaptive-word-no-group-words t)

;; Ignore some "noise" words that frequently come up in mail; these
;; will often be in any email that I read or not read, that
;; fuzzy/adaptive scoring based on these words just breaks things
(setq gnus-ignored-adaptive-words
      '(;; Ignore months
        "january"
        "february"
        "march"
        "april"
        "may"
        "june"
        "july"
        "august"
        "september"
        "october"
        "november"
        "december"))

(setq gnus-ignored-from-addresses
      (jmi/gnus-email-list-to-regex '("jmibanez@gmail.com"
                                      ".*@jmibanez.com")))


;; Copy sent mail to archive.sent so I have a copy
(setq gnus-outgoing-message-group "nnml:archive.sent")

;; Threads and thread handling
;; Thread display chars
(setq gnus-sum-thread-tree-root             "="
      gnus-sum-thread-tree-false-root       "< "
      gnus-sum-thread-tree-single-indent    " "
      gnus-sum-thread-tree-indent           "  "
      gnus-sum-thread-tree-leaf-with-other  "+-> "
      gnus-sum-thread-tree-single-leaf      "`-> "
      gnus-sum-thread-tree-vertical         "| ")

;; Don't fold headers, since we have a fairly wide window anyway
(setq gnus-treat-fold-headers nil)
(setq gnus-treat-unfold-headers 'head)

;; Sort threads by score before date (descending, recent first)
(setq gnus-thread-sort-functions
      '(gnus-thread-sort-by-score
        (not gnus-thread-sort-by-date)
        gnus-thread-sort-by-total-score))

;; Fetch some older messages in the thread, for context
(setq gnus-fetch-old-headers 'some)

;; Posting styles
(setq gnus-posting-styles
      '((".*"
         (name            "JM Ibanez")
         (address         "jm@jmibanez.com"))
        ("^nnmaildir\\+gmail:"
         (From (with-current-buffer gnus-article-buffer
                 (message-fetch-field "to"))))))
