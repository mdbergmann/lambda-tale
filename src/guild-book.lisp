;;; Lambda's Tale — the guild book: the heroes, kept apart from the saves.
;;;
;;; A named save is a photograph of one game; the guild's book is the
;;; register of everyone the guild knows — Bard's Tale's character
;;; disk.  It lives beside the saves as *SAVE-DIR*/guild.book, one
;;; readable form in the save file's hero vocabulary (SAVE-GAME's
;;; %HERO->PLIST, so a hero reads back with %MAKE-HERO and the book's
;;; version is +SAVE-VERSION+), and holds every hero the game knows —
;;; the marching party first, the hall after it.
;;;
;;; The book is written at every moment the hall changes (a character
;;; made, added, removed or struck at the desk — all of which happen
;;; at the guild, so the hall can never drift from it), when the party
;;; steps out of the guild (Bard's Tale wrote the party to disk on the
;;; way out), and with every SAVE-GAME — so its picture of a hero out
;;; adventuring is exactly as fresh as the player's last save.  A game
;;; opens its hall FROM the book (OPENING-ROSTER): a character made at
;;; the desk is kept without a game ever being saved, a struck name
;;; stays struck, and the campaign's DEFAULT-ROSTER is written down as
;;; the book's first page the first time the game boots without one —
;;; rolled once, the player's from then on.  LOAD-GAME takes the party
;;; from the save and the hall from the book; a hero named in both
;;; marches, and the book's copy waits for the next write.

(in-package :tale)

(defun guild-book-path ()
  "The guild book's file path: guild.book in *SAVE-DIR*."
  (concatenate 'string *save-dir* "guild.book"))

(defun write-guild-book (heroes)
  "Write HEROES (a list of HERO) as the guild book, replacing it; the
save directory is created when it is missing.  Returns the path."
  (ensure-save-dir)
  (let ((path (guild-book-path))
        (form (list :lambda-tale-guild-book +save-version+
                    :heroes (mapcar #'%hero->plist heroes))))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (let ((*package* (find-package :tale))
            (*print-pretty* nil))
        (prin1 form s)
        (terpri s)))
    path))

(defun keep-guild-book (game)
  "Write GAME's guild book — the party first, the hall after it.  A
disk that refuses (full, write-protected) is told to the log rather
than signalled: the desk and the save that succeeded before it play
on.  Returns the path, or NIL when the write failed."
  (handler-case (write-guild-book (append (game-party game)
                                          (game-roster game)))
    (error (e)
      (say game "The guild's book could not be written: ~A" e)
      nil)))

(defun read-guild-book ()
  "The heroes in the guild book, in the book's order, and T as a
second value when a book is on disk at all — NIL and NIL without one,
so an emptied book (every name struck) reads apart from no book yet.
Two entries under one name are one hero, the earlier.  A file that is
no guild book, one a newer build wrote, or one that fails to read is
an error: the book is the player's characters, and nothing silently
starts over on top of it."
  (let ((path (guild-book-path)))
    (if (not (probe-file path))
        (values nil nil)
        (let ((form (with-open-file (s path)
                      (let ((*read-eval* nil)
                            (*package* (find-package :tale)))
                        (read s)))))
          (unless (and (consp form) (eq (first form) :lambda-tale-guild-book))
            (error "~A is not a Lambda's Tale guild book" path))
          (let ((version (second form)))
            (unless (and (integerp version) (<= version +save-version+))
              (error "~A: guild book version ~S, this build reads up to ~
                      version ~D"
                     path version +save-version+))
            (handler-case
                (values (remove-duplicates
                         (mapcar (lambda (plist) (apply #'%make-hero plist))
                                 (getf (cddr form) :heroes))
                         :key #'hero-name :test #'string-equal
                         :from-end t)
                        t)
              (error (e)
                (error "~A: version ~D guild book did not read (this ~
                        build writes ~D): ~A"
                       path version +save-version+ e))))))))

(defun %hall-beside-party (heroes party)
  "HEROES less any whose name marches in PARTY (case-insensitive, the
guild's own rule): a hero is in the party or the hall, never both."
  (remove-if (lambda (h)
               (find (hero-name h) party :key #'hero-name
                                         :test #'string-equal))
             heroes))

(defun opening-roster (&optional party)
  "The hall a fresh game opens with, beside PARTY (the campaign's
DEFAULT-PARTY, usually none).  With a guild book on disk it is the
book's heroes, less any whose name marches.  Without one it is what
the campaign's DEFAULT-ROSTER hook rolls, written down at once as the
book's first page — so the opening heroes are rolled once and are the
player's from then on: strike one and it stays struck.  With neither
book nor hook the hall is empty and no book is written."
  (multiple-value-bind (heroes book-p) (read-guild-book)
    (cond (book-p (%hall-beside-party heroes party))
          ((fboundp 'default-roster)
           (let ((hall (%hall-beside-party (funcall 'default-roster) party)))
             (write-guild-book (append party hall))
             hall))
          (t nil))))
