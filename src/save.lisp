;;; Lambda's Tale — save games.
;;;
;;; A save is a single readable Lisp form — data only, written with
;;; PRIN1 and read back with *READ-EVAL* bound to NIL.  Maps themselves
;;; are not saved: the save records the current zone's map file path
;;; and reloads it (map files self-describe via their ZONE form), then
;;; restores position, per-zone automap knowledge, story flags and the
;;; party.  Zones other than the current one reload lazily when the
;;; party travels back to them.  Story flag keys and values must print
;;; readably (symbols, numbers, strings, lists thereof).
;;;
;;; Every format bump so far only ADDED plist keys — that is what lets
;;; LOAD-GAME attempt any save up to +SAVE-VERSION+ instead of turning
;;; older ones away: a key an old save never wrote falls back to the
;;; defstruct default (heroes, effects) or the fresh game's own slot
;;; value (the clock, the position).  Keep bumps additive, or teach
;;; %RESTORE-GAME the migration when one day a key must change shape.

(in-package :tale)

(defconstant +save-version+ 11)
;; v11: the hall left the save.  Heroes waiting at the guild live in
;; the guild book (guild-book.lisp), one register beside every save;
;; a save writes only its party, and %RESTORE-GAME takes the hall from
;; the book.  A pre-v11 save's :roster is folded into the book on load
;; — the names the book does not know yet join the hall — so nothing
;; already saved is lost.
;; v10: a hero's bank account (:bank, the gold on deposit, and
;; :bank-time, the clock minute it was last settled to — see
;; BANK-ACCRUE).  A pre-v10 hero has nothing on deposit.
;; v9: the guild roster (:roster, hero plists like :party — heroes
;; waiting at the guild) and the location the party stood inside when
;; the game was saved (:in-location, with :location-entry its entry
;; direction or NIL): the standing cell's LOCATION op is re-entered on
;; restore, so a game saved at the guild's desk wakes at the guild's
;; desk.  A pre-v9 save has neither key — an empty hall, and a party
;; on the street.
;; v8: the portrait stamped on a hero at creation (:portrait in the
;; hero plists; :NONE for a class with none, NIL falls back to the
;; class :image, which is also what every pre-v8 hero gets).
;; v7: the arts a hero has left behind (:class-levels in the hero
;; plists; NIL for one who never changed class).
;; v6: hero ailments (:ailments in the hero plists; NIL for a hale hero).
;; v5: hero race (:race in the hero plists; NIL for a raceless hero).
;; v4: effect icon images (:image in the effect plists) and hero song
;; tunes (:tunes in the hero plists).
;; v3: game time (:time), timed active effects (:effects) and hero
;; spell points (:max-sp/:sp in the hero plists).
;; v2: multi-zone world — the save carries every visited zone's map file
;; and automap knowledge (:zones), plus hero :items and :equipped.

(defun %knowledge->rows (knowledge)
  (let ((bits (map-knowledge-bits knowledge))
        (rows '()))
    (dotimes (y (map-knowledge-height knowledge) (nreverse rows))
      (let ((row '()))
        (dotimes (x (map-knowledge-width knowledge))
          (push (aref bits y x) row))
        (push (nreverse row) rows)))))

(defun %rows->knowledge (knowledge rows)
  (let ((bits (map-knowledge-bits knowledge))
        (y 0))
    (dolist (row rows)
      (let ((x 0))
        (dolist (cell row)
          (setf (aref bits y x) cell)
          (incf x)))
      (incf y))))

(defun %flags->alist (game)
  (let ((alist '()))
    (maphash (lambda (k v) (push (cons k v) alist))
             (game-flags game))
    (nreverse alist)))

(defun %hero->plist (h)
  (list :name (hero-name h) :class (hero-class h) :race (hero-race h)
        :portrait (hero-portrait h)
        :level (hero-level h) :xp (hero-xp h)
        :max-hp (hero-max-hp h) :hp (hero-hp h)
        :max-sp (hero-max-sp h) :sp (hero-sp h)
        :str (hero-str h) :dex (hero-dex h) :iq (hero-iq h)
        :con (hero-con h) :lck (hero-lck h)
        :ac (hero-ac h) :damage (hero-damage h) :gold (hero-gold h)
        :items (hero-items h) :equipped (hero-equipped h)
        :tunes (hero-tunes h) :ailments (hero-ailments h)
        ;; the arts left behind, frozen at the level they were left —
        ;; without these a reloaded class-changer forgets every spell
        ;; the old art had opened (see HERO-CLASS-LEVEL)
        :class-levels (hero-class-levels h)
        ;; the bank account: the deposit and the minute it was last
        ;; settled to, so interest owed survives a save (BANK-ACCRUE)
        :bank (hero-bank h) :bank-time (hero-bank-time h)))

(defun %effects->list (game)
  (mapcar (lambda (e)
            (list :name (effect-name e)
                  :expires-at (effect-expires-at e)
                  :payload (effect-payload e)
                  :image (effect-image e)))
          (game-effects game)))

(defun %zones->alist (game)
  "Every zone's automap knowledge: visited zones from the world table,
plus save-restored zones the party has not revisited yet."
  (let ((zones '()))
    (maphash (lambda (path zone)
               (push (cons path (%knowledge->rows (cdr zone))) zones))
             (game-zones game))
    (append (nreverse zones) (game-zone-knowledge game))))

(defun save-game (game path)
  "Write GAME to PATH as one readable Lisp form, and the guild book
after it (KEEP-GUILD-BOOK — a save is the moment the book's picture
of the marching heroes is brought up to date).  Saving during combat
is not allowed.  Returns PATH."
  (when (game-combat game)
    (error "Cannot save during combat"))
  (let* ((map (game-map game))
         (form (list :lambda-tale-save +save-version+
                     :map-file (dungeon-map-name map)
                     :x (game-x game) :y (game-y game)
                     :facing (game-facing game)
                     :time (game-time game)
                     :effects (%effects->list game)
                     :zones (%zones->alist game)
                     :flags (%flags->alist game)
                     :party (mapcar #'%hero->plist (game-party game))
                     :in-location (and (game-location game) t)
                     :location-entry (and (game-location game)
                                          (location-entry-dir
                                           (game-location game))))))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (let ((*package* (find-package :tale))
            (*print-pretty* nil))
        (prin1 form s)
        (terpri s))))
  (keep-guild-book game)
  path)

(defun %restore-game (data)
  "Rebuild a GAME from DATA, the body of a save form.  A key an older
save never wrote is simply absent: GETF falls back to the fresh game's
slot value, and the hero/effect constructors default the plist keys
their day did not know.  The party is the save's; the hall is the guild
book's, less any name the party carries (the book's copy of a hero who
marches waits for the next write)."
  (let* ((map-file (getf data :map-file))
         (map (load-map-file map-file))
         (party (mapcar (lambda (plist) (apply #'%make-hero plist))
                        (getf data :party)))
         (roster (%hall-beside-party (read-guild-book) party))
         ;; a pre-v11 save kept its hall in the file: the names neither
         ;; the party nor the book knows join the hall — and, below,
         ;; the book, so the fold happens once
         (strays (%hall-beside-party
                  (%hall-beside-party
                   (mapcar (lambda (plist) (apply #'%make-hero plist))
                           (getf data :roster))
                   party)
                  roster))
         (game (new-game map :party party
                             :roster (append roster strays))))
    (when strays
      (keep-guild-book game))
    (setf (game-x game) (getf data :x (game-x game))
          (game-y game) (getf data :y (game-y game))
          (game-facing game) (getf data :facing (game-facing game))
          ;; Clock and effects must be back before the final OBSERVE:
          ;; a game saved at night must not map at daylight depth.
          (game-time game) (getf data :time (game-time game))
          (game-effects game)
          (mapcar (lambda (plist) (apply #'%make-effect plist))
                  (getf data :effects)))
    (dolist (zone (getf data :zones))
      (if (equal (car zone) map-file)
          (%rows->knowledge (game-knowledge game) (cdr zone))
          (push zone (game-zone-knowledge game))))
    (dolist (kv (getf data :flags))
      (set-flag game (car kv) (cdr kv)))
    ;; the party was standing inside the cell's location when the game
    ;; was saved (the guild's own save entry, the Amiga menu strip in a
    ;; shop): walk back in, the saved entry direction carried over so
    ;; leaving still steps out the door it came in by.  A location gone
    ;; from the map (a rewritten world) is simply not there to enter;
    ;; one closed at the restored hour bounces the party out before its
    ;; door, as any entering step would be.
    (when (getf data :in-location)
      (let ((spec (cell-location-op (game-map game)
                                    (game-x game) (game-y game))))
        (when spec
          (let ((*step-dir* (getf data :location-entry)))
            (enter-location game spec)))))
    (observe game)
    game))

(defun load-game (path)
  "Load the save at PATH: reload its current map file and return a
fresh GAME with position, per-zone automap knowledge, flags and party
restored.  Other visited zones' maps reload lazily on travel.  Event
handlers are not saved — subscribe them again on the returned game.

A save from an older build is attempted, not refused — the format only
ever grew keys, and %RESTORE-GAME defaults the ones an old save lacks.
Only a save from a NEWER build than this one, or one that actually
fails to restore, signals an error."
  (let ((form (with-open-file (s path)
                (let ((*read-eval* nil)
                      (*package* (find-package :tale)))
                  (read s)))))
    (unless (and (consp form) (eq (first form) :lambda-tale-save))
      (error "~A is not a Lambda's Tale save file" path))
    (let ((version (second form)))
      (unless (and (integerp version) (<= version +save-version+))
        (error "~A: save version ~S, this build reads up to version ~D"
               path version +save-version+))
      (handler-case (%restore-game (cddr form))
        (error (e)
          (error "~A: version ~D save did not restore (this build ~
                  writes ~D): ~A"
                 path version +save-version+ e))))))
