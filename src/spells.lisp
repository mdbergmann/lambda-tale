;;; Lambda's Tale — spells.
;;;
;;; Spell types are campaign data, not engine facts: the campaign
;;; registers them with DEFINE-SPELL in its campaign.lisp;
;;; the engine only knows the mechanics.  Casters (hero classes with
;;; :CASTER T) pay spell points; SP regenerate while walking outdoors
;;; in daylight (see ADVANCE-TIME in time.lisp).
;;;
;;; A spell's effect is a plist over the shared effect vocabulary
;;; (game.lisp): the INSTANT keys (*INSTANT-EFFECT-KEYS* — the damage
;;; family, :heal/:heal-party/:resurrect, :scry, :summon ...) resolve
;;; at cast time; the TIMED keys (*TIMED-EFFECT-KEYS* — :buff-ac,
;;; :light, :compass, :buff-damage, :foes-ac ...) merge into one
;;; effect record via APPLY-EFFECT-SPEC, the funnel shared with usable
;;; items and songs.  Keys combine freely — a restoration heals AND
;;; cures; a batchspell installs five enchantments in one record.
;;; :IMAGE names the icon the effects band draws while a timed effect
;;; burns.
;;;
;;; Beside the mechanics a spell carries display metadata straight
;;; from the old lore: :CODE (the four-letter incantation, \"MAFL\"),
;;; :RANGE and :DURATION-TEXT (the spellbook's own words).  The
;;; engine stores and exposes them (SPELL-CODE, SPELL-RANGE,
;;; SPELL-DURATION-TEXT); the mechanics never read them.
;;;
;;; The cast interaction is modeled here too, platform-free (the
;;; SHOP-VIEW pattern): a CAST-VIEW holds the menu state, CAST-LINES
;;; renders it as text lines and CAST-ACT maps a key press to
;;; mechanics — both front-ends drive the same model.

(in-package :tale)

(defstruct (spell-type (:constructor %make-spell-type))
  name                ; symbol, e.g. MAGE-FLAME
  title               ; display string, e.g. "mage flame"
  code                ; four-letter incantation ("MAFL"), or NIL
  range               ; the spellbook's range text ("1 foe (10')"), or NIL
  reach               ; how far the spell carries in a fight, in feet —
                      ; the number behind the range text, which the
                      ; engine actually measures against a group's
                      ; distance (COMBAT-DISTANCE).  NIL when the
                      ; campaign named none: an unmeasured spell reaches
                      ; whatever it is aimed at, as it did before
                      ; distance existed
  duration-text       ; the spellbook's duration text ("medium"), or NIL
  (cost 1)            ; spell points to cast
  (level 1)           ; minimum caster level
  classes             ; caster classes allowed; NIL = any caster
  effect              ; effect plist over the shared vocabulary, e.g.
                      ; (:damage "1d4"), (:heal "10d4" :cure (:poison)),
                      ; (:buff-ac 2 :light t :duration 30)
  image               ; effects-band icon file for the timed kinds, or NIL
  description         ; player-facing lore line for the spell card, or
                      ; NIL — the card then speaks from the effect spec
                      ; alone (EFFECT-SUMMARY-LINES)
  notes)              ; designer notes (canon effect text, stand-in
                      ; remarks) — carried as data so generated
                      ; spellbooks show them; no mechanics.  NOT the
                      ; card's text: notes may carry development
                      ; caveats, :DESCRIPTION is what a player reads

(defvar *spell-types* (make-hash-table :test 'eq))
(defvar *spell-names* '()
  "Spell names in registration order — the stable order of the menus.")

(defparameter %spell-meta-keys
  '(:title :code :range :reach :duration-text :cost :level :classes :image
    :description :notes)
  "DEFINE-SPELL's non-effect keywords; everything else in the argument
plist is the effect spec.")

(defun define-spell (name &rest args)
  "Register spell type NAME (a symbol).  Campaign data calls this.
ARGS is a plist: :TITLE, :CODE, :RANGE, :DURATION-TEXT (display
metadata), :REACH (how far the spell carries in a fight, in feet — the
measured number behind the :RANGE words; a spell given none reaches
whatever it is aimed at), :COST (sp, default 1), :LEVEL (minimum caster level,
default 1), :CLASSES (allowed caster classes; NIL = any caster),
:IMAGE (the effects-band icon for the timed kinds), :DESCRIPTION (the
player-facing lore line the spell card shows, over and above the
effect it derives from the spec itself), :NOTES (a
designer-facing string — canon effect text, stand-in remarks — data,
not mechanics, so generated spellbooks can surface it; never shown on
the card, which is why :DESCRIPTION is its own field) — and the
effect spec itself, one or more keys of the shared vocabulary (see
*INSTANT-EFFECT-KEYS* / *TIMED-EFFECT-KEYS* in game.lisp) plus
:DURATION (game minutes, or :INDEFINITE) when any timed key rides
along.  TITLE defaults to the downcased name (MAGE-FLAME ->
\"mage flame\")."
  (loop for tail on args by #'cddr
        unless (and (keywordp (first tail)) (cdr tail))
          do (error "define-spell ~S: malformed argument plist at ~S"
                    name tail))
  (let ((notes (getf args :notes))
        (description (getf args :description)))
    (when (and notes (not (stringp notes)))
      (error "define-spell ~S: :notes must be a string (got ~S)"
             name notes))
    (when (and description (not (stringp description)))
      (error "define-spell ~S: :description must be a string (got ~S)"
             name description)))
  (let ((reach (getf args :reach)))
    (when (and reach (not (and (integerp reach) (plusp reach))))
      (error "define-spell ~S: :reach must be a positive integer in ~
              feet (got ~S)" name reach)))
  (let ((spec (loop for (key value) on args by #'cddr
                    unless (member key %spell-meta-keys)
                      append (list key value))))
    (check-effect-spec "define-spell" name spec)
    (setf (gethash name *spell-types*)
          (%make-spell-type
           :name name
           :title (or (getf args :title)
                      (string-downcase (substitute #\Space #\- (string name))))
           :code (getf args :code)
           :range (getf args :range)
           :reach (getf args :reach)
           :duration-text (getf args :duration-text)
           :cost (or (getf args :cost) 1)
           :level (or (getf args :level) 1)
           :classes (getf args :classes)
           :effect spec
           :image (getf args :image)
           :description (getf args :description)
           :notes (getf args :notes))))
  ;; keep the registration order; a re-registration keeps its spot
  (unless (member name *spell-names*)
    (setf *spell-names* (append *spell-names* (list name))))
  name)

(defun find-spell-type (name)
  (or (gethash name *spell-types*)
      (error "Unknown spell ~S (register it with DEFINE-SPELL)" name)))

(defun spell-title (name)
  (spell-type-title (find-spell-type name)))

(defun spell-code (name)
  "The spell's four-letter incantation (\"MAFL\"), or NIL."
  (spell-type-code (find-spell-type name)))

(defun spell-range (name)
  "The spellbook's range text for the spell, or NIL."
  (spell-type-range (find-spell-type name)))

(defun spell-reach (name)
  "How far the spell carries in a fight, in feet — the measured number
behind the range words — or NIL when the campaign named none, which
reaches whatever it is aimed at (see COMBAT-DISTANCE)."
  (spell-type-reach (find-spell-type name)))

(defun spell-duration-text (name)
  "The spellbook's duration text for the spell, or NIL."
  (spell-type-duration-text (find-spell-type name)))

(defun spell-description (name)
  "The spell's player-facing lore line (the card's own words), or NIL."
  (spell-type-description (find-spell-type name)))

(defun spell-target-kind (name)
  "What the spell needs aimed at: :HERO when it heals, cures or raises
one chosen hero, :OFFSET when it folds a distance, :DESTINATION when
it carries the party to a named place; else :NONE (see
EFFECT-SPEC-TARGET-KIND, the shared rule items follow too)."
  (effect-spec-target-kind (spell-type-effect (find-spell-type name))))

(defun spell-known-p (hero name)
  "Does HERO know spell NAME?  A caster one of whose arts has reached
the spell's level — and an art is measured by HERO-CLASS-LEVEL, not
HERO-LEVEL, so a class the hero has since left goes on granting
everything it had opened before they walked away (the frozen rating
CHANGE-CLASS banked).  A spell with NIL :classes belongs to no art in
particular and answers to the hero's current level."
  (let* ((type (find-spell-type name))
         (classes (spell-type-classes type)))
    (and (hero-caster-p hero)
         (if classes
             (some (lambda (class)
                     (>= (hero-class-level hero class)
                         (spell-type-level type)))
                   classes)
             (>= (hero-level hero) (spell-type-level type)))
         t)))

(defun spells-for-hero (hero)
  "The spells HERO knows, in registration order."
  (remove-if-not (lambda (name) (spell-known-p hero name))
                 *spell-names*))

(defun spell-refusal (game hero name)
  "Why HERO cannot cast NAME right now, as a short line for the spell
card — or NIL when they can: known, affordable, for a spell that
needs a fight (the damage family and the foe-handling keys) in
combat, in reach of a foe when the spell's REACH falls short of where
the nearest monster stands — and for a teleport of either kind NOT in
combat: mid-fight there is no walking away through folded space, and
not inside a location either (a sheet opens over the guild's desk):
the party would be gone from under a page that still shows.  A
flight to a named destination needs somewhere registered to fly to
(DEFINE-DESTINATION); with the list empty it is a spell with nowhere
to go, and says so.
SPELL-CASTABLE-P answers the yes/no of the same rule; the card is
+TAKEOVER-COLUMNS+ wide, so the reasons stay short.  The cast menu
keeps its own one-line refusal (it has the log under it to say more);
the card has no log beneath, so the reason has to stand on the page
itself."
  (let ((type (find-spell-type name)))
    (cond ((not (spell-known-p hero name)) "Not in the book.")
          ((< (hero-sp hero) (spell-type-cost type))
           "Not enough spell points.")
          ((and (effect-spec-combat-only-p (spell-type-effect type))
                (not (game-combat game)))
           "Only in a fight.")
          ((%spell-out-of-reach-p game type)
           "The foes are too far.")
          ((and (game-combat game)
                (getf (spell-type-effect type) :teleport))
           "Not in a fight.")
          ((and (game-location game)
                (getf (spell-type-effect type) :teleport))
           "Not indoors.")
          ((and (eq (getf (spell-type-effect type) :teleport) t)
                (null (destinations)))
           "Nowhere to go.")
          (t nil))))

(defun spell-castable-p (game hero name)
  "Can HERO cast NAME right now?  SPELL-REFUSAL decides; this just
asks whether it had anything to say."
  (not (spell-refusal game hero name)))

(defun spell-card-lines (hero name)
  "The spell card for NAME — the facts a caster wants before spending
the points, one per row: the tier and cost (with HERO's purse of spell
points beside it, so 'can I?' is answered on the card), the four-letter
incantation, the spellbook's range and duration words when the
campaign gave them, then what the spell actually does — the
campaign's :DESCRIPTION when it wrote one, else the effect read back
out of the spec itself (EFFECT-SUMMARY-LINES).  The character sheet's
spells/songs page shows this when a digit picks a row; the item card
(ITEM-CARD-LINES) is the same idea for the pack."
  (let ((type (find-spell-type name)))
    (append
     (list (format nil "*** ~A ***" (spell-title name)) "")
     (list (format nil "Tier ~D   ~D sp (of ~D)"
                   (spell-type-level type) (spell-type-cost type)
                   (hero-sp hero)))
     (when (spell-type-code type)
       (list (format nil "Words: ~A" (spell-type-code type))))
     (when (spell-type-range type)
       (list (format nil "Range: ~A" (spell-type-range type))))
     (when (spell-type-duration-text type)
       (list (format nil "Lasts: ~A" (spell-type-duration-text type))))
     (list "")
     (if (spell-type-description type)
         (list (spell-type-description type))
         (effect-summary-lines (spell-type-effect type))))))

(defun begin-cast (game hero name)
  "Start HERO's cast of NAME from outside the cast menu — the
character sheet's spell card offers it on 'c'.  A spell that still
wants a target (a heal's hero, a teleport's heading and count) answers
with a CAST-VIEW the front-end goes on with, exactly the model the C
menu drives from there; one that needs no aiming resolves on the spot
and answers NIL.  A spell the caster cannot manage right now answers
NIL too, having said why (SPELL-REFUSAL's rules — unaffordable, a
battle spell out of a fight, a teleport inside one)."
  (cond
    ((not (spell-castable-p game hero name))
     (say game "~A cannot cast ~A now."
          (hero-name hero) (spell-title name))
     nil)
    ((member (spell-target-kind name) '(:hero :offset))
     (%make-cast-view :hero hero :spell name))
    (t
     (cast-spell game hero name)
     nil)))

(defun %revive-hero (game hero)
  "Raise the fallen HERO to one hit point (the resurrection effect)."
  (setf (hero-hp hero) 1)
  (say game "~A rises again!" (hero-name hero))
  (emit game :hero-revived hero))

(defun %heal-amount (hero spec)
  "The hit points a :HEAL/:HEAL-PARTY value SPEC grants HERO — a dice
roll, or everything missing for :FULL."
  (if (eq spec :full)
      (- (hero-max-hp hero) (hero-hp hero))
      (max 0 (roll-dice spec))))

(defun %apply-instant-effects (game hero effect target &optional reach)
  "Resolve EFFECT's instant keys for the caster HERO (TARGET is the
chosen hero for the single-target kinds, defaulting to the caster;
REACH is how far the spell carries in feet, NIL for the unmeasured —
it decides how much of the field an all-foes key covers).
The combat-only kinds may assume a fight with living monsters — the
cast refusals guarantee it.  A :teleport folds space for real: an
integer TARGET carries the prompt's (DIR DISTANCE), T flies the party
to the destination TARGET names — and either way this function itself
refuses the fold while GAME-COMBAT or GAME-LOCATION holds, the last
door behind the cast refusals' own guard, for a cast that never passed
through the menu.  The keys whose subsystem is still to come (:cure,
:summon, ...) speak their flavor line so the canonical spell already
casts."
  (let ((combat (game-combat game))
        (target (or target hero)))
    ;; the mending family first — a healer's round helps before it harms
    (when (getf effect :resurrect)
      (if (getf effect :heal-party)
          (dolist (h (game-party game))     ; raise every fallen hero
            (unless (hero-alive-p h) (%revive-hero game h)))
          (if (hero-alive-p target)
              (say game "~A has not fallen." (hero-name target))
              (%revive-hero game target))))
    (when (getf effect :heal)
      (heal-hero game target (%heal-amount target (getf effect :heal))))
    (when (getf effect :heal-party)
      (dolist (h (alive-heroes game))
        (heal-hero game h (%heal-amount h (getf effect :heal-party)))))
    ;; a cleansing lifts the ailments the spell names and no others: a
    ;; word against poison leaves a madness where it found it
    (when (getf effect :cure)
      (let ((ailments (getf effect :cure)))
        (if (or (getf effect :heal-party) (getf effect :resurrect))
            (progn                        ; one line for the whole party
              (dolist (h (game-party game))
                (dolist (a ailments)
                  (cure-ailment game h a)))
              (say game "The party is cleansed."))
            (unless (cure-hero game target ailments)
              (say game "~A carries nothing that would lift."
                   (hero-name target))))))
    (when (getf effect :scry)
      (say game "You stand at (~D,~D)~@[, ~A,~] in ~A, facing ~A."
           (game-x game) (game-y game)
           (map-region-at (game-map game) (game-x game) (game-y game))
           (map-title (game-map game))
           (string-capitalize (dir-keyword (game-facing game)))))
    (when (getf effect :disarm-traps)
      (%disarm-traps-ahead game (getf effect :disarm-traps)))
    ;; the damage family — each strike re-aims at the nearest survivor,
    ;; and the wide kinds cover only what the spell's REACH takes in:
    ;; a word that carries 30 feet leaves the line at 50 untouched
    (flet ((nearest () (nearest-monster combat))
           (strike (monster dmg)
             (%strike-monster game (hero-name hero) monster dmg)))
      (when (and (getf effect :damage) (nearest))
        (strike (nearest) (max 1 (roll-dice (getf effect :damage)))))
      (when (and (getf effect :damage-per-level) (nearest))
        (strike (nearest)
                (max 1 (* (roll-dice (getf effect :damage-per-level))
                          (hero-level hero)))))
      (when (and (getf effect :damage-group) (nearest))
        ;; the group the spell breaks is the one it lands among — the
        ;; nearest, whoever else in the fight shares its kind
        (dolist (m (group-monsters combat (monster-group (nearest))))
          (strike m (max 1 (roll-dice (getf effect :damage-group))))))
      (when (getf effect :damage-all)
        (dolist (m (monsters-in-reach combat reach))
          (strike m (max 1 (roll-dice (getf effect :damage-all))))))
      (when (and (getf effect :slay) (nearest))
        (let ((monster (nearest)))
          (if (< (roll 100) (getf effect :slay))
              (strike monster (monster-hp monster))
              (say game "The ~A resists the spell!"
                   (monster-type-name (monster-kind monster)))))))
    ;; foe handling and the marvels — flavor until their subsystem lands
    (when (getf effect :push-foes)
      (say game "The foes are hurled away!"))
    (when (getf effect :halt-foes)
      (say game "The foes freeze mid-stride!"))
    (when (getf effect :calm)
      (say game "A strange calm settles over the foes."))
    (when (getf effect :summon)
      (say game "A ~A answers the call -- and fades away again."
           (getf effect :summon)))
    (let ((fold (getf effect :teleport)))
      (when fold
        (cond
          ;; no walking away mid-fight, by whatever door: the cast
          ;; menu refuses a teleport in combat, and this catches the
          ;; ways in that never saw the menu (an item's free cast, a
          ;; scripted CAST-SPELL) — and none from inside a location,
          ;; whose page would go on standing over a party long gone
          ((or (game-combat game) (game-location game))
           (say game "Space folds and shimmers, but the way stays shut."))
          ((and (integerp fold) (consp target))
           (%teleport-offset game (first target) (second target)))
          ;; a flight to a named place: TARGET is the destination's
          ;; name, straight off the picker
          ((and (eq fold t) (symbolp target) (find-destination target nil))
           (travel-to-destination game target))
          ;; a prompt that never happened — a scripted cast with no
          ;; target, or a destination nobody registered
          (t
           (say game
                "Space folds and shimmers, but the way stays shut.")))))))

(defun %teleport-offset (game dir distance)
  "Fold space DISTANCE squares toward DIR: step the map's own NEIGHBOR
so wrapping zones fold around the seam, refuse at a plain map's edge —
the spell is spent either way, Bard's Tale manners — and arrive with
TELEPORT-PARTY, which chains the destination cell's special (a trap
there springs, saving throws and all).  The facing is kept."
  (let ((map (game-map game))
        (x (game-x game))
        (y (game-y game)))
    (dotimes (i distance)
      (multiple-value-bind (nx ny) (neighbor map x y dir)
        (unless nx
          (say game "Space folds and shimmers, but the way stays shut.")
          (return-from %teleport-offset))
        (setf x nx y ny)))
    (say game "Space folds -- the world lurches!")
    (teleport-party game x y)))

(defun %disarm-traps-ahead (game reach)
  "The :DISARM-TRAPS effect: destroy — for good, the flag rides in the
save — every top-level TRAP op on the REACH cells ahead of the party
in its facing, stopping at the map's edge.  Line-of-facing magic: no
wall check (corridors are where traps live).  A trap hidden inside
WHEN-FLAG or ONCE stays hidden from the zap."
  (let ((map (game-map game))
        (x (game-x game))
        (y (game-y game))
        (dir (game-facing game)))
    (dotimes (i reach)
      (multiple-value-bind (nx ny) (neighbor map x y dir)
        (unless nx (return))
        (setf x nx y ny)
        (let ((ops (cell-special map x y)))
          (when (and (consp ops)
                     (find 'trap ops :key (lambda (op)
                                            (and (consp op) (first op))))
                     (not (flag game (trap-disarmed-flag map x y))))
            (set-flag game (trap-disarmed-flag map x y))
            (say game "A hidden trap is destroyed!"))))))
  (say game "The way ahead is made safe."))

(defun %spell-out-of-reach-p (game type)
  "Does spell TYPE fall short of the nearest enemy group?  True only
when the campaign gave the spell a :REACH, the spell is one that
reaches for the enemy at all (EFFECT-SPEC-REACHES-FOES-P — a mending
word measures no distance), and the fight's nearest group stands
beyond it (COMBAT-DISTANCE).  A spell with no reach measures nothing
and always carries — the rule before distance existed."
  (let ((reach (spell-type-reach type))
        (combat (game-combat game)))
    (when (and reach combat
               (effect-spec-reaches-foes-p (spell-type-effect type)))
      (let ((distance (combat-distance combat)))
        (and distance (> distance reach))))))

(defun %spell-strike-blocked-p (game type)
  "Say why and return T when spell TYPE cannot reach what it aims at:
a battle effect with no fight around it, nothing left alive to strike,
or an enemy-facing word whose reach falls short of the nearest group.
Both casts and (:cast SPELL) item triggers refuse through this check."
  (let ((effect (spell-type-effect type)))
    (cond
      ((and (effect-spec-combat-only-p effect)
            (not (game-combat game)))
       (say game "There is nothing to strike ~A at."
            (spell-type-title type))
       t)
      ((and (effect-spec-combat-only-p effect)
            (null (alive-monsters (game-combat game))))
       (say game "There is nothing left to strike.")
       t)
      ((%spell-out-of-reach-p game type)
       (say game "~A falls short at ~D feet."
            (spell-type-title type)
            (combat-distance (game-combat game)))
       t))))

(defun %resolve-spell-cast (game hero type target)
  "The shared tail of a resolving cast — a hero's own (CAST-SPELL) or
an item's (:cast SPELL) trigger: apply TYPE's instant keys for caster
HERO and install its timed keys as one effect record."
  (let ((effect (spell-type-effect type)))
    (%apply-instant-effects game hero effect target
                            (spell-type-reach type))
    (when (loop for entry in *timed-effect-keys*
                thereis (getf effect (first entry)))
      (apply-effect-spec game (spell-type-title type) effect
                         :image (spell-type-image type)))))

(defun cast-spell (game hero name &optional target)
  "HERO casts spell NAME (on TARGET, a hero, when the spell mends one
chosen hero — defaults to the caster).  Says why and returns NIL when
the hero cannot cast it (unknown, no sp, a battle spell out of
combat, nothing to strike); otherwise pays the sp, applies the
instant keys and installs the timed keys as one effect record, emits
:SPELL-CAST and returns T."
  (let ((type (find-spell-type name)))
    (cond
      ((not (spell-known-p hero name))
       (say game "~A does not know ~A." (hero-name hero)
            (spell-type-title type))
       nil)
      ((< (hero-sp hero) (spell-type-cost type))
       (say game "~A lacks the spell points for ~A." (hero-name hero)
            (spell-type-title type))
       nil)
      ((%spell-strike-blocked-p game type)
       nil)
      (t
       (decf (hero-sp hero) (spell-type-cost type))
       (say game "~A casts ~A!" (hero-name hero) (spell-type-title type))
       (%resolve-spell-cast game hero type target)
       (emit game :spell-cast hero name)
       t))))

;;; ---------------------------------------------------------------------
;;; The cast interaction model (shared by both front-ends).

(defstruct (cast-view (:constructor %make-cast-view))
  hero                ; the chosen caster, or NIL while picking
  spell               ; the chosen spell name, or NIL while picking
  in-combat           ; T: committing fights one COMBAT-ROUND;
                      ; :ORDERS: committing returns the pick as a
                      ; round action (the combat-orders flow)
  dir                 ; an :OFFSET spell's chosen heading, or NIL
  distance            ; the count being typed (a digit string), or NIL
  (top 0))            ; scroll offset into the spell list

(defun make-cast-view (&key in-combat hero)
  "HERO presets the caster (the combat-orders flow asks for one hero's
pick); NIL starts at the who-casts page."
  (%make-cast-view :in-combat in-combat :hero hero))

;;; The destination picker is the same page for a spell and for the
;;; item that casts one, so both front-end flows read it from here.

(defun destination-rows (prompt)
  "The registered destinations as a numbered menu under PROMPT — the
page a :DESTINATION spell or item asks its question on.  At most nine
rows carry a digit key; a campaign that registers more has written a
menu no hand can reach past the ninth, which DEFINE-DESTINATION's
order makes its own choice."
  (append
   (list prompt "")
   (let ((i 0))
     (mapcar (lambda (where)
               (incf i)
               (menu-numbered
                i (format nil "~D) ~A" i (destination-title where))))
             (destinations)))))

(defun destination-by-digit (digit)
  "The destination DIGIT picks (1-based, menu order), or NIL."
  (let ((where (and digit (plusp digit) (nth (1- digit) (destinations)))))
    (when where
      (destination-name where))))

(defun %cast-commit (game view target)
  "Resolve the completed pick: cast directly; in combat fight one
round where the caster casts and everyone else attacks; in :ORDERS
mode hand the pick back as (:ACTION (:CAST SPELL [TARGET]))."
  (let ((hero (cast-view-hero view))
        (spell (cast-view-spell view)))
    (cond
      ((eq (cast-view-in-combat view) :orders)
       (list :action (if target
                         (list :cast spell target)
                         (list :cast spell))))
      ((cast-view-in-combat view)
       (combat-round game
                     (mapcar (lambda (h)
                               (if (eq h hero)
                                   (list :cast spell target)
                                   :attack))
                             (alive-heroes game)))
       :done)
      (t (cast-spell game hero spell target)
         :done))))

(defun cast-lines (game view)
  "The current cast menu as a list of menu lines — the front-ends draw
these verbatim (the SHOP-LINES pattern); option rows carry their pick
key (see MENU-NUMBERED)."
  (let ((hero (cast-view-hero view))
        (spell (cast-view-spell view)))
    (append
     (list "*** Cast a Spell ***" "")
     (cond
       ((null hero)
        (append
         (list "Who casts?" "")
         (let ((i 0))
           (mapcan (lambda (h)
                     (incf i)
                     (when (hero-caster-p h)
                       (list (menu-numbered
                              i (format nil "~D) ~A  (SP ~D/~D)"
                                        i (hero-name h)
                                        (hero-sp h) (hero-max-sp h))))))
                   (game-party game)))))
       ((null spell)
        ;; the rows first, so the head can carry the window's range
        ;; (MENU-SCROLL-HEAD): the numbers are the keys and restart in
        ;; every window, so a scrolled book needs telling apart
        (let ((rows (menu-scrolled-lines
                     (spells-for-hero hero) (cast-view-top view)
                     (lambda (i name)
                       (menu-numbered
                        i (format nil "~D) ~A  ~D sp~:[  (no sp)~;~]"
                                  i (spell-title name)
                                  (spell-type-cost (find-spell-type name))
                                  (>= (hero-sp hero)
                                      (spell-type-cost
                                       (find-spell-type name)))))))))
          (append
           (menu-scroll-head
            (format nil "~A casts.  SP ~D/~D"
                    (hero-name hero) (hero-sp hero) (hero-max-sp hero)))
           (list "")
           rows)))
       ((eq (spell-target-kind spell) :offset)
        (if (null (cast-view-dir view))  ; the heading first, then the count
            (list (format nil "~A -- which way?" (spell-title spell))
                  ""
                  (menu-option #\n "North")
                  (menu-option #\e "East")
                  (menu-option #\s "South")
                  (menu-option #\w "West"))
            (let ((range (getf (spell-type-effect (find-spell-type spell))
                               :teleport)))
              (list (format nil "How many squares (1-~D)?  ~A_"
                            range (cast-view-distance view))
                    ""
                    "Type the count; Return casts"))))
       ((eq (spell-target-kind spell) :destination)
        (destination-rows (format nil "~A -- where to?" (spell-title spell))))
       (t                              ; a healing spell picks its target
        (append
         (list (format nil "~A on whom?" (spell-title spell)) "")
         (let ((i 0))
           (mapcar (lambda (h)
                     (incf i)
                     (menu-numbered
                      i (format nil "~D) ~A  (HP ~D/~D)"
                                i (hero-name h)
                                (hero-hp h) (hero-max-hp h))))
                   (game-party game)))))))))

(defun cast-act (game view char)
  "Apply key CHAR to the cast menu.  The pages follow the spell's
SPELL-TARGET-KIND: a caster, a spell, and then — where the spell asks
one — a hero, a heading and a count, or one of the registered
destinations.  Returns :DONE when a cast resolved (the front-end drops
the view) — in :ORDERS mode \(:ACTION (:CAST ...)) instead —
:CANCELLED on Esc at the top level, else NIL."
  (let ((hero (cast-view-hero view))
        (spell (cast-view-spell view))
        (digit (digit-char-p char)))
    (cond
      ;; picking the caster
      ((null hero)
       (cond ((and digit (<= 1 digit (length (game-party game))))
              (let ((h (nth (1- digit) (game-party game))))
                (when (and (hero-caster-p h) (hero-alive-p h))
                  (setf (cast-view-hero view) h)))
              nil)
             ((eql char #\Escape) :cancelled)
             (t nil)))
      ;; picking the spell
      ((null spell)
       (cond (digit
              (let ((name (menu-window-pick (spells-for-hero hero)
                                            (cast-view-top view) digit)))
                (when name
                  (if (spell-castable-p game hero name)
                      (case (spell-target-kind name)
                        ;; each of the three asks one more question
                        ((:hero :offset :destination)
                         (setf (cast-view-spell view) name)
                         nil)
                        (t
                         (setf (cast-view-spell view) name)
                         (%cast-commit game view nil)))
                      (progn
                        (say game "~A cannot cast ~A now."
                             (hero-name hero) (spell-title name))
                        nil)))))
             ((eql char #\Escape)
              (setf (cast-view-hero view) nil
                    (cast-view-top view) 0)
              nil)
             (t
              (let ((top (menu-scroll (cast-view-top view) char
                                      (length (spells-for-hero hero)))))
                (when top (setf (cast-view-top view) top)))
              nil)))
      ;; the offset prompt: heading, then count (the TRADE-VIEW manners)
      ((eq (spell-target-kind spell) :offset)
       (if (null (cast-view-dir view))
           (case char
             (#\n (setf (cast-view-dir view) :north
                        (cast-view-distance view) "") nil)
             (#\e (setf (cast-view-dir view) :east
                        (cast-view-distance view) "") nil)
             (#\s (setf (cast-view-dir view) :south
                        (cast-view-distance view) "") nil)
             (#\w (setf (cast-view-dir view) :west
                        (cast-view-distance view) "") nil)
             (#\Escape (setf (cast-view-spell view) nil) nil)
             (t nil))
           (let ((entry (cast-view-distance view)))
             (cond
               ((eql char #\Return)
                (let ((n (if (string= entry "") 0 (parse-integer entry)))
                      (range (getf (spell-type-effect
                                    (find-spell-type spell))
                                   :teleport)))
                  (cond ((zerop n) nil)  ; nothing asked, nothing done
                        ((> n range)
                         (say game "~A cannot fold space that far."
                              (hero-name hero))
                         (setf (cast-view-distance view) "")
                         nil)
                        (t (%cast-commit
                            game view
                            (list (cast-view-dir view) n))))))
               ((eql char #\Escape)
                (setf (cast-view-dir view) nil
                      (cast-view-distance view) nil)
                nil)
               ((eql char #\Backspace)
                (when (plusp (length entry))
                  (setf (cast-view-distance view)
                        (subseq entry 0 (1- (length entry)))))
                nil)
               ((and digit (< (length entry) 2))
                (setf (cast-view-distance view)
                      (format nil "~A~D" entry digit))
                nil)
               (t nil)))))
      ;; picking where the flight lands
      ((eq (spell-target-kind spell) :destination)
       (cond ((destination-by-digit digit)
              (%cast-commit game view (destination-by-digit digit)))
             ((eql char #\Escape)
              (setf (cast-view-spell view) nil)
              nil)
             (t nil)))
      ;; picking the heal target
      (t
       (cond ((and digit (<= 1 digit (length (game-party game))))
              (%cast-commit game view (nth (1- digit) (game-party game))))
             ((eql char #\Escape)
              (setf (cast-view-spell view) nil)
              nil)
             (t nil))))))
