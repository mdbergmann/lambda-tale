;;; Lambda's Tale — the Amiga sound backend.
;;;
;;; Turns the cue layer (src/sound.lisp) audible on AmigaOS: a zone's
;;; sound pack is read with READ-8SVX, every sample uploaded to chip
;;; RAM once, and one audio.device channel (cl-amiga's AMIGA.AUDIO
;;; module) plays the cues — a new cue cuts the one still sounding,
;;; which on a single channel is the honest Bard's Tale behavior.
;;; Everything degrades to silence: no :SFX zone, no pack files, no
;;; free channel (or no audio.device at all) simply leave
;;; *SOUND-BACKEND* uninstalled.
;;;
;;; AMIGA-SOUND-OPEN is idempotent per directory, so the front-end
;;; calls it wherever travel may have changed the zone (the same spots
;;; that swap the tile pack); AMIGA-SOUND-CLOSE gives channel and chip
;;; RAM back on the way out of PLAY-AMIGA.
;;;
;;; Below the cues sits the background-music layer: a location's
;;; :MUSIC looping, quieter, on the channels the cues leave free — one
;;; channel per voice — while the party stands inside; see
;;; AMIGA-MUSIC-PLAY and friends at the bottom.

(require "amiga/audio")
(require "amiga/exec")

(in-package :tale)

(defstruct (amiga-sfx (:constructor %make-amiga-sfx))
  dir       ; the pack directory this state was loaded from
  audio     ; the AMIGA.AUDIO handle
  samples)  ; alist NAME -> (CHIP-PTR LENGTH PERIOD), vocabulary order

(defvar *amiga-sfx* nil
  "The open Amiga sound-pack state, or NIL while silent.")

(defun %amiga-sfx-play (name)
  "The *SOUND-BACKEND* the Amiga front-end installs: play cue NAME's
uploaded sample, cutting whatever still sounds.  Unshipped cues are
silent."
  (let ((entry (and *amiga-sfx*
                    (assoc name (amiga-sfx-samples *amiga-sfx*)))))
    (when entry
      (amiga.audio:play-sample (amiga-sfx-audio *amiga-sfx*)
                               (first (cdr entry))
                               (second (cdr entry))
                               :period (third (cdr entry))))))

(defun %amiga-sfx-upload (pack)
  "Upload PACK's samples ((NAME . SOUND) from LOAD-SOUND-PACK) to chip
RAM: an alist NAME -> (CHIP-PTR LENGTH PERIOD).  Paula plays words, so
an odd sample loses its last byte; one shorter than a word is dropped."
  (let ((uploaded '()))
    (dolist (entry pack (nreverse uploaded))
      (let* ((sound (cdr entry))
             (bytes (sound-bytes sound))
             (len (- (length bytes) (mod (length bytes) 2))))
        (when (plusp len)
          (push (list (car entry)
                      (amiga.exec:alloc-chip-bytes
                       (if (= len (length bytes))
                           bytes
                           (subseq bytes 0 len)))
                      len
                      (amiga.audio:period-for-rate (sound-rate sound)))
                uploaded))))))

(defun amiga-sound-open (dir)
  "Make DIR's sound pack the audible one, replacing whatever pack was
open; a NIL DIR (a zone without sounds) just closes.  Idempotent while
DIR is already the open pack — call it freely wherever travel may have
switched zones.  Returns the state, or NIL when staying silent (no
pack files, no free channel, no audio.device)."
  (unless (and *amiga-sfx* (equal dir (amiga-sfx-dir *amiga-sfx*)))
    (amiga-sound-close)
    (when dir
      (let ((pack (load-sound-pack dir)))
        (when pack
          (let ((audio (amiga.audio:open-audio)))
            (if audio
                (dlog-timed ("sound pack ~A to chip RAM" dir)
                  (setf *amiga-sfx*
                        (%make-amiga-sfx :dir dir :audio audio
                                         :samples (%amiga-sfx-upload pack)))
                  (setf *sound-backend* #'%amiga-sfx-play))
                (dlog "sound: no audio.device channel — staying silent")))))))
  *amiga-sfx*)

(defun amiga-sound-close ()
  "Silence and free everything AMIGA-SOUND-OPEN holds: the cue backend,
the chip-RAM samples, the audio.device channel."
  (when *amiga-sfx*
    (let ((state *amiga-sfx*))
      (setf *sound-backend* nil
            *amiga-sfx* nil)
      (amiga.audio:close-audio (amiga-sfx-audio state))
      (dolist (entry (amiga-sfx-samples state))
        (amiga:free-chip (second entry)))))
  nil)

;;; ---------------------------------------------------------------------
;;; Background music — a location's :MUSIC looped while the party
;;; stands inside (see LOCATION-MUSIC-PATHS).  A tune is one 8SVX per
;;; voice, and every voice gets a channel of its own at a precedence
;;; anything louder may steal and its own chip-RAM sample — so the
;;; cue channel above keeps cutting cues the Bard's Tale way while the
;;; tune plays under them, and a tune of three voices beside it has
;;; all four of Paula's channels sounding, left and right.  The same
;;; silence discipline: an unreadable file, no free channel or no chip
;;; RAM just stay quiet.

(defconstant +music-volume+ 40
  "Every voice's Paula volume (0..64) — under the cues' full 64, so
a door or a coin still speaks over the tune.  The balance between the
voices is the samples' own business.")

(defconstant +music-precedence+ -64
  "The music channels' allocation precedence: quiet background, first
to lose its channel to anyone louder.")

(defconstant +music-start-slack+ 40
  "Milliseconds a tune's voices may take to get under way together
before the start counts as torn and is done over.")

(defstruct (amiga-voice (:constructor %make-amiga-voice))
  file      ; the 8SVX file this voice plays
  audio     ; the AMIGA.AUDIO handle — the voice's own channel
  chip      ; the sample in chip RAM
  len
  period)

(defstruct (amiga-music (:constructor %make-amiga-music))
  files     ; the 8SVX files the tune names, one per voice — kept even
            ; when none of them loaded
  voices)   ; the AMIGA-VOICEs that sound, in the tune's order

(defvar *amiga-music* nil
  "The open background-music state, or NIL while no tune is loaded.")

(defvar *amiga-music-ready* nil
  "True once the session owns its audio cleanup, and only then does a
tune start.  The boot enters its first location — a campaign that
starts at its guild is IN one before the display opens — while the
UNWIND-PROTECT that frees channel and chip RAM is not yet standing,
and a tune begun there would both play to a blank screen through the
tile-pack load and leak its channel if the display then failed to
open.  AMIGA-MUSIC-CLOSE lowers it again.")

(defun %amiga-music-voice (file audio)
  "Load FILE as the voice sounding on the channel AUDIO — its sample in
chip RAM — or NIL when it has to stay silent: an unreadable file, no
chip RAM.  A NIL return leaves AUDIO open, the caller's to close.  A
sample past the device's write ceiling is cut to it (the loop just
comes around early)."
  (let ((sound (handler-case (read-8svx file)
                 (error (e)
                   (dlog "music ~A: ~A — staying silent" file e)
                   nil))))
    (when sound
      (let* ((bytes (sound-bytes sound))
             (len (min (- (length bytes) (mod (length bytes) 2))
                       amiga.audio:+max-sample-bytes+)))
        (when (plusp len)
          ;; a voice is dear chip RAM (up to the write ceiling) — a
          ;; machine too tight for it stays silent, it does not lose
          ;; the session
          (let ((chip (handler-case
                          (amiga.exec:alloc-chip-bytes
                           (if (= len (length bytes))
                               bytes
                               (subseq bytes 0 len)))
                        (error (e)
                          (dlog "music ~A: ~A — staying silent" file e)
                          nil))))
            (when chip
              (%make-amiga-voice
               :file file :audio audio :chip chip :len len
               :period (amiga.audio:period-for-rate
                        (sound-rate sound))))))))))

(defun %amiga-music-channels (wanted)
  "Open the channels for a tune of WANTED voices and return their
handles in voice order — fewer than WANTED when fewer are free.  The
device hands out the free channels in its own order, so every spare
one is taken first, the ones to keep are picked by side
(MUSIC-CHANNEL-KEEP) and the rest are given straight back."
  (let ((spare '()))
    (dotimes (i 4)                      ; Paula has four
      (let ((audio (amiga.audio:open-audio :precedence +music-precedence+)))
        (unless audio
          (return))
        (push audio spare)))
    (let ((kept (mapcar (lambda (mask)
                          (find mask spare
                                :key #'amiga.audio:audio-channel-mask))
                        (music-channel-keep
                         (mapcar #'amiga.audio:audio-channel-mask spare)
                         wanted))))
      (dolist (audio spare kept)
        (unless (member audio kept)
          (amiga.audio:close-audio audio))))))

(defun %amiga-music-load (files)
  "Load FILES as the voices of one tune, in order, each on a channel of
its own (%AMIGA-MUSIC-CHANNELS).  The first voice that has to stay
silent ends the tune there — a tune lists its voices most important
first and thins out from the end, it never plays an accompaniment
without its lead.  Returns the voices that sound."
  (let ((audios (%amiga-music-channels (length files)))
        (voices '()))
    (when (< (length audios) (length files))
      (dlog "music: ~D channels free for ~D voices"
            (length audios) (length files)))
    (dolist (file files)
      (unless audios
        (return))
      (let ((voice (%amiga-music-voice file (first audios))))
        (unless voice
          (return))
        (pop audios)
        (push voice voices)))
    (mapc #'amiga.audio:close-audio audios) ; the channels left unused
    (nreverse voices)))

(defun %amiga-music-start (voices)
  "Start every one of VOICES from the top, back to back, each looping
until stopped; true when the device took them all, NIL when it turned
an accompanying voice down, :NO-LEAD when it turned the first one down
(the caller then drops the tune).  Once they run the loops need no
tending — Paula clocks all four channels off one crystal, so voices
whose lengths divide one another keep their distance for good — which
leaves the start as the one moment that can go wrong: when something
(a collection, most likely) fell between two voices, the start is done
over, twice at most."
  (let ((queued t))
    (dotimes (try 3 queued)
      (let ((began (get-internal-real-time)))
        (setf queued t)
        (dolist (voice voices)
          (unless (amiga.audio:play-sample (amiga-voice-audio voice)
                                           (amiga-voice-chip voice)
                                           (amiga-voice-len voice)
                                           :period (amiga-voice-period voice)
                                           :volume +music-volume+
                                           :cycles 0)
            (when (eq voice (first voices))
              (return-from %amiga-music-start :no-lead))
            (setf queued nil)))
        (when (or (null (rest voices))
                  (<= (* (- (get-internal-real-time) began) 1000)
                      (* +music-start-slack+
                         internal-time-units-per-second)))
          (return queued))
        (dlog "music: the voices started apart (try ~D)" (1+ try))))))

(defun amiga-music-play (files)
  "Loop the tune FILES — a list of 8SVX files, one voice per channel,
or a single file name — as background music until AMIGA-MUSIC-STOP.
FILES already being the loaded tune starts it over from the top.  The
voices start together and loop on their own, so a tune keeps time
only when its voices' lengths divide one another.  A tune whose first
voice the device refuses to start is freed again.  Silent until the
session raised *AMIGA-MUSIC-READY*.  Returns the state, or NIL when
staying silent."
  (unless *amiga-music-ready*
    (return-from amiga-music-play nil))
  (let ((files (if (listp files) files (list files))))
    (unless (and *amiga-music* (equal files (amiga-music-files *amiga-music*)))
      (%amiga-music-free)
      ;; a tune that failed to load still leaves a state carrying its
      ;; file names, so re-entering the same location does not re-read
      ;; a bad file
      (setf *amiga-music* (%make-amiga-music :files files))
      (setf (amiga-music-voices *amiga-music*) (%amiga-music-load files))))
  (when (and *amiga-music* (amiga-music-voices *amiga-music*))
    (let ((queued (%amiga-music-start (amiga-music-voices *amiga-music*))))
      (dolist (voice (amiga-music-voices *amiga-music*))
        (dlog "music ~A: ~D bytes, period ~D, channel ~D"
              (amiga-voice-file voice) (amiga-voice-len voice)
              (amiga-voice-period voice)
              (amiga.audio:audio-channel-mask (amiga-voice-audio voice))))
      (dlog "music: ~D of ~D voices, looping ~A"
            (length (amiga-music-voices *amiga-music*))
            (length (amiga-music-files *amiga-music*))
            queued)
      ;; no tune without its lead: drop it whole, so the next entry
      ;; opens its channels afresh
      (if (eq queued :no-lead)
          (%amiga-music-free)
          *amiga-music*))))

(defun amiga-music-sync (game)
  "Match the loop to where GAME stands: inside a location that names
:MUSIC the tune plays (from the top), anywhere else it stops.  The
call the paths that reach a location without WIRE's handler need by
hand — the first frame (the boot's own :ENTER-LOCATION fired before
*AMIGA-MUSIC-READY* was up) and a save-game load (LOAD-GAME re-enters
the saved location before WIRE attaches the handler)."
  (let ((paths (location-music-paths game)))
    (if paths
        (amiga-music-play paths)
        (amiga-music-stop))))

(defun amiga-music-stop ()
  "Silence the loop but keep the tune loaded — stepping back in
through the same door must not re-read the files."
  (when *amiga-music*
    (dolist (voice (amiga-music-voices *amiga-music*))
      (amiga.audio:stop-sample (amiga-voice-audio voice))))
  nil)

(defun %amiga-music-free ()
  "Give back the channels and chip RAM the loaded tune holds, leaving
the session's readiness alone — AMIGA-MUSIC-PLAY's own swap path."
  (when *amiga-music*
    (let ((state *amiga-music*))
      (setf *amiga-music* nil)
      (dolist (voice (amiga-music-voices state))
        (amiga.audio:close-audio (amiga-voice-audio voice))
        (amiga:free-chip (amiga-voice-chip voice)))))
  nil)

(defun amiga-music-close ()
  "Free everything AMIGA-MUSIC-PLAY holds and close the session's
music for good: the next tune waits for a fresh AMIGA-MUSIC-READY."
  (%amiga-music-free)
  (setf *amiga-music-ready* nil))
