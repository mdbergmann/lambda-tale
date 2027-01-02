# Design notes

Reasoning that used to live in the README.  It is kept here because
it explains *why* a thing is the way it is, not what a user does with
it; each note names the manual chapter that states the resulting
behaviour.

## The lores layout budget

(Behaviour: [Tuning and tooling](../docs/6-tuning-and-tooling.md),
"Display profiles".)

`:lores` is a **320x200 layout** in **32 colours**, the ECS target:
half the chip-RAM/DMA cost of hires and near-square pixels for the
art.  200 lines rather than PAL's 256 so **one layout serves PAL and
NTSC alike** — an NTSC machine has no 256-line mode to fall back on.
That budget sizes the 120x100 viewport: the chrome pads, view, plaque
and the seven solid-set roster rows fill it exactly — roster row 7
ends on the last usable line, with the chrome ring's clearance below
it.  The effect strip at the message column's foot is 20 pixels
bought from dead seams in the layout — page slack, flush strip bottom
— so the message page above it still clears eleven rows of text:
enough that the shop's and the character sheet's last option stays on
the page.

## Screen height and display mode

The **screen** is a separate question from the layout, and it grows
to fit the display it landed on: `play-amiga` asks the display
database how tall the chosen mode really is
(`amiga.intuition:display-mode-height`) and opens the screen at that
height, capped by the profile's `screen-max-height` (256 here).  So
PAL opens 320x256 and NTSC 320x200, with the backdrop window clamped
to the 200-line layout either way — the game lays out identically on
both, and only the background below it differs.  There is no PAL/NTSC
test in the engine; the database answers for whatever the machine
actually is, RTG included.  A screen shorter than its display is one
an emulator's auto-zoom crops and rescales and a real monitor
letterboxes, which is the point of asking.

Which display it lands on is a third question, and the profile's
`screen-max-height` answers that one too: `BestModeIDA` is asked for
**256** rows here, not the layout's 200.  It matches on the size it
is handed, and on a machine carrying both a chipset display and an
RTG board 320x200 is an *exact* hit on an RTG mode — so asking for
the layout would put the game on the graphics card, where its pixels
are resampled to the monitor instead of shown.  Asking for the
tallest display the profile would accept keeps the native mode in
front there and changes nothing elsewhere: a machine with no 320x256
returns its own best fit, which the clamp above brings back to the
layout.

## How a pack loads

(Behaviour: [Art and sound](../docs/5-art-and-sound.md); the
`*wall-load-planar*` knob is in [Tuning and
tooling](../docs/6-tuning-and-tooling.md).)

On the Amiga the pieces load **without ever becoming chunky**: an
ILBM plane row and an Amiga BitMap plane row have the same layout, so
the rows are poked straight into a scratch planar BitMap and the
blitter moves them into the piece's own display-format bitmap
(`tale:*wall-load-planar*`, on by default; bind it to `NIL` for the
portable chunky path through `WriteChunkyPixels`).  The cookie-cut
mask comes from the same rows — for the usual pen-0 transparent key
it is just the OR of the planes, folded once and reused both to
decide whether a piece needs a mask at all and as the chip-RAM mask
plane.  Location pictures, portraits and effect icons load through
the same planar recipe.  All the per-byte and per-row work runs at C
speed on amilisp: the file arrives through the bulk `read-sequence`
path, the whole `BODY` is decoded in a single `ext:unpack-byterun1`
call, each plane's rows are gathered out of that interleaved buffer
with one `ext:copy-rows` call per plane (the pure-CL loops are kept
as the portable fallbacks), and the mask fold is a `map-into
#'logior` over the packed plane bytes.

`read-ilbm` (chunky pens) remains the general reader and is what the
host renderer, the pointer sprites and the asset generator use;
`read-ilbm-planar` is the Amiga load path.  The two are cross-checked
pen for pen in `tests/run-tests.lisp`, and the Amiga suite blits a
loaded piece back off the screen to confirm it carries the pens its
ILBM declares.

The rendering path is **RTG-safe** — no chipset or planar
assumptions: pieces are uploaded once into `AllocBitMap` bitmaps in
the display's native format, and the walls are composited over the
backdrop with `BltMaskBitMapRastPort`, transparent where the piece
uses pen 0.

## The menu model

(Behaviour: [Playing](../docs/2-playing.md), "Keys".)

Menu option rows carry their pick key (`menu-option` /
`menu-numbered` in `src/events.lisp`), so front-ends map clicks to
keys without parsing the text.  A page emits **one option per row**,
the Bard's Tale look; a page with fewer rows than that needs squeezes
in order — spacer rows go first, then the options themselves **pack
onto shared rows** (`fit-menu-lines`), each keeping its own click
target on the packed row (`menu-line-spans`).  So a short page loses
its blank lines and its vertical listing before it loses an option,
and the last row — the sheet carousel's `NEXT`, the shop's `Pool
gold` — stays on the page and stays clickable.

A menu list deeper than a page — a big shop stock, a full pack on the
sell page or the character sheet, a fat spell book — **scrolls**:
`u`/`d` (or the scrollbar at the page's right edge — a click above
the thumb is a window up, below it down) move the window and digits
pick within it (`menu-window` in `src/events.lisp`).  Because those
digits are the keys, they count from `1` again in every window — so a
scrolled list says which entries it is showing, `Spells: 9-16 of 24`,
on the head standing over it where the column can hold both and on a
row of its own where it cannot (`menu-scroll-head`).  Without it the
second window of a long book reads as the same eight entries over
again.

The menu strip is data — `*menu-strip*` in `src/keys.lisp`, where
the host suite checks both its layout and the pick decode; the Amiga
front-end turns it into the GadTools `NewMenu` array.  No item shows
a shortcut: Intuition can only ever offer right-Amiga+key there, and
the game's own keys are `Shift-S`, `Shift-L`, `Q`, `M`, `H`, `C`, `P`
and `U`, so the help page stays the one place that says what they
are.

## Notices and banners

(Behaviour: [Worlds](../docs/3-worlds.md), "Locations".)

A location page's title banner drops its closing `***` when the full
`*** TITLE ***` would overflow the narrowest takeover column — the
ornament may not cost the page a row.  For the same reason a location
model may answer a key with `(:notice TEXT)` instead of a note row: a
sentence wider than that column would wrap, and a wrapped row on a
full page costs the menu its spacer and packs its options onto shared
rows, so the page visibly reflows around the answer.  The instruction
puts TEXT alone under the banner (`notice-lines`), holds it
`*notice-linger*` seconds — the Amiga front-end; the host speaks it
through the log — and then the menu returns exactly as it was.

## The bank account is the hero's

(Behaviour: [Worlds](../docs/3-worlds.md), "Locations".)

A `:bank` location keeps no ledger of its own: the deposit and the
minute it was last settled to ride on the hero (`bank`, `bank-time`
in `src/party.lisp`, saved with the rest of the sheet).  A ledger
per location would mean a deposit made in one town is unreachable
from the next, and a world with three towns would want three walks
home; per hero, any bank shows the same balance, which is the
convenience a bank is for.  The price of that is that the *visited*
bank's rate pays the interest owed — a campaign that wants its towns
to differ prices the vault it wants used.

Interest is settled on the doorstep (`bank-accrue` from
`enter-location`), for the party and the roster alike, rather than
by the clock as it runs: the clock ticks on every step and every idle
heartbeat, and an accrual there would be a per-minute ledger walk for
a number nobody is looking at.  Whole days only, compounded a day at a
time and rounded down, so the sum a player reads is the sum the rule
gives and a deposit too small to earn a coin a day earns nothing —
the remainder minutes carry forward, so leaving an hour before
midnight costs no day.

## The guild book

(Behaviour: [Playing](../docs/2-playing.md), "Locations" and "Saving".)

A named save is a photograph of one game; the characters are the
player's across every game, the way Bard's Tale kept them on a
character disk apart from any party.  So the hall lives in a register
of its own, `saves/guild.book` (`src/guild-book.lisp`), and a save
writes only its party.  Of the alternatives, heroes kept *only* in
the book with saves naming their marchers would keep one copy of each
hero current, but loading an older save would no longer roll its
heroes back with its world, and quest items and story flags would
drift apart; a book of the waiting heroes only goes stale the other
way — an empty hall for a new game while everyone is out with some
save.

The book is written at every change of the hall (all of which happen
at the desk), when the party steps out of the guild (Bard's Tale
wrote the party to disk on the way out), and with every save — so a
hero out adventuring stands in the book as the last save saw them,
which is as fresh as anything unsaved can be.  Loading takes the
party from the save and the hall from the book; a name in both
marches, and the book's copy stands aside until the next write.  That
is the character-disk clone, left deliberately: preventing it costs a
marching flag and a question at the desk, and it only arises from
loading an older save over a hall that has moved on.  The campaign's
opening heroes are the book's first page, rolled once — striking one
is final, which is what a register means.

## The figure core is fixed

(Behaviour: [Art and sound](../docs/5-art-and-sound.md), "Figures".)

The figure core is eight hand-picked constants, deliberately **not**
derived from the art that uses it: a core computed over the bestiary
would mean monster #17 changes the core and every pack in every world
goes stale.  Fixed means a new monster is a new file and nothing else
moves.  The pen audit in `generate-figure` runs on the host, where a
per-pixel scan is free; a 68020 doing it at load time would not be.

## The type

The overlay pages, the takeover and the whole map page set the same
face as the log — the engine's 5x7-on-6px condensed bold cut, the
metrics of the actual Bard's Tale II text — so the Amiga UI carries
one type size throughout.  The roster's rows are set solid — one
glyph box each, no leading — the way a printed roster reads.

## Houses by rule

(Behaviour: [Worlds](../docs/3-worlds.md), "Locations".)

A Bard's Tale city has a front door on every street-facing cell, and
spelled out per door that is hundreds of `location` ops saying the
same three things.  Closure's town carried four hundred of them, and
they were the town's load time: the art is cached in the `.mapc`
sidecar, but the story forms are read from the text on every load,
about a second of it on a 68020 for the houses alone, paid on every
return from the cellar.  So the zone declares the houses once, in a
`:houses` table, and the table is dealt out over the bare doors when
the forms are in (`%expand-houses`) — the specials the map spells
out are then the places that matter.

The table is indexed by **wall style**, not the other way round.
The view already gives a building mass one style and picks its wall
pieces by it; a house spelled out per door had to pin that style
(`:style`) so the facade the party faced matched the wall it walked
past, and the generator had to know the pack's variant order to do
it.  Letting the style pick the house removes the coupling: the
table's order is the pack's variant order, a pin still works, and a
named house is a title.  The dealt-out ops are shared, one list per
style, so the houses cost the map a hash entry each — less than the
parsed forms did.

On the map page a zone with a table draws its doors as walls.  In a
town where every door is a house front the amber traced every lane on
both sides and the two things amber is for, the party marker and the
legend markers, drowned in it.  A dungeon declares no table and keeps
its amber doors: there a door is the automap's only record of where a
wall can be passed.

## A sign over the door

(Behaviour: [Worlds](../docs/3-worlds.md), "Locations".)

Houses by rule made the ordinary door cheap, and left a game with no
way to make one door worth trying: a named `:house` wears its block's
front, so from the street it is one of three hundred, and a player who
wants what is behind it has to open all of them.  A front of its own
answers that, but it is a painting per house per wall look, and the
point of the house table was that a house should cost a line.

So the tell is text, on the one piece of chrome that already names
places.  `:sign` is read while the party stands before the door facing
it — `facing-location-op`, the same test that picks the facade and
marks a place found — and it wins over the region's name for exactly
that long.  Turning is the search: a street is walked once and its
doors looked at, none of them opened.

It is its own key and not `:plaque`.  `:plaque` names the room the
party is in and wins over everything while it is there; a game may
want the street's name to stay up indoors (a house stands on its
street) and still hang a sign outside, or the reverse.

A signed house is legended.  The legend left houses off because a
city block of markers buries the places that matter; a house the
street can name is one of those places, and a player who found it once
should not have to find it again.  The marker carries the title, as
every marker does — the sign is the short form for fourteen
characters of plaque.

## A tune in voices

(Behaviour: [Art and sound](../docs/5-art-and-sound.md), "Sound packs".)

Music on this hardware is usually a player routine: a few short
instrument samples and a score, stepped fifty times a second from an
interrupt.  The engine cannot keep that beat.  It runs on a Lisp with
a stop-the-world collector and has no interrupt of its own, so
anything it did per note would land late whenever a collection or a
tile-pack load was in the way — and rhythm is the one thing a
listener does not forgive.  So a tune is rendered ahead of time and
the hardware does all the timekeeping: every voice is one sample
looping on its own channel, started once and never touched again.
Paula clocks its four channels off a single crystal, which is why
voices whose lengths divide one another stay locked for as long as
the party cares to stand there, and why the rule about lengths is the
game's to keep in its data rather than the engine's to enforce.

That makes the start the only moment that can go wrong.  The voices
are started back to back, the start is timed, and when something fell
between two of them it is done over — a voice a tenth of a second
late would stay a tenth of a second late.

A voice per channel also buys back the memory a rendered tune costs.
A channel holds 131072 samples in one write, sixteen seconds at 8
kHz, and one mixed-down sample would spend all of it on every voice
alike.  Apart, only the melody needs the whole length: an
accompaniment that repeats is stored once, and can spend the saving
on a higher rate.

The sides are dealt rather than chosen because the device hands out
whatever is free in its own order.  A tune therefore takes every
spare channel for a moment, keeps the ones its voices need and gives
the rest back: taking only as many as there are voices would put a
two-voice tune beside the cue channel on the two right-hand channels.
The cue channel is opened first and
takes the first channel, on the left; the lead voice therefore goes
right, where no cue speaks over it, and the others alternate from
there.  A tune thins out from its last voice — never from its first:
an accompaniment playing on without its melody sounds like a fault,
a melody alone sounds like a choice.

## Regions are names, not rules

A city's streets have names, and the party should be able to read the
one it walks.  `(region NAME SPAN...)` gives a map that and no more:
a name over a set of cells, looked up by `MAP-REGION-AT`.

- **Spans, not cells.**  A 30x30 town has some 360 street cells; as
  cell lists that is 360 conses to read on every load, as rectangles
  a street is two or three.  The lookup walks the span list: a few
  dozen comparisons a frame.
- **The plaque, not the log.**  The name shows where the zone's would:
  on the plaque under the view, which repaints alone when a step
  changes it, and on the map footer.  A log line per street entered
  would bury what the log is for.
- **Nothing reads it.**  Encounters, darkness and houses stay the
  zone's business.  A region that wants to *do* something is a cell
  special on the cells that do it.

## Milestones

The engine grew in milestones: M0 the map model, movement, automap
knowledge and the host walkabout; M1 the wireframe first-person view;
M2 the events and cell-specials story layer, the party, round-based
combat and save games; M2.5 the Bard's Tale screen layout, large maps
and the RTG-aware custom screen; M3 ILBM loading and blitted wall
graphics; M3.5 swappable tile packs, per-pack palettes, the backdrop
and the display profiles; M4 the game proper — the separate Closure
project — with zones, travel, shops, day and night, spells, songs,
named saves and sound landing as it needed them.  The milestone tags
survive in a few source comments and in `specs/ui-and-engine.md`.
