# Paths are relative to the organ_alignment folder. 'raw_midi/' stands for the
# per-player MIDI folders of the ORgAN dataset (participant numbers as in the dataset).
# ### count how many times notes 68, 69, 70, 71 play simultaneously 

# import pretty_midi

# midi_path = 'output/17_Q_MendelssohnI_adjustedmidiinput.mid'
# midi = pretty_midi.PrettyMIDI(midi_path)

# TARGET_NOTES = {68, 69, 70, 71}          # pitches to check
# track = next((tr for tr in midi.instruments
#               if tr.name.strip().lower() == 'swell'), None)
# if track is None:
#     raise ValueError("No track named 'swell' found")

# # ------------------------------------------------------------------
# # Build an event list:  (time,  +pitch) for note_on,  (time, -pitch) for note_off
# # ------------------------------------------------------------------
# events = []
# for n in track.notes:
#     events.append((n.start,  n.pitch))    # note-on  (positive)
#     events.append((n.end,   -n.pitch))    # note-off (negative)

# events.sort(key=lambda x: x[0])           # chronological order

# # Sweep through time, keeping a set of currently-sounding pitches
# active = set()
# simultaneous_count = 0

# for t, val in events:
#     pitch = abs(val)
#     if val > 0:           # note-on
#         active.add(pitch)
#     else:                 # note-off
#         active.discard(pitch)

#     if TARGET_NOTES.issubset(active):
#         simultaneous_count += 1
#         # Optional: print the exact moment
#         # print(f"All four notes active at {t:.3f}s")

# print(f"{simultaneous_count} instances where notes 68, 69, 70, 71 sound together in 'swell' track.")


# ##### trying to find how many times there are swell interpolations in this movement
# import pretty_midi

# midi_path = 'output/17_Q_MendelssohnI_adjustedmidiinput.mid'
# midi = pretty_midi.PrettyMIDI(midi_path)

# # 1 – find the ‘swell’ track
# swell = next((tr for tr in midi.instruments
#               if tr.name.strip().lower() == 'swell'), None)
# if swell is None:
#     raise ValueError("No track named 'swell' found")

# # 2 – collect [start,end) intervals for every note
# intervals = sorted([(n.start, n.end) for n in swell.notes],
#                    key=lambda x: x[0])

# # 3 – merge touching/overlapping intervals
# merged = []
# for s, e in intervals:
#     if not merged or s > merged[-1][1]:          # gap → new group
#         merged.append([s, e])
#     else:                                        # overlap → extend group
#         merged[-1][1] = max(merged[-1][1], e)

# episode_count = len(merged)
# print(f"'swell' sounds in {episode_count} separate time-spans")

# # optional: print their time ranges
# # for i,(s,e) in enumerate(merged,1):
# #     print(f"episode {i}: {s:.3f}s - {e:.3f}s  (dur {(e-s):.3f}s)")

import pretty_midi

midi_path = "output/17_Q_MendelssohnI_adjustedmidiinput.mid"
midi = pretty_midi.PrettyMIDI(midi_path)

# ------------------------------------------------------------------
# locate the swell track
# ------------------------------------------------------------------
swell = next(
    (tr for tr in midi.instruments if tr.name.strip().lower() == "swell"),
    None,
)
if swell is None:
    raise RuntimeError("no track named 'swell'")

TARGET_CHORD = {68, 69, 70, 71}

# ------------------------------------------------------------------
# build (time, +pitch) / (time, –pitch) event list to sweep in order
# ------------------------------------------------------------------
ev = []
for n in swell.notes:
    ev.append((n.start, +n.pitch))
    ev.append((n.end, -n.pitch))
ev.sort(key=lambda x: x[0])

# ------------------------------------------------------------------
# walk the timeline and capture moments when the full target chord is on
# ------------------------------------------------------------------
active = set()
occurrences = []  # list of (start, end) for each chord occurrence
curr_start = None

for t, val in ev:
    pitch = abs(val)
    if val > 0:          # note-on
        active.add(pitch)
    else:                # note-off
        active.discard(pitch)

    if TARGET_CHORD.issubset(active) and curr_start is None:
        curr_start = t                    # chord just began
    elif curr_start is not None and not TARGET_CHORD.issubset(active):
        occurrences.append((curr_start, t))   # chord just ended
        curr_start = None

print(f"found {len(occurrences)} chord occurrences")

# ------------------------------------------------------------------
# replacement maps (index → list of pitches)
# NB: occurrences are 0-based; user list was 1-based
# ------------------------------------------------------------------
replacements = {
    0: [68, 68, 68, 68, 68, 68],
    1: [70, 68, 68],
    2: [68, 68, 68, 68, 70],
    3: [68, 70, 68],
    4: [70, 70, 70, 69, 70],
    5: [68],                       # first chord in instance-6
    6: [68, 71],                   # second chord in instance-6
    # 7: nothing (instance 7)  ← leave empty list or omit key
}

if len(occurrences) < len(replacements):
    raise RuntimeError("More replacements than chords detected")

# ------------------------------------------------------------------
# remove old notes and insert new ones
# ------------------------------------------------------------------
VEL = 100
for idx, (start, end) in enumerate(occurrences):
    # delete any note whose start==start AND pitch in target set
    swell.notes = [
        n for n in swell.notes
        if not (n.start == start and n.pitch in TARGET_CHORD)
    ]

    new_pitches = replacements.get(idx, [])  # default: leave empty
    for p in new_pitches:
        swell.notes.append(
            pretty_midi.Note(velocity=VEL, pitch=p, start=start, end=end)
        )

# keep notes sorted
swell.notes.sort(key=lambda n: (n.start, n.pitch))

# ------------------------------------------------------------------
# write out
# ------------------------------------------------------------------
out_path = midi_path.replace(".mid", "_replaced.mid")
midi.write(out_path)
print("saved", out_path)