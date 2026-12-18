# Paths are relative to the organ_alignment folder. 'raw_midi/' stands for the
# per-player MIDI folders of the ORgAN dataset (participant numbers as in the dataset).
# ####### FOR ANY PERFORMANCE WITH TWO MANUALS


# The Great manual is reading in the MIDI 3 octaves too low. Therefore, IF column D == 3, 
# any numeric value in column E needs to be increased by 36.
from mido import MidiFile
import pretty_midi
import os

# Your MIDI file path
midi_path = "raw_midi/02/02_Q_MIDI/02_Q_MendelssohnIIredo.MID"
mid = MidiFile(midi_path)



# ------------------------------------------------------------
# Transpose every instrument whose name is NOT 'pedals'
# (case-insensitive, leading/trailing spaces ignored)
# ------------------------------------------------------------
for idx, track in enumerate(mid.tracks):
    # --- get the track name (empty string if none) ---
    name = ''
    for msg in track:
        if msg.type == 'track_name':
            name = msg.name.strip().lower()
            break

    if name == 'great':
        print(f"Transposing track {idx}: name={name!r}, messages={len(track)}")
        for msg in track:
            if msg.type in ('note_on', 'note_off'):
                msg.note = max(0, min(msg.note + 36, 127))  # keep within 0-127
    else:
        print(f"Leaving PEDALS unchanged for track {idx}")

# 1. Count notes for each instrument
# note_counts = [(idx, len(instr.notes)) for idx, instr in enumerate(midi.instruments)]

# for i, inst in enumerate(midi.instruments):
#     print(
#         f"{i:2d}: name={inst.name!r:<15} "
#         f"program={inst.program:3d}  "
#         f"channel={getattr(inst, 'channel', None)}  "
#         f"notes={len(inst.notes)}"
#     )

# 2. Find indices of the two instruments with most notes
# note_counts.sort(key=lambda x: x[1], reverse=True)
# print("Note counts:", note_counts)
# top2_idxs = [idx for idx, count in note_counts[:2]]
# print("Top 2 indices:", top2_idxs)

# channels_to_transpose = 
# # Diagnostic: print
# print("The two instruments with the most notes are tracks:", top2_idxs)

# # 3. Transpose notes in those instruments
# for idx in top2_idxs:
#     instr = midi.instruments[idx]
#     print(f"Instrument {idx} has {len(instr.notes)} notes")
#     for note in instr.notes:
#         note.pitch = min(max(note.pitch + 36, 0), 127)

# 4. Save new MIDI file with new name
base = os.path.basename(midi_path)
name, ext = os.path.splitext(base)
output_dir = 'output'
output_path = os.path.join(output_dir, f"{name}_adjustedmidiinput.mid")

mid.save(output_path)
print(f"Adjusted MIDI saved to: {output_path}")





# ####### FOR BEFORE QUEENS SECOND MANUAL ADDED

# from mido import MidiFile, Message
# import os

# midi_path = 'raw_midi/25/Queens/25_Q_MIDI/25_Q_BIredo.MID'
# mid = MidiFile(midi_path)

# TRACKS_TO_SHIFT = []          # will collect indices to transpose
# THRESHOLD = 3                # polyphony ≥ 2 means “polyphonic”

# # --------------------------------------------------
# # 1. measure polyphony track-by-track
# # --------------------------------------------------
# for idx, track in enumerate(mid.tracks):
#     events = []
#     time_accum = 0
#     for msg in track:
#         time_accum += msg.time
#         if msg.type == "note_on":
#             if msg.velocity > 0:                # real note-on
#                 events.append((time_accum, +msg.note))
#             else:                               # velocity 0 → note-off
#                 events.append((time_accum, -msg.note))
#         elif msg.type == "note_off":
#             events.append((time_accum, -msg.note))

#     events.sort(key=lambda x: x[0])             # chronological
#     active = set()
#     max_poly = 0
#     for _, val in events:
#         pitch = abs(val)
#         if val > 0:
#             active.add(pitch)
#         else:
#             active.discard(pitch)
#         max_poly = max(max_poly, len(active))

#     print(f"Track {idx}: max polyphony = {max_poly}")
#     if max_poly >= THRESHOLD:
#         TRACKS_TO_SHIFT.append(idx)

# # --------------------------------------------------
# # 2. transpose only the selected tracks
# # --------------------------------------------------
# for idx in TRACKS_TO_SHIFT:
#     track = mid.tracks[idx]
#     print(f"Transposing track {idx} (+24)")
#     for msg in track:
#         if msg.type in ("note_on", "note_off"):
#             msg.note = max(0, min(msg.note + 24, 127))

# # --------------------------------------------------
# # 3. write output
# # --------------------------------------------------
# base, ext = os.path.splitext(os.path.basename(midi_path))
# out_dir = "output"
# os.makedirs(out_dir, exist_ok=True)
# out_path = os.path.join(out_dir, f"{base}_adjustedmidiinput{ext}")
# mid.save(out_path)
# print("Saved:", out_path)