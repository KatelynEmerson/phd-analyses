# Paths are relative to the organ_alignment folder. 'raw_midi/' stands for the
# per-player MIDI folders of the ORgAN dataset (participant numbers as in the dataset).
# The Great manual is reading in the MIDI 3 octaves too low. Therefore, IF column D == 3, 
# any numeric value in column E needs to be increased by 36.

# import pandas as pd
# import os

# csv_path = 'raw_midi/17/Queens/17_Q_MIDI/Other MIDI files/Movements - CSV and MID files/17_Q_MendelssohnI.csv'
# df = pd.read_csv(csv_path)
# df_adjusted = df.copy()

# mask = df_adjusted.iloc[:, 3].astype(str).str.strip().isin(['0', '1'])
# df_adjusted.loc[mask, df.columns[4]] += 36

# # Create output filename in the 'output' folder, preserving original filename + _adjusted
# basename = os.path.basename(csv_path)
# base, ext = os.path.splitext(basename)
# output_dir = 'output'  # Adjust if your folder is different
# output_path = os.path.join(output_dir, f"{base}_adjusted{ext}")

# df_adjusted.to_csv(output_path, index=False)
# print(f"Saved adjusted CSV to: {output_path}")

from mido import MidiFile
import pretty_midi
import os

# Your MIDI file path
midi_path = 'raw_midi/12/12_Q_MIDI/12_Q_542a.csv'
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