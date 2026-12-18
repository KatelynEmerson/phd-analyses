# Paths are relative to the organ_alignment folder. 'raw_midi/' stands for the
# per-player MIDI folders of the ORgAN dataset (participant numbers as in the dataset).
# TODO: Make this into a function that takes 
# - input - path to a score csv file
# - output - path to a midi file that we want to generate

# We'll use pandas to read the csv file
# Presumably we can iterate over the rows of the dataframe and create a note for each row

# The input csv file will have the following columns:
# - Written onset
# - Written offset
# - MIDI note number
# The onset and the offsets are specified in units of bars.
# We need to assume a tempo to convert to a MIDI file;
# Let's make that an input parameter.

# import pretty_midi 
# # Create a PrettyMIDI object
# cello_c_chord = pretty_midi.PrettyMIDI()
# # Create an Instrument instance for a cello instrument
# cello_program = pretty_midi.instrument_name_to_program('Cello')
# cello = pretty_midi.Instrument(program=cello_program)
# # Iterate over note names, which will be converted to note number later
# # Actually, in KE's file, this step has already been done and appears in 'MIDI note number' column
# for note_name in ['C5', 'E5', 'G5']:
#     # Retrieve the MIDI note number for this note name
#     note_number = pretty_midi.note_name_to_number(note_name)
#     # Create a Note instance for this note, starting at 0s and ending at .5s
#     note = pretty_midi.Note(velocity=100, pitch=note_number, start=0, end=.5)
#     # Add it to our cello instrument
#     cello.notes.append(note)
# # Add the cello instrument to the PrettyMIDI object
# cello_c_chord.instruments.append(cello)
# # Write out the MIDI data
# cello_c_chord.write('output/cello-C-chord.mid')

###########################################################

# # save first sheet of score excel file as csv
# import pandas as pd
# csv_path = 'sync_organ_example/data_csv/MendelssohnI_score.csv'
# df = pd.read_csv(csv_path, usecols=['Written note ID', 'Written onset', 'Written offset', 'MIDI note number'])
# print(df.head())

# import pretty_midi
# # Create a PrettyMIDI object
# MendelssohnI = pretty_midi.PrettyMIDI()
# # Create an Instrument instance for a cello instrument
# organ_program = pretty_midi.instrument_name_to_program('Church Organ')
# organ = pretty_midi.Instrument(program=organ_program)
# # The next section iterates over note names, which would be converted to note number later. I
# # In KE's file, notes have all already been converted to 'MIDI note number'
# for note_name in ['C5', 'E5', 'G5']:
#     # Retrieve the MIDI note number for this note name
#     note_number = pretty_midi.note_name_to_number(note_name)
#     # Create a Note instance for this note, starting at 0s and ending at .5s
#     note = pretty_midi.Note(velocity=100, pitch=note_number, start=0, end=.5)
#     # Add it to our cello instrument
#     organ.notes.append(note)
# # Add the cello instrument to the PrettyMIDI object
# MendelssohnI.instruments.append(organ)
# # Write out the MIDI data
# MendelssohnI.write('output/MendelssohnI.mid')

###########################################################

import pandas as pd
import pretty_midi

# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"); keep them as text after reading.
import pandas as _pd_pseudo
_PSEUDO_ID_COLS = ['performer', 'player', 'performers', 'dropped_performer', 'leave_one_out_most_influential', 'largest_departure', 'largest_mismatch', 'strongest_negative', 'strongest_positive', 'source_name']
_pseudo_orig_read_csv = _pd_pseudo.read_csv
def _pseudo_read_csv(*args, **kwargs):
    d = _pseudo_orig_read_csv(*args, **kwargs)
    if isinstance(d, _pd_pseudo.DataFrame):
        for c in _PSEUDO_ID_COLS:
            if c in d.columns and _pd_pseudo.api.types.is_numeric_dtype(d[c]):
                d[c] = d[c].map(lambda v: None if _pd_pseudo.isna(v) else "%02d" % int(round(v)))
    return d
_pd_pseudo.read_csv = _pseudo_read_csv
# -----------------------------------------------------------------------------

# Load data
csv_path = 'sync_organ_example/data_csv/542b_score.csv'
df = pd.read_csv(csv_path)

# Identify rows where 'Written offset' is less than or equal to 'Written onset'
# problem_rows = df[df['Written offset'] <= df['Written onset']]
# if not problem_rows.empty:
#     print("Rows where note end time is less than or equal to start time:")
#     print(problem_rows)
#     print(f"Total problematic rows: {len(problem_rows)}")
# else:
#     print("No rows with end time <= start time found.")

#1) any NaN in the three key columns
#2) Written offset ≤ Written onset            (after converting to float)
# bad_rows = df[
#     df['MIDI note number'].isna() |
#     df['Written onset'].isna()    |
#     df['Written offset'].isna()   |
#     (df['Written offset'].astype(float) <= df['Written onset'].astype(float))
# ]

# print(f"{len(bad_rows)} problematic rows found")
# print(bad_rows[['Written note ID',
#                 'MIDI note number',
#                 'Written onset',
#                 'Written offset']].to_string(index=False))

# ##### where NaN is? 
# cols = ["MIDI note number", "Written onset", "Written offset"]

# # mask of rows with at least one NaN in those columns
# nan_mask = df[cols].isna().any(axis=1)

# # rows and columns that are NaN
# nan_rows = df.loc[nan_mask, cols]

# print(f"{nan_rows.shape[0]} rows contain NaN in the key columns:")
# print(nan_rows.to_string(index=True))    # index=True shows the original row number


# Set up MIDI
midi = pretty_midi.PrettyMIDI(initial_tempo=80)
organ_program = pretty_midi.instrument_name_to_program('Church Organ')
organ = pretty_midi.Instrument(program=organ_program)

# --------------------------------------------------
# find the earliest onset in bars
# --------------------------------------------------
first_bar = df["Written onset"].min()      # e.g. 4.0
# If your file is 1-based (first bar == 1) this will be 1.0

bar_to_sec = 3.0                           # 4 beats * 0.75 s

for _, row in df.iterrows():
    # skip rows with bad data if you wish
    pitch  = int(row["MIDI note number"])
    start  = (row["Written onset"]  - first_bar) * bar_to_sec
    end    = (row["Written offset"] - first_bar) * bar_to_sec
    if end <= start:
        continue                           # ignore zero/neg durations
    organ.notes.append(
        pretty_midi.Note(velocity=100, pitch=pitch, start=start, end=end)
    )
midi.instruments.append(organ)
midi.write('output/542b_score.mid')

