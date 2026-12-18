# Paths are relative to the organ_alignment folder. 'raw_midi/' stands for the
# per-player MIDI folders of the ORgAN dataset (participant numbers as in the dataset).
import os
import partitura as pt
import parangonar as pa


performance = pt.load_performance_midi("output/02_Q_MendelssohnIIredo_adjustedmidiinput.mid")  
score = pt.load_score_midi("output/MendelssohnII_score.mid")

matcher = pa.TheGlueNoteMatcher()  
print(score.note_array())
alignment = matcher(score.note_array(), performance.note_array())       

# ------------------------------------------------------------------
# directory where the three CSV files will be written
# ------------------------------------------------------------------
outdir = "output/02_Q_MendelssohnIIredo_alignment"
os.makedirs(outdir, exist_ok=True)

pa.match.save_parangonada_csv(
    alignment=alignment,
    performance_data=performance,
    score_data=score,
    outdir=outdir,
)

print(f"Parangonada CSVs written to {outdir}")
# score_na_100 = score.note_array()[:100]
# performance_na_100 = performance.note_array()[:100]
# alignment = matcher(score_na_100, performance_na_100)

# import matplotlib.pyplot as plt

# # Plot alignment, and restrict x-axis to max 100
# pa.plot_alignment(performance_na_100, score_na_100, alignment, save_file=False)
# plt.xlim(0, 100)
# plt.show()
#               score_data=score, out="output.match")

# optional visualisation
# pa.plot_alignment(performance.note_array(), score.note_array(), alignment, save_file=False)
# Export for Parangonada visualization  
