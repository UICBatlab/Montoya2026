import pandas as pd
import os
import glob
import sys

folder = sys.argv[1]

for filepath in glob.glob(os.path.join(folder, "*.[Cc][Ss][Vv]")):
    try:
        with open(filepath, 'r') as f:
            df = pd.read_csv(f, nrows=1)
        new_name = df["WAV File"].iloc[0].split("/")[-1].replace(".wav", ".csv")
        os.rename(filepath, os.path.join(folder, new_name))
        print(f"Renamed: {os.path.basename(filepath)} → {new_name}")
    except PermissionError:
        print(f"Skipped (locked by Box): {os.path.basename(filepath)}")
    except Exception as e:
        print(f"Error on {os.path.basename(filepath)}: {e}")