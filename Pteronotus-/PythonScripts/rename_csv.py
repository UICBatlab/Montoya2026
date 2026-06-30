import pandas as pd
import os
import glob
import sys

folder = sys.argv[1]

print("Looking in:", folder)
print("Found:", glob.glob(os.path.join(folder, "*.csv")))

for filepath in glob.glob(os.path.join(folder, "*.csv")):
    df = pd.read_csv(filepath, nrows=1)
    new_name = df["WAV File"].iloc[0].split("/")[-1].replace(".wav", ".csv")
    os.rename(filepath, os.path.join(folder, new_name))
    print(f"Renamed: {os.path.basename(filepath)} → {new_name}")
