import pickle
import pandas as pd
import glob
import numpy as np
import os

# Get list of .xlsx files in the current directory
file_list = glob.glob("labelled_files/*.xlsx")

for filename in file_list:
    # Read Excel file
    mydata = pd.read_excel(filename, header=None)

    # Select onset and offset columns
    df = mydata.iloc[1:, [3, 4]].copy()
    df.columns = ["onset", "offset"]

    # Convert to numeric and drop rows where either onset or offset is NaN
    df = df.apply(pd.to_numeric, errors="coerce").dropna()

    # Convert to lists
    onsets = df["onset"].astype(float).tolist()
    offsets = df["offset"].astype(float).tolist()

    # Create a pickle filename safely
    pickle_filename = os.path.splitext(filename)[0] + ".wav.pickle"

    # Save data into a pickle file
    with open(pickle_filename, "wb") as pfile:
        pickle.dump({"onsets": onsets, "offsets": offsets, "labels": []}, pfile)

    print(f"Saved: {pickle_filename}")
