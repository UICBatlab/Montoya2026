import pickle
import sys
import os
import argparse

def verify_pickle_file(file_path):
    try:
        with open(file_path, 'rb') as f:
            data = pickle.load(f)

        if not isinstance(data, dict):
            raise ValueError("Pickle file does not contain a dictionary.")

        required_keys = {"onsets", "offsets", "labels"}
        if set(data.keys()) != required_keys:
            raise ValueError(f"Dictionary must contain only the keys: {required_keys}, but found: {set(data.keys())}")

        onsets, offsets, labels = data["onsets"], data["offsets"], data["labels"]

        if not isinstance(onsets, list) or not all(isinstance(x, float) for x in onsets):
            raise ValueError("The 'onsets' list must contain only floats.")
        if not isinstance(offsets, list) or not all(isinstance(x, float) for x in offsets):
            raise ValueError("The 'offsets' list must contain only floats.")
        if not isinstance(labels, list) or not all(isinstance(x, str) for x in labels):
            raise ValueError("The 'labels' list must contain only strings.")

        if len(onsets) != len(offsets):
            raise ValueError("The 'onsets' and 'offsets' lists must have the same length.")
        if len(labels) > len(onsets):
            raise ValueError("The 'labels' list must not have more elements than 'onsets' and 'offsets'.")

        for i, (onset, offset) in enumerate(zip(onsets, offsets)):
            if onset >= offset:
                raise ValueError(f"Onset at index {i} ({onset}) must be smaller than offset ({offset}).")

        print(f"✔ {file_path} passed verification.")
    except Exception as e:
        print(f"❌ {file_path} failed verification: {e}")

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Verify the structure and content of multiple pickle files in a directory.")
    parser.add_argument("directory", help="Path to the directory containing pickle files")
    args = parser.parse_args()

    if not os.path.isdir(args.directory):
        print(f"Error: {args.directory} is not a valid directory.")
        sys.exit(1)

    # Support both `.pkl` and `.wav.pickle` extensions
    pickle_files = [os.path.join(args.directory, f) for f in os.listdir(args.directory) if f.endswith((".pkl", ".wav.pickle"))]

    if not pickle_files:
        print("No pickle files found in the specified directory.")
        sys.exit(1)

    for file in pickle_files:
        verify_pickle_file(file)
