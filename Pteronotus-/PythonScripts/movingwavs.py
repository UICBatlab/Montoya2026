import shutil
from pathlib import Path

excel_dir = Path("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\labelled_files\\durationsocialcall\\cut\\excel")  # folder with your split excels
wav_source_dir = Path("Z:\\Belize\\Belize2023\\pterpairs\\wav")                       # top level folder to search for wavs
wav_output_dir = Path("Z:\\Belize\\Belize2023\\pterpairs\\processedwavs") # where to copy wavs

wav_output_dir.mkdir(parents=True, exist_ok=True)

# Get all excel names (without extension)
excel_names = {f.stem for f in excel_dir.glob("*.xlsx")}
print(f"Found {len(excel_names)} excel files to match.")

# Index all wavs
print("Indexing wav files, this may take a moment...")
wav_index = {f.stem: f for f in wav_source_dir.rglob("*.wav")}
print(f"Found {len(wav_index)} wav files.")

# Copy matches
matched = 0
for name in excel_names:
    if name in wav_index:
        shutil.copy2(wav_index[name], wav_output_dir / wav_index[name].name)
        print(f"Copied: {wav_index[name].name}")
        matched += 1
    else:
        print(f"WARNING: no wav found for {name}")

print(f"\nDone — {matched}/{len(excel_names)} wav files copied to: {wav_output_dir}")