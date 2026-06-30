#code to split a mega file of social calls split on duration

import pandas as pd
from pathlib import Path

input_path = Path("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\labelled_files\\durationsocialcall\\socialcallspter.csv")
output_dir = Path("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\labelled_files\\durationsocialcall\\cut")

output_dir.mkdir(parents=True, exist_ok=True)

df = pd.read_csv(input_path, header=0)

filename_col = "source_file"

df[filename_col] = df[filename_col].astype(str).str.strip()
df[filename_col] = df[filename_col].replace({'': None, 'nan': None, 'NaN': None})
df = df.dropna(subset=[filename_col])

groups = df.groupby(filename_col, sort=False)
saved = []
for file_label, group in groups:
    base_name = Path(str(file_label).strip().replace("\\", "/")).stem
    for ch in r':*?"<>|':
        base_name = base_name.replace(ch, "_")

    unnamed_cols = [c for c in group.columns if str(c).startswith('Unnamed')]
    group_out = group.drop(columns=[filename_col] + unnamed_cols)

    out_path = output_dir / f"{base_name}.xlsx"
    group_out.to_excel(out_path, index=False)
    saved.append(out_path)
    print(f"Saved: {out_path}  ({len(group_out)} rows)")

print(f"\nDone — {len(saved)} file(s) written to: {output_dir}")