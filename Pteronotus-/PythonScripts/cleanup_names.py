import os
import re
import glob
import sys

folder = sys.argv[1]

for filepath in glob.glob(os.path.join(folder, "*.[Cc][Ss][Vv]")):
    name = os.path.splitext(os.path.basename(filepath))[0]
    match = re.match(r'(\w+_\d{8}_\d{6})', name)
    if match and match.group(1) != name:
        new_name = match.group(1) + ".csv"
        os.rename(filepath, os.path.join(folder, new_name))
        print(f"Cleaned: {os.path.basename(filepath)} → {new_name}")
