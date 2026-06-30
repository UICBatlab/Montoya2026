import numpy as np
import pandas as pd
import soundfile as sf
from pathlib import Path

rms = lambda x: np.sqrt(np.mean(x**2))

GAP_LIMIT  = 0.05          # seconds — only use this much of each adjacent gap as noise
WAV_DIR    = Path(r"Z:\Belize\Belize2023\pterpairs\processedwavs")
EXCEL_DIR  = Path(r"Z:\Belize\Belize2023\pterpairs\allcutexcel")

def compute_snrs(wav_path, excel_path):
    audio, sr = sf.read(wav_path)
    if audio.ndim > 1:
        audio = audio.mean(axis=1)

    df = pd.read_excel(excel_path)
    df.columns = df.columns.str.lower()

    gap_samples = int(GAP_LIMIT * sr)
    snrs = []
    for i, row in df.iterrows():
        signal = audio[int(row["start time"] * sr) : int(row["end time"] * sr)]

        # use up to GAP_LIMIT seconds immediately adjacent to this call
        noise_chunks = []
        if i > 0:
            gap_end   = int(row["start time"] * sr)
            gap_start = max(int(df.iloc[i-1]["end time"] * sr), gap_end - gap_samples)
            gap = audio[gap_start : gap_end]
            if len(gap) > 0:
                noise_chunks.append(gap)
        if i < len(df) - 1:
            gap_start = int(row["end time"] * sr)
            gap_end   = min(int(df.iloc[i+1]["start time"] * sr), gap_start + gap_samples)
            gap = audio[gap_start : gap_end]
            if len(gap) > 0:
                noise_chunks.append(gap)

        if noise_chunks and len(signal) > 0:
            noise = np.concatenate(noise_chunks)
            snrs.append(round(20 * np.log10(rms(signal) / rms(noise)), 2))
        else:
            snrs.append(np.nan)

    df["snr_db"] = snrs
    return df

# --- run on every wav in WAV_DIR ---
out_dir = EXCEL_DIR / "snr_results"
out_dir.mkdir(exist_ok=True)

for wav in sorted(WAV_DIR.glob("*.wav")):
    xl = EXCEL_DIR / wav.with_suffix(".xlsx").name
    if not xl.exists():
        print(f"skipping {wav.name} — no matching Excel")
        continue

    df = compute_snrs(wav, xl)
    out = out_dir / xl.name
    df.to_excel(out, index=False)
    print(f"{wav.name}: {len(df)} calls, SNR {df['snr_db'].min():.1f}–{df['snr_db'].max():.1f} dB  ->  {out}")
