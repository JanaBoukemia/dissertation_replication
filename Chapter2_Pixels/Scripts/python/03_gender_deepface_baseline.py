# =============================================================================
# 03_gender_deepface_baseline.py
# -----------------------------------------------------------------------------
# Chapter 2, image pipeline, step 3 (Google Colab) - SUPERSEDED BASELINE
# Purpose : First gender classification with DeepFace's default classifier
#           (RetinaFace detector). Replaced by FairFace (scripts 04-05) because
#           of the bias reported in Appendix A.1-A.2. Kept because:
#             - its output file is the input of script 04, and
#             - its counts (num_female_faces, num_male_faces,
#               num_total_faces_gender) are the DeepFace values in Table A.1.
# Input   : final_results_with_verification.csv   (output of script 02)
#           All_Images/<handle>/
# Output  : final_results_with_gender_analysis.csv
# Original notebook: ANALYSIS.ipynb
#
# NOTE: only images WITHOUT a verification error are classified here
# (error_category empty). Script 04 nevertheless runs detection on all rows.
# The script resumes automatically if OUTPUT_PATH exists.
# =============================================================================

# %% Setup --------------------------------------------------------------------
# !pip install deepface
import os
import time
import warnings
from datetime import datetime

import pandas as pd
from deepface import DeepFace
from google.colab import drive

warnings.filterwarnings('ignore')
drive.mount('/content/drive')

DRIVE           = '/content/drive/MyDrive'
INPUT_PATH      = f'{DRIVE}/final_results_with_verification.csv'
ALL_IMAGES_PATH = f'{DRIVE}/All_Images'
OUTPUT_PATH     = f'{DRIVE}/final_results_with_gender_analysis.csv'

SAVE_EVERY = 10


# %% Helper functions ---------------------------------------------------------
def read_semicolon_csv(path):
    df = pd.read_csv(path, sep=';', quotechar='"', on_bad_lines='skip', low_memory=False)
    df = df.loc[:, ~df.columns.str.contains('^Unnamed')]
    df.columns = df.columns.str.strip().str.strip('"')
    return df


def construct_image_path(username, downloaded_value):
    filename = str(downloaded_value).split('\\')[-1].split('/')[-1]
    base = filename.rsplit('.', 1)[0]
    for ext in ['.jpg', '.jpeg', '.png']:
        for path in [os.path.join(ALL_IMAGES_PATH, username, base + ext),
                     os.path.join(ALL_IMAGES_PATH, username, filename)]:
            if os.path.exists(path):
                return path
    return None


def analyze_faces_gender(image_path):
    """Return (n_male, n_female, n_total, error_message, error_category)."""
    try:
        results = DeepFace.analyze(img_path=image_path, actions=['gender'],
                                   detector_backend='retinaface',
                                   enforce_detection=False, silent=True)
        if not isinstance(results, list):
            results = [results]
        genders = [r.get('dominant_gender', '').lower() for r in results]
        n_male, n_female = genders.count('man'), genders.count('woman')
        return n_male, n_female, n_male + n_female, None, None
    except Exception as e:
        msg = str(e).lower()
        if 'face could not be detected' in msg or 'no face' in msg:
            return 0, 0, 0, 'No faces detected', 'no_faces'
        if 'invalid' in msg and 'image' in msg:
            return None, None, None, 'Invalid/corrupted image', 'invalid_image'
        if 'dimension' in msg or 'size' in msg:
            return None, None, None, 'Image dimension issue', 'dimension_error'
        if 'memory' in msg or 'ram' in msg:
            return None, None, None, 'Memory/resource issue', 'memory_error'
        return None, None, None, f'ERROR: {str(e)[:100]}', 'other_error'


# %% Load data ----------------------------------------------------------------
df = read_semicolon_csv(OUTPUT_PATH if os.path.exists(OUTPUT_PATH) else INPUT_PATH)

for col in ['num_male_faces', 'num_female_faces', 'num_total_faces_gender',
            'gender_analysis_error', 'gender_error_category', 'gender_processed_timestamp']:
    if col not in df.columns:
        df[col] = None

no_verify_error = df['error_category'].isna() | (df['error_category'] == '')
todo = df.index[no_verify_error & df['num_total_faces_gender'].isna()].tolist()
print(f'Rows: {len(df)} | to classify: {len(todo)}')


# %% Classify -----------------------------------------------------------------
start = time.time()
for n, idx in enumerate(todo, 1):
    row = df.loc[idx]
    path = construct_image_path(str(row['User.Name']), row['Downloaded'])
    if path is None:
        df.at[idx, 'gender_analysis_error'] = 'Image file not found'
        df.at[idx, 'gender_error_category'] = 'file_not_found'
    else:
        m, f, t, err, cat = analyze_faces_gender(path)
        df.at[idx, 'num_male_faces'] = m
        df.at[idx, 'num_female_faces'] = f
        df.at[idx, 'num_total_faces_gender'] = t
        df.at[idx, 'gender_analysis_error'] = err
        df.at[idx, 'gender_error_category'] = cat
    df.at[idx, 'gender_processed_timestamp'] = datetime.now().isoformat()

    if n % SAVE_EVERY == 0:
        df.to_csv(OUTPUT_PATH, index=False, sep=';')
    if n % 100 == 0:
        print(f'  {n}/{len(todo)} | {n / (time.time() - start):.1f} img/s')

df.to_csv(OUTPUT_PATH, index=False, sep=';')
print(f'Saved: {OUTPUT_PATH}')
