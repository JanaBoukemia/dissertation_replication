# =============================================================================
# 04_face_detection_retinaface.py
# -----------------------------------------------------------------------------
# Chapter 2, image pipeline, step 4 (Google Colab)
# Purpose : Detect all faces in each image with RetinaFace (via DeepFace) and
#           save their bounding boxes. No gender classification here.
# Input   : MODE = 'full'       -> final_results_with_gender_analysis.csv (script 03)
#           MODE = 'validation' -> CV_with_paths.csv (1,000 validation images)
# Output  : step1_bboxes_full.csv / step1_bboxes_validation.csv
#           new columns: face_boxes (JSON list of {x, y, w, h}), detection_error
# Original notebook: STEP1_detection.ipynb
# Last run (full) : 63,387 rows, 63,344 with boxes, 43 errors, 18 images not found
#
# KNOWN ISSUE (found 27.11.2026, to be checked):
#   enforce_detection=False makes DeepFace return the WHOLE IMAGE as one
#   "face" when no face is found (e.g. box {"x": 0, "y": 0, "w": 1079,
#   "h": 1079}). These pseudo-faces are then classified by FairFace in
#   script 05. They must be identified and removed in R.
#
# Run script 05 afterwards in a FRESH Colab session.
# The script resumes automatically if OUTPUT_PATH exists.
# =============================================================================

# %% Setup --------------------------------------------------------------------
# !pip install deepface retina-face -q
import json
import os
import time
import warnings

import pandas as pd
from deepface import DeepFace
from google.colab import drive

warnings.filterwarnings('ignore')
drive.mount('/content/drive')

MODE = 'full'    # 'full' or 'validation'

DRIVE           = '/content/drive/MyDrive'
ALL_IMAGES_PATH = f'{DRIVE}/All_Images'

if MODE == 'validation':
    INPUT_CSV   = f'{DRIVE}/CV_with_paths.csv'
    OUTPUT_PATH = f'{DRIVE}/step1_bboxes_validation.csv'
    SAVE_EVERY  = 50
else:
    INPUT_CSV   = f'{DRIVE}/final_results_with_gender_analysis.csv'
    OUTPUT_PATH = f'{DRIVE}/step1_bboxes_full.csv'
    SAVE_EVERY  = 500


# %% Helper functions ---------------------------------------------------------
def construct_image_path(username, downloaded_value):
    filename = str(downloaded_value).split('\\')[-1].split('/')[-1]
    base = filename.rsplit('.', 1)[0]
    for ext in ['.jpg', '.jpeg', '.png']:
        for path in [os.path.join(ALL_IMAGES_PATH, str(username), base + ext),
                     os.path.join(ALL_IMAGES_PATH, str(username), filename)]:
            if os.path.exists(path):
                return path
    return None


def detect_faces(image_path):
    """Return (face_boxes as JSON string, error message)."""
    try:
        results = DeepFace.analyze(img_path=image_path, actions=['gender'],
                                   detector_backend='retinaface',
                                   enforce_detection=False, silent=True)
        if not isinstance(results, list):
            results = [results]
        boxes = []
        for face in results:
            r = face.get('region', {})
            if r.get('w', 0) > 0 and r.get('h', 0) > 0:
                boxes.append({'x': int(r.get('x', 0)), 'y': int(r.get('y', 0)),
                              'w': int(r['w']), 'h': int(r['h'])})
        return json.dumps(boxes), None
    except Exception as e:
        return None, str(e)[:150]


# %% Load data (resume if a progress file exists) -----------------------------
source = OUTPUT_PATH if os.path.exists(OUTPUT_PATH) else INPUT_CSV
df = pd.read_csv(source, sep=';', quotechar='"', on_bad_lines='skip', low_memory=False)
df = df.loc[:, ~df.columns.str.contains('^Unnamed')]
df.columns = df.columns.str.strip()

if 'face_boxes' not in df.columns:
    df['face_boxes'] = None
    df['detection_error'] = None

todo = df.index[df['face_boxes'].isna()].tolist()
print(f'{MODE.upper()} | rows: {len(df)} | to process: {len(todo)}')


# %% Detect -------------------------------------------------------------------
start = time.time()
for n, idx in enumerate(todo, 1):
    row = df.loc[idx]
    path = construct_image_path(row['User.Name'], row['Downloaded'])
    if path is None:
        df.at[idx, 'detection_error'] = 'image_not_found'
    else:
        boxes, error = detect_faces(path)
        df.at[idx, 'face_boxes'] = boxes
        df.at[idx, 'detection_error'] = error

    if n % SAVE_EVERY == 0:
        df.to_csv(OUTPUT_PATH, index=False, sep=';')
    if n % 100 == 0:
        print(f'  {n}/{len(todo)} | {n / (time.time() - start):.1f} img/s')

df.to_csv(OUTPUT_PATH, index=False, sep=';')


# %% Check --------------------------------------------------------------------
print(f"Rows with face boxes: {df['face_boxes'].notna().sum()}")
print(f"Detection errors:     {df['detection_error'].notna().sum()}")
print(f"Image not found:      {(df['detection_error'] == 'image_not_found').sum()}")
