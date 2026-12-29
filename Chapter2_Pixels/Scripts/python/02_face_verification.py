# =============================================================================
# 02_face_verification.py
# -----------------------------------------------------------------------------
# Chapter 2, image pipeline, step 2 (Google Colab)
# Purpose : Check whether the MP appears in each post image by comparing the
#           post with the MP's reference photo (DeepFace.verify, ArcFace model,
#           RetinaFace detector, cosine distance).
#           The distance is used in R with group-specific thresholds
#           (Table 2.2); the DeepFace default decision (politician_verified)
#           is NOT used in the analysis.
# Input   : final_results_fixed.csv                    (one row per post image)
#           UK_image_counts_with_visible_minority.csv  (MP file; column image_url
#                                                       = reference photo file name)
#           image_ref/            (reference photos)
#           All_Images/<handle>/  (post images)
# Output  : final_results_with_verification.csv, with added columns
#           politician_verified, verification_distance, verify_error,
#           error_category, processed_timestamp, image_exists
# Original notebook: VERIFICATION.ipynb
#
# KNOWN BEHAVIOUR (documented 27.11.2026):
#   enforce_detection=True: if RetinaFace finds no face in the post image,
#   DeepFace raises an error and no distance is written (error_category =
#   no_face_post / no_face_unknown). Last run: 60,858 processed, 29,151
#   verified, 12,390 not verified, 19,317 errors.
#   Check the DeepFace version: in older versions verify() compares the
#   reference photo with only one face of a multi-face post.
#
# The script saves progress and resumes automatically if OUTPUT_PATH exists.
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

import deepface
print('DeepFace version:', deepface.__version__)   # record this for the methods section

DRIVE           = '/content/drive/MyDrive'
CSV_PATH        = f'{DRIVE}/final_results_fixed.csv'
UK_CSV_PATH     = f'{DRIVE}/UK_image_counts_with_visible_minority.csv'
IMAGE_REF_PATH  = f'{DRIVE}/image_ref'
ALL_IMAGES_PATH = f'{DRIVE}/All_Images'
OUTPUT_PATH     = f'{DRIVE}/final_results_with_verification.csv'

SAVE_EVERY = 10    # save progress every n images

# Settings used for the dissertation run
VERIFY_SETTINGS = dict(
    detector_backend='retinaface',
    model_name='ArcFace',
    enforce_detection=True,
)


# %% Helper functions ---------------------------------------------------------
def read_semicolon_csv(path):
    df = pd.read_csv(path, sep=';', quotechar='"', on_bad_lines='skip', low_memory=False)
    df = df.loc[:, ~df.columns.str.contains('^Unnamed')]
    df.columns = df.columns.str.strip().str.strip('"')
    return df


def get_reference_image_path(ref_filename):
    """Find the MP's reference photo, trying several extensions."""
    if pd.isna(ref_filename):
        return None
    ref_filename = str(ref_filename).strip()
    base = ref_filename.rsplit('.', 1)[0]
    exts = ['.jpg', '.jpeg', '.png', '.JPG', '.JPEG', '.PNG']
    candidates = ([os.path.join(IMAGE_REF_PATH, ref_filename)]
                  + [os.path.join(IMAGE_REF_PATH, base + e) for e in exts]
                  + [os.path.join(IMAGE_REF_PATH, ref_filename + e) for e in exts])
    return next((p for p in candidates if os.path.exists(p)), None)


def construct_image_path(username, downloaded_value):
    """Find the post image in All_Images/<username>/."""
    filename = str(downloaded_value).split('\\')[-1].split('/')[-1]
    base = filename.rsplit('.', 1)[0]
    for ext in ['.jpg', '.jpeg', '.png']:
        for path in [os.path.join(ALL_IMAGES_PATH, username, base + ext),
                     os.path.join(ALL_IMAGES_PATH, username, filename)]:
            if os.path.exists(path):
                return path
    return None


def verify_face(ref_image_path, post_image_path):
    """Return (verified, distance, error_message, error_category)."""
    try:
        result = DeepFace.verify(img1_path=ref_image_path,
                                 img2_path=post_image_path,
                                 **VERIFY_SETTINGS)
        return result['verified'], result['distance'], None, None
    except Exception as e:
        msg = str(e).lower()
        if 'face could not be detected' in msg or 'no face' in msg:
            if 'img1' in msg or 'reference' in msg:
                return None, None, 'ERROR: No face in reference image', 'no_face_reference'
            if 'img2' in msg or 'target' in msg:
                return None, None, 'ERROR: No face in post image', 'no_face_post'
            return None, None, 'ERROR: No face detected', 'no_face_unknown'
        if 'invalid' in msg and 'image' in msg:
            return None, None, 'ERROR: Invalid/corrupted image', 'invalid_image'
        if 'dimension' in msg or 'size' in msg:
            return None, None, 'ERROR: Image dimension issue', 'dimension_error'
        if 'memory' in msg or 'ram' in msg:
            return None, None, 'ERROR: Memory/resource issue', 'memory_error'
        if 'timeout' in msg:
            return None, None, 'ERROR: Processing timeout', 'timeout_error'
        return None, None, f'ERROR: {str(e)[:100]}', 'other_error'


def mark(df, idx, error, category):
    df.at[idx, 'verify_error'] = error
    df.at[idx, 'error_category'] = category
    df.at[idx, 'processed_timestamp'] = datetime.now().isoformat()


# %% Load data (resume if a progress file exists) -----------------------------
if os.path.exists(OUTPUT_PATH):
    print(f'Resuming from {OUTPUT_PATH}')
    df = read_semicolon_csv(OUTPUT_PATH)
else:
    df = read_semicolon_csv(CSV_PATH)
    uk_df = read_semicolon_csv(UK_CSV_PATH)
    df = df.merge(uk_df[['instagram_id_updated', 'image_url']],
                  left_on='User.Name', right_on='instagram_id_updated', how='left')

for col in ['politician_verified', 'verification_distance', 'verify_error',
            'error_category', 'processed_timestamp']:
    if col not in df.columns:
        df[col] = None
if 'image_exists' not in df.columns:
    df['image_exists'] = False

is_done = ~(df['politician_verified'].isna() & df['verify_error'].isna())
print(f'Rows: {len(df)} | already processed: {is_done.sum()} | remaining: {(~is_done).sum()}')


# %% Verify each remaining image ----------------------------------------------
start = time.time()
todo = df.index[~is_done].tolist()

for n, idx in enumerate(todo, 1):
    row = df.loc[idx]
    username = str(row['User.Name'])

    ref_path = get_reference_image_path(row.get('image_url'))
    if pd.isna(row.get('image_url')):
        mark(df, idx, 'No reference image in database', 'no_reference')
    elif ref_path is None:
        mark(df, idx, 'Reference image file not found on disk', 'file_not_found')
    else:
        post_path = construct_image_path(username, row['Downloaded'])
        if post_path is None:
            mark(df, idx, 'Post image file not found on disk', 'file_not_found')
        else:
            df.at[idx, 'image_exists'] = True
            verified, distance, error, category = verify_face(ref_path, post_path)
            df.at[idx, 'politician_verified'] = verified
            df.at[idx, 'verification_distance'] = distance
            mark(df, idx, error, category)

    if n % SAVE_EVERY == 0:
        df.to_csv(OUTPUT_PATH, index=False, sep=';')
    if n % 100 == 0:
        rate = n / (time.time() - start)
        print(f'  {n}/{len(todo)} | {rate:.1f} img/s')

df.to_csv(OUTPUT_PATH, index=False, sep=';')


# %% Summary ------------------------------------------------------------------
print(f"Verified (DeepFace default): {(df['politician_verified'] == True).sum()}")
print(f"Not verified:                {(df['politician_verified'] == False).sum()}")
print(f"Errors (no distance):        {df['verify_error'].notna().sum()}")
print(df['error_category'].value_counts(dropna=True))
