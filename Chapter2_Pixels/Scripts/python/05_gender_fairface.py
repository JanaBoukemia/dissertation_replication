# =============================================================================
# 05_gender_fairface.py
# -----------------------------------------------------------------------------
# Chapter 2, image pipeline, step 5 (Google Colab, GPU recommended)
# Purpose : Classify the gender of every face found in script 04 with FairFace
#           (ResNet-34, Karkkainen & Joo 2021). Each bounding box is cropped
#           and classified as man or woman.
# Input   : MODE = 'full'       -> step1_bboxes_full.csv
#           MODE = 'validation' -> step1_bboxes_validation.csv
#           FairFace weights res34_fair_align_multi_7_20190809.pt (downloaded below)
# Output  : step2_final_full.csv / step2_final_validation.csv
#           new columns: rf_female, rf_male, rf_total, rf_error
#           (rf_* = RetinaFace + FairFace counts used in all Chapter 2 analyses;
#            in the validation file they are renamed hybrid_* in R)
# Original notebook: STEP2_classification.ipynb
#
# Run in a FRESH Colab session after script 04 (numpy version conflict).
# The script resumes automatically if OUTPUT_PATH exists.
# =============================================================================

# %% Setup --------------------------------------------------------------------
# !pip install numpy==1.26.4 gdown -q
import json
import os
import time
import warnings

import cv2
import gdown
import numpy as np
import pandas as pd
import torch
import torch.nn as nn
from PIL import Image
from torchvision import models, transforms
from google.colab import drive

warnings.filterwarnings('ignore')
drive.mount('/content/drive')

MODE = 'full'    # 'full' or 'validation'

DRIVE           = '/content/drive/MyDrive'
ALL_IMAGES_PATH = f'{DRIVE}/All_Images'
MODEL_PATH      = '/content/FairFace/res34_fair_align_multi_7_20190809.pt'

if MODE == 'validation':
    INPUT_CSV   = f'{DRIVE}/step1_bboxes_validation.csv'
    OUTPUT_PATH = f'{DRIVE}/step2_final_validation.csv'
    SAVE_EVERY  = 50
else:
    INPUT_CSV   = f'{DRIVE}/step1_bboxes_full.csv'
    OUTPUT_PATH = f'{DRIVE}/step2_final_full.csv'
    SAVE_EVERY  = 500

device = 'cuda' if torch.cuda.is_available() else 'cpu'
print(f'Device: {device}')


# %% Load FairFace ------------------------------------------------------------
os.makedirs('/content/FairFace', exist_ok=True)
if not os.path.exists(MODEL_PATH):
    gdown.download('https://drive.google.com/uc?id=11y0Wi3YQf21a_VcspUV4FwqzhMcfaVAB',
                   MODEL_PATH, quiet=False)

fairface = models.resnet34(pretrained=False)
fairface.fc = nn.Linear(fairface.fc.in_features, 18)
fairface.load_state_dict(torch.load(MODEL_PATH, map_location='cpu'))
fairface.eval().to(device)

transform = transforms.Compose([
    transforms.Resize((224, 224)),
    transforms.ToTensor(),
    transforms.Normalize(mean=[0.485, 0.456, 0.406], std=[0.229, 0.224, 0.225]),
])


# %% Helper functions ---------------------------------------------------------
def predict_gender(face_crop_bgr):
    """FairFace gender: output indices 7 = male, 8 = female."""
    face = Image.fromarray(cv2.cvtColor(face_crop_bgr, cv2.COLOR_BGR2RGB)).convert('RGB')
    tensor = transform(face).unsqueeze(0).to(device)
    with torch.no_grad():
        scores = fairface(tensor).cpu().numpy().squeeze()[7:9]
    probs = np.exp(scores) / np.sum(np.exp(scores))
    return 'man' if probs[0] > probs[1] else 'woman'


def classify_faces(image_path, boxes_json):
    """Return (n_male, n_female, n_total, error)."""
    try:
        boxes = json.loads(boxes_json)
        if len(boxes) == 0:
            return 0, 0, 0, None
        img = cv2.imread(image_path)
        if img is None:
            return None, None, None, 'cannot_read_image'
        img_h, img_w = img.shape[:2]
        n_male = n_female = 0
        for b in boxes:
            try:
                x1, y1 = max(0, int(b['x'])), max(0, int(b['y']))
                x2, y2 = min(img_w, int(b['x'] + b['w'])), min(img_h, int(b['y'] + b['h']))
                if x2 <= x1 or y2 <= y1:
                    continue
                crop = img[y1:y2, x1:x2]
                if crop.size == 0:
                    continue
                if predict_gender(crop) == 'man':
                    n_male += 1
                else:
                    n_female += 1
            except Exception:
                continue
        return n_male, n_female, n_male + n_female, None
    except Exception as e:
        return None, None, None, str(e)[:150]


def construct_image_path(username, downloaded_value):
    filename = str(downloaded_value).split('\\')[-1].split('/')[-1]
    base = filename.rsplit('.', 1)[0]
    for ext in ['.jpg', '.jpeg', '.png']:
        for path in [os.path.join(ALL_IMAGES_PATH, str(username), base + ext),
                     os.path.join(ALL_IMAGES_PATH, str(username), filename)]:
            if os.path.exists(path):
                return path
    return None


# %% Load data (resume if a progress file exists) -----------------------------
source = OUTPUT_PATH if os.path.exists(OUTPUT_PATH) else INPUT_CSV
df = pd.read_csv(source, sep=';', quotechar='"', on_bad_lines='skip', low_memory=False)
df = df.loc[:, ~df.columns.str.contains('^Unnamed')]
df.columns = df.columns.str.strip()

for col in ['rf_female', 'rf_male', 'rf_total', 'rf_error']:
    if col not in df.columns:
        df[col] = None

todo = df.index[df['rf_female'].isna()].tolist()
print(f'{MODE.upper()} | rows: {len(df)} | to classify: {len(todo)}')


# %% Classify -----------------------------------------------------------------
start = time.time()
for n, idx in enumerate(todo, 1):
    row = df.loc[idx]
    boxes = df.at[idx, 'face_boxes']
    if pd.isna(boxes):
        df.at[idx, 'rf_error'] = 'no_boxes'
    else:
        path = construct_image_path(row['User.Name'], row['Downloaded'])
        if path is None:
            df.at[idx, 'rf_error'] = 'image_not_found'
        else:
            m, f, t, err = classify_faces(path, boxes)
            df.at[idx, 'rf_male'], df.at[idx, 'rf_female'] = m, f
            df.at[idx, 'rf_total'], df.at[idx, 'rf_error'] = t, err

    if n % SAVE_EVERY == 0:
        df.to_csv(OUTPUT_PATH, index=False, sep=';')
    if n % 100 == 0:
        print(f'  {n}/{len(todo)} | {n / (time.time() - start):.1f} img/s')

df.to_csv(OUTPUT_PATH, index=False, sep=';')
print(f'Saved: {OUTPUT_PATH}')
# Validation metrics (Tables 2.3, A.1, A.2) are computed in R (01_validation.R,
# 05_appendix.R), not here.
