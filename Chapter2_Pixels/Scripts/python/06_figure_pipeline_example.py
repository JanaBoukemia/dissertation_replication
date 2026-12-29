# =============================================================================
# 06_figure_pipeline_example.py
# -----------------------------------------------------------------------------
# Chapter 2, illustration only (Google Colab) - NOT part of the data pipeline
# Purpose : Show the verification step on one example image: detect all faces
#           with RetinaFace, verify each face crop against the MP's reference
#           photo (ArcFace), and draw a green box around the matched face.
# Input   : one post image and one reference photo, uploaded interactively
# Output  : step2_verification.png (downloaded)
# Original notebooks: Untitled0.ipynb (this version);
#                     pipeline_visualization.ipynb (file is truncated, cannot be opened)
# Example run: 5 faces, distances 1.004 / 0.707 / 0.860 / 1.085 / 0.378,
#              face 5 matched.
#
# NOTE: this example verifies each face CROP separately. The data pipeline
# (script 02) instead compares the whole post image with the reference photo.
# If this figure is shown in the chapter, the caption should not imply that
# the pipeline worked face by face.
# =============================================================================

# %% Setup --------------------------------------------------------------------
# !pip install -q deepface retina-face tf-keras
import cv2
from PIL import Image, ImageDraw
from google.colab import files
from retinaface import RetinaFace
from deepface import DeepFace

print('Upload the post image:')
IMAGE_PATH = list(files.upload().keys())[0]
print('Upload the MP reference photo:')
REF_PATH = list(files.upload().keys())[0]


# %% Detect faces and verify each one -----------------------------------------
img_rgb = cv2.cvtColor(cv2.imread(IMAGE_PATH), cv2.COLOR_BGR2RGB)
detections = RetinaFace.detect_faces(IMAGE_PATH)
print(f'{len(detections)} faces detected')

PAD = 20
matched = None
for i, face in enumerate(detections.values()):
    x1, y1, x2, y2 = face['facial_area']
    crop = img_rgb[max(0, y1 - PAD):min(img_rgb.shape[0], y2 + PAD),
                   max(0, x1 - PAD):min(img_rgb.shape[1], x2 + PAD)]
    crop_path = f'/tmp/crop_{i}.jpg'
    Image.fromarray(crop).save(crop_path)

    result = DeepFace.verify(img1_path=crop_path, img2_path=REF_PATH,
                             model_name='ArcFace', enforce_detection=False, silent=True)
    print(f"Face {i + 1}: distance = {result['distance']:.3f}, verified = {result['verified']}")
    if result['verified'] and matched is None:
        matched = i


# %% Draw a green box around the matched face ---------------------------------
out = Image.fromarray(img_rgb.copy())
draw = ImageDraw.Draw(out)
if matched is not None:
    x1, y1, x2, y2 = list(detections.values())[matched]['facial_area']
    for t in range(3):
        draw.rectangle([x1 - t, y1 - t, x2 + t, y2 + t], outline=(0, 220, 0))

out.save('/content/step2_verification.png')
files.download('/content/step2_verification.png')
