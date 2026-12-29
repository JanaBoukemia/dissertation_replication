# =============================================================================
# 01_check_image_counts.py
# -----------------------------------------------------------------------------
# Chapter 2, image pipeline, step 1 (Google Colab)
# Purpose : Count, for every MP, the posts in the results CSV and the image
#           files in the MP's folder, and check that the two match.
# Input   : final_results_fixed.csv          (one row per post image)
#           UK_updated_with_image_counts.csv (one row per MP)
#           All_Images/<instagram handle>/   (downloaded images)
# Output  : UK_updated_with_image_counts.csv, with added columns
#           csv_rows, folder_files, counts_match, difference, folder_exists
#           (csv_rows and folder_files are used in Table 2.4 and Figures 2.3-2.4)
# Original notebook: Diagnosis_Script.ipynb
# Last run result : 658 MPs, 378 folders, 2 mismatches
#                   (dominic.raab.mp: 36 rows / 22 files; sarah_atherton_: 508 / 504)
# =============================================================================

# %% Setup --------------------------------------------------------------------
import os
import pandas as pd
from google.colab import drive

drive.mount('/content/drive')

DRIVE           = '/content/drive/MyDrive'
CSV_PATH        = f'{DRIVE}/final_results_fixed.csv'
UK_CSV_PATH     = f'{DRIVE}/UK_updated_with_image_counts.csv'
ALL_IMAGES_PATH = f'{DRIVE}/All_Images'
OUTPUT_PATH     = f'{DRIVE}/UK_updated_with_image_counts.csv'   # overwrites the input


def read_semicolon_csv(path):
    """Read a ;-separated CSV and clean column names."""
    df = pd.read_csv(path, sep=';', quotechar='"', on_bad_lines='skip', low_memory=False)
    df = df.loc[:, ~df.columns.str.contains('^Unnamed')]
    df.columns = df.columns.str.replace('"', '').str.strip()
    return df


# %% Load data ----------------------------------------------------------------
df    = read_semicolon_csv(CSV_PATH)
uk_df = read_semicolon_csv(UK_CSV_PATH)
print(f'Results CSV: {len(df)} rows | UK CSV: {len(uk_df)} MPs')

csv_counts = df['User.Name'].value_counts().to_dict()


# %% Compare CSV rows with image files per MP ---------------------------------
def count_for_mp(handle):
    """Return csv_rows, folder_files, counts_match, difference, folder_exists."""
    if pd.isna(handle):
        return 0, 0, False, 0, False

    handle = str(handle)
    csv_rows = csv_counts.get(handle, 0)
    folder_path = os.path.join(ALL_IMAGES_PATH, handle)

    if os.path.exists(folder_path):
        files = [f for f in os.listdir(folder_path)
                 if f.lower().endswith(('.jpg', '.jpeg', '.png'))]
        n_files = len(files)
        return csv_rows, n_files, csv_rows == n_files, csv_rows - n_files, True

    # No folder: a match only if the CSV has no rows either
    return csv_rows, 0, csv_rows == 0, csv_rows, False


cols = ['csv_rows', 'folder_files', 'counts_match', 'difference', 'folder_exists']
uk_df[cols] = uk_df['instagram_id_updated'].apply(lambda h: pd.Series(count_for_mp(h)))

uk_df.to_csv(OUTPUT_PATH, index=False, sep=';')
print(f'Saved: {OUTPUT_PATH}')


# %% Summary ------------------------------------------------------------------
print(f"MPs with a folder:       {uk_df['folder_exists'].sum()}")
print(f"Counts match:            {uk_df['counts_match'].sum()}")
print(f"Counts do not match:     {(~uk_df['counts_match']).sum()}")
print(uk_df.loc[~uk_df['counts_match'],
                ['instagram_id_updated', 'csv_rows', 'folder_files', 'difference']]
      .to_string(index=False))
# Note: MPs without a handle are counted as "do not match" here (as in the
# original notebook); they are not part of the visual sample.
