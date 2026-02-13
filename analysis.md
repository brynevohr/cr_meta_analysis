# Analysis Steps

Complete steps for analysis, using `R`, `SDM-PSI`, and `FSL`.

## Prepare Coordinates

1.  Create a folder in Dropbox: `Systematic Review/Results/[analysis]_yyyymmdd`

2.  Run `targets` pipeline in `R` to process raw coordinates

3.  Open `R04-GenerateBrainMaps.R` and run existing code, updating the folder name with the one generated in step 1

4.  Scripts will prep required `.txt` files in the required format for SDM software (each "study" must have the same t threshold and sample size). Files will save to Dropbox path

5.  Copy files to Arya (FileZilla or terminal)

## Conduct Meta-Analysis 

1.  Open `SdmPsiGui` in Arya (I downloaded it to my home directory)

2.  Click "Preprocessing", use defaults

    1.  Modality: fMRI

    2.  Correlation template: gray matter

    3.  Anisotropy: 1.00

    4.  Isotropic FWHM: 20

    5.  Mask: gray matter

    6.  Voxel size: 2

3.  Click "Mean", name analysis (using Pascale case), use defaults

    1.  \# of imputations: 50

    2.  Filter/Covariate/Covariate: none

    3.  Threads: depends on machine

4.  Click "FWE correction", select prior analysis, use defaults (takes the longest of any step)

    1.  \# of permutations: 1000

    2.  Threads: depends on machine

5.  Click "Threshold", select map (uncorrp or corrp_tfce), the p-value (0.005 for uncorrected, 0.05 for corrected), and extent threshold (10)

    1.  The second step will fail, that is fine

6.  Click "Extract" - should show all peaks in your model that met the specified threshold above

    1.  Run for all masks

    2.  Note: extract all peaks after FWE correction, since processing scripts pull corrected values presented in uncorrected extract files

7.  Click "Bias" - will show all extracted effect sizes from previous steps in your model

## Extract Coordinates

1.  Using `FSL`, enter cluster information in the command line

    1.  `cluster --in=<file> --thresh=<threshold> --mm` print significant clusters from a brain map file in MNI coordinates

        1.  `cluster --in=uncorrp_neg.nii.gz --thresh=.995 --mm > coord.csv`

    2.  `autoaq -i <file> -a "<atlas>" -t <threshold> -o <output file>` automate `atlasquery` to pull clusters and atlas for all coordinates and save to an output file

        1.  `autoaq -i uncorrp.nii.gz -a "Harvard-Oxford Cortical Structural Atlas" -t .995 -o output_pos_cortical.txt`

        2.  `autoaq -i uncorrp.nii.gz -a "Harvard-Oxford Subcortical Structural Atlas" -t .995 -o output_pos_subcortical.txt`

## Generate Visualizations

1.  Type `fsleyes` in bash shell

2.  Add files

    1.  Add standard brain: File \> Add standard (Ctrl + S). Select `MNI152_T1_1mm_brain.nii.gz` and click "Open"

    2.  Add image file(s): File \> Add from file (Ctrl + O). Select desired file and click "Open"

3.  Set display settings

    1.  Set min and max for fMRI results files if adding raw files

        1.  Value for `uncorrp`/`corrp` files is 1 - p, so min = 0.995 (uncorrected) or 0.95 (corrected) and max = 1

        2.  This step can be skipped if adding mask blobs/peaks

    2.  Set color. Default is greyscale, which will not show against standard brain

        1.  For image files with z-scores, typically Red-Yellow is used to show positive activation and Blue-Light Blue is used to show negative activation

    3.  Overlay display settings (setting symbol or CTRL + Alt + 4): can change overlay name and further details

    4.  View settings (wrench symbol or CTRL + Alt + 5)

        1.  Turn off location cursor, set background color as white, can show color bar for image files with z-scores, show location on X canvas

    5.  Optional: add annotations (from `annotations_[desc].txt` file if pre-specified or Settings \> View \> Annotations or CTRL + ALT + A)

4.  Take screenshot

    1.  Navigate to location of interest and click the photo icon to take a screenshot. If the location is not on the canvas, write down location (MNI coordinates) of screenshot in file name

    2.  Save in `images` subdirectory (create new if none previously added)

## Transfer Files

1.  In analysis directory on Arya, use FileZilla or the terminal to copy necessary files back to Dropbox:

    1.  Uncorrected image files: `uncorrp.nii.gz`, `uncorrp_neg.nii.gz`, `[analysis]_z_uncorrected_p_0.00500_10.htm`

    2.  Corrected image files (don't need `.nii.gz` files if nothing significant): `corrp_tfce.nii.gz`, `corrp_tfce_neg.nii.gz`, `[analysis]_z_tfceCorrected_p_0.05000_10.htm`

    3.  Coordinate info: `.csv` and `.txt` files generated from `FSL`

    4.  All contents from subfolders `extracts`, `images`, and `plots`

## Process Results

1.  Run `targets` pipeline in `R` to process `SDM-PSI` and `FSL` analysis outputs

2.  Open `R06-TablesFigures.R` and run existing code

3.  Scripts will generate remaining tables and figures for publication. Files will save to Dropbox path
