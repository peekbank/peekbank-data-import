# gazetriggered_2020

## 1. Reference

Egger, J., Rowland, C. F., & Bergmann, C. (2020). Improving the robustness of infant lexical processing speed measures. Behavior Research Methods, 52, 2188-2201. doi:10.3758/s13428-020-01385-5.

## 2. Abstract



## 3. Original study info


## 4. Importing decisions

- AOI bounding boxes are not reported in the paper. Derived from the full range (min/max) of xy gaze coordinates classified as target/distractor by the raw OnTarget/OnDistractor flags. These flags appear to only be active during a specific time window, so some gaze points within AOI bounds are classified as "other".
- Shifted target onsets for children 13 and 28: in `rawdata_Fixation.csv`, from trial 14 (child 13) and trial 5 (child 28) on, every trial has the target onset (`audio2_onset`) of the next trial. For example, child 13's trial 14 ends at 1673856, but its onset is 1682094, which is inside trial 15. With these onsets the target word comes after the trial is over, so these trials have no looking data after the target word.
  - We give each trial the onset that falls within its own samples. Trial 14 of child 13 and trial 5 of child 28 have no onset this way and are left out.
  - The shift is the only reason the lab excluded child 28 ("Not enough trials with reliable data"): with the shifted onsets they have no usable trials, with the correct ones 21 in each condition. We still mark child 28 as excluded, as in the paper. Child 13 is included in the paper, but with 8 usable trials instead of 23.

## 5. Importing ambiguity

