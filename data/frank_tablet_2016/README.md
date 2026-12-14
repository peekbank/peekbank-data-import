# frank_tablet_2016

## 1. Reference
Frank, M. C., Sugarman, E., Horowitz, A. C., Lewis, M. L., & Yurovsky, D. (2016). Using tablets to collect data from young children. Journal of Cognition and Development, 17(1), 1-17.

## 2. Abstract
Mobile, touch-screen devices are increasingly ubiquitous in children’s lives. The extensive use of such devices presents an exciting opportunity for data collection. We describe a simple method for creating cross-platform, interactive tablet experiments using open Web-based resources. We illustrate this method by collecting data from 1- to 4-year-old children in a word-recognition paradigm, using 3 different techniques: tablets, eye tracking, and an in-person storybook paradigm. Both accuracy and reaction-time data from the tablet compared favorably with the other methods. Tablets should be considered as a viable method for collecting low-cost, well-controlled developmental data.

## 3. Original study info
The data are from the eye-tracking portion of the study, collected using a SMI RED 120Hz system. 
Children first completed a simple two-point calibration and then saw each trial presented on a static slide, accompanied by audio (played over speakers). 
Children were seated in a car seat mounted in an adjustable-height barber chair.

Exclusion reasons included (a) insufficient exposure to English ("lang") and (b) parental interference ("interference").

The trials included (a) familiar-word trials (two familiar objects), (b) mutual exclusivity control trials (familiar target, novel distractor), and (c) mutual exclusivity inference trials (novel target, familiar distractor).

## 4. Importing decisions

### AOI region sets
The AOI coordinates are hard-coded, based on the original MATLAB analysis script:
https://github.com/langcog/tablet/blob/44edf4c4a96d73d88b5440eba9e1347ee0033881/eye_tracking/MATLAB/CONSTANTS_TAB_COMP.m#L34

The original values (in screen coordinates, top-left origin) were:
- Left AOI: `[0 533 300 700]`
- Right AOI: `[1067 1800 300 700]`

The y-values were flipped to match the Peekbank coordinate origin, and `r_x_max` was clamped from 1800 to 1600 (likely a typo in the Matlab script). The lower y-bound was also extended from 500 to 400 to capture legitimate the activity below the original boundary.


### Subjects
Contrary to the paper, we include all children in `et_demographics.csv` whose gaze file has test trials. 7 of them are not in the lab's analysis file `eye.tracking.csv`. The lab's MATLAB code blanks trials with less than 50% of samples on an AOI, which removed every trial of 2014_08_15_20, 2014_08_18_33, 2014_08_22_49, 2014_09_09_87, 2014_09_09_92 and 2014_10_25_115. Another minor bug gave 2014_08_05_16 no list number.

### Full phrase
The paper says "Can you find the [target]?", but the audio (https://github.com/langcog/tablet/tree/master/audio) says "Look at the [target]", followed by an attention getter that doesn't name the target. We follow the audio.

## 5. Importing ambiguity
The paper doesn't mention the lab's 50% trial rule, so we don't mark those trials as excluded. The 6 children it removed are only excluded where the demographics say so (2014_09_09_92 and 2014_10_25_115, "lang").

