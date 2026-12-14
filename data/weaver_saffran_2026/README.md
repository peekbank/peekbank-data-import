# weaver_saffran_2026

## 1. Reference

Weaver, H., & Saffran, J. R. (2026). Interrogating Early Word Knowledge: Factors That Influence the Alignment Between Caregiver-Report and Experimental Measures. Developmental Science, 29(1), e70088. https://doi.org/10.1111/desc.70088

## 2. Abstract

Questions about early word knowledge pervade the literature on both typical and atypical language trajectories. To determine which words an infant knows, researchers have relied on two types of measures—caregiver-report and eye-gaze behavior. When these measures are compared, however, their results frequently fail to converge, making it difficult to ascertain whether a given infant knows a given set of words. What are the reasons for these misalignments in gold-standard tasks that are designed to investigate the same underlying construct, and can convergent validity be improved? The current study was designed to investigate multiple methodological features of caregiver-report and looking-while-listening (LWL) tasks hypothesized to contribute to their alignment. American English-learning infants (18–20 months; N = 52) completed an LWL task assessing their understanding of eight early-acquired words. Caregivers reported their child's knowledge of the same eight words, as well as their confidence in their responses and the amount of time they spend with their child. Overall, caregivers’ reports of word knowledge did not predict infants’ eye-gaze behavior. However, the measures were more likely to be aligned when caregivers reported higher confidence in their responses. Caregivers’ reports about both the target and the distractor word on each trial were related to infants’ eye-gaze behavior, suggesting that LWL tasks capture knowledge about the labels of both objects tested, not just the label of the target object. The results suggest several critical methodological modifications that could be implemented to improve the measurement validity of both caregiver-report and eye-gaze measures of word comprehension.

## 3. Original study info

Participants: 52 infants, 18–20 months (M = 18.81), 28 female

Methods:
- LWL task with 8 words (apple, ball, crayon, flower, glasses, peas, sock, toothbrush), 32 trials, 4 different images per word
- Unyoked design: each target paired with different distractors across trials (no fixed target-distractor pairs)
- Tobii X60 eyetracker at 60Hz, noun onset at 2850ms after trial start
- MB-CDI short form + study-specific vocabulary checklist with per-word confidence ratings


## 4. Importing decisions

AOI computation: The original data doesn't feature coded AOI values for "other". Thus, we ignore the AOIs provided by the authors and recomputed AOI from coordinates with an "other" category:
- If GazePointXMean or GazePointYMean is NA -> "missing"
- If coordinates fall within left or right bounding box -> "Left"/"Right"
- Otherwise -> "other"

Exclusions follow the lab's `usable` column in the gaze data, which marks the paper's final sample (52 children, 1606 trials). The reason is the subject log's `Why?` where its `Include?` says `N`. The log says `Y` for six children who are not in the paper's sample (reason "not in the paper's final sample"), and `N` for A175, who is.

The data indicated that the "visit#" column in the demographics is NOT referring to multiple visits for the same study.

Sessions were videorecorded for manual coding where eye tracking failed, but the paper's sample is the 52 eye-tracked children in our data. Three children the log includes (A148, A168, Prac_1412) have no gaze data.
A144_2, a second failed run of the excluded A144, is not in the log and is left out.

We reconstructed the four conditions found in the paper. This approach resulted in an uneven number of trial types, as not every wordpair appeared in every constellation (e.g. "ball" was understood by every participant, meaning pairs including it would never appear in the condition "comprehends neither").


## 5. Importing ambiguity

Duplicate timestamps: The raw data contains 9557 duplicate timestamp pairs (always exactly 2 per affected timestamp, spread sporadically across all subjects and trials), likely a preprocessing/time-binning artifact from the authors' pipeline. Of these, 5298 are exact copies; the remaining 4259 differ in gaze (mean) coordinates (`GazePointXMean`/`GazePointYMean`). Among divergent pairs where both rows have valid coordinates (2280 pairs), the median difference is only around 16px for X and 15px for Y; 7 pairs have coordinates far enough apart to land in opposite AOIs (Left vs Right). We deduplicate by keeping the row with valid gaze data when available; when both have valid coordinates, the first is kept. Uncomment the `report_duplicate_timepoints()` call in `import.R` to reproduce these numbers.
