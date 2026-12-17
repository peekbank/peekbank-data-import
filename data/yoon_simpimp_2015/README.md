# yoon_simpimp_2015

## 1. Reference
Yoon, E. J., Wu, Y. C., & Frank, M. C. (2015). Children's Online Processing of Ad-Hoc Implicatures. In CogSci.

## 2. Abstract
Language comprehenders routinely make pragmatic inferences
that go beyond the literal meanings of utterances. If A said “I
ate some of the cookies,” B should infer that A ate some but
not all. Children perform poorly on experimental tests of scalar
implicatures like this, despite their early-emerging sensitivity
to pragmatic cues. Our current work explores potential factors
responsible for children’s successes and failures in computing
pragmatic inferences. In two experiments, we used an eye-
tracking paradigm to test children’s ability to compute impli-
catures when they have access to contextual alternatives to the
target word (Experiment 1), and when they hear prosodic cues
that emphasize the contrast between the target and alternative
(Experiment 2). We found that by the time children are four
years old, they successfully identify the inferential target ref-
erent in this paradigm; with supportive prosodic cues, we saw
evidence of success in three-year-olds as well. In sum, with
sufficient contextual support, preschool children are capable
of making online pragmatic inferences.


## 3. Original study info
There are two experiments, that according to the paper differ only in the prosody of the target word in the inference condition. 

Paper says children 2-5 for expt 1 and 3-4 for expt 2 (although some kids outside that age range are present in the datafiles, and a wider range of ages is present for expt 2) There are adult controls, which we filter out of the data. 

Children saw 16 trials (4 inference, 4 control-double, 8 control-single, note that there seems to be a typo in the paper). 
Each trial has 3 phases:
* 8.5 seconds (initial phase) -- two images presented and recording with carrier phrase + target word
* 1.5 seconds (anticipatory phase) -- sound plays to induce ""anticipatory gaze"" (unclear what this means)
* 1.5 seconds (feedback phase) -- sesame street character appears by target with sound effect

There were also intermixed attention getters. 

Inference trials show ex. plate with apple and orange versus plate with apple. The question is whether children interpret "Elmo's plate has an apple" to mean the apple-only plate. 

Control-single is plate with apple, plate with orange for phrases like "Elmo's plate has an apple"

Control-double is plate with apple & orange versus plate with apple for phrases like "Elmo's plate has an orange". 


## 4. Importing decisions
The import reads the raw SMI files in `old_data` and `new_data`. Gaze is the mean of the two eyes' POR, in the tracker's coordinates. When the tracker lost one eye (see section 5), we use the other eye alone. (Note that the old_data / new_data split in raw files is not quite parallel to expt 1 / expt 2)

Children come from the lab's log (`simpimp_et_log.csv`), adults are left out. Children without an age in the log are kept with an empty age.
The log lists 140628-07 and 140702-13 with list L1, but their files and stimuli are L2.
140411-01-L2 and 140411-02-L2 have gaze files but are not in the log, so we leave them out (no age or sex). The file of 140411-07-L1 ends during the intro video.

Less a decision and more a warning: the stimulus file names for initial and anticipatory are the same, so one has to only use the onset for the anticipatory. 

There are 100 stimuli file names from the (kid only) data. 50 of these seem to be hashes. 32 of these are 2 lists of 16 which align with the image and audio files we have. It looks like the others are duplicates (including onset times) and so we assume that given that all the given information is the same, the actual targets and carrier phrases were as well. 

Exclusions are the lab's (`keep_drop` in the log). The paper's rules (trials with more than 50% missing gaze, children with fewer than half of the trials) are not applied as per PB mo.

There are more kids in the data here than are reported in the paper. 
Some of these kids are out of the age range (2-5 in first, 3-4 in second), but also there's just more kids.

Study 1 (log `expt` 0):
* 1 yos - 0 reported, 9 in data
* 2 yos - 24 reported, 32 in data
* 3 yos - 28 reported, 35 in data
* 4 yos - 24 reported, 34 in data
* 5 yos - 32 reported, 42 in data
* 6 yos - 0 reported, 2 in data
* no age - 1 in data

Study 2 (log `expt` scale):
* 1 yos - 0 reported, 2 in data
* 2 yos - 0 reported, 32 in data
* 3 yos - 17 reported, 29 in data
* 4 yos - 31 reported, 36 in data
* 5 yos - 0 reported, 27 in data
* no age - 3 in data


Target labels: In control-double trials, the target image shows two objects (e.g., "dog-cat"), but the `target_stimulus_label` uses the spoken word (e.g., "dog"). The `target_image_description` field captures the full compound (e.g., "dog-cat").

Distractor labels: In inference trials, the distractor image shows two objects (e.g., "orange-apple"), so no single label applies. For control-single and control-double trials, distractors show a single object with a clear label. The import uses the `distractor_image` column as the label when it contains no hyphen (simple object), and NA when it contains a hyphen (compound object). One exception: "bike" in image labels is mapped to "bicycle" to match the spoken word used for targets. 

It could be debated if the control-single trials count as "vanilla" -- the carrier phrases are atypical, but they are otherwise normal. Decision has been made to label them as vanilla (discussed twice and decided for this version twice).

## 5. Importing ambiguity

Tracking failures are likely recorded as the coordinate (0, 0) rather than as missing, separately for each eye. We leave out an eye at (0, 0), and the sample is NA when both are.
Indicators that (0, 0) is a no-data code and not a gaze position:
- in many samples one eye reports (0, 0) while the other reports a real position far from that (no real gaze could produce that)
- (0, 0) appears orders of magnitude more often than nearby coordinates
