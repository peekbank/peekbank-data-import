# baumgartner_2014

## 1. Reference
Baumgartner, H. A. (2014) Understanding the Role of Non-Contrastive Variability in Word Learning and Visual Attention in Infancy [Doctoral dissertation, University of California, Davis]  ProQuest Dissertations Publishing, 3685177.

## 2. Abstract
Studies of word learning and comprehension in infancy often feature labeling events that feature a single exemplar of an object paired with a single label token, but the labeling events infants encounter in the real world are full of both acoustic and visual variability. Recent studies suggest that variability in phonemically non-contrastive features of speech (e.g., speaker voice, intonation) improves minimal pair learning at 14 months (Galle, Apfelbaum, & McMurray, 2014; Rost & McMurray, 2010). The present experiments investigate if the facilitative effect of acoustic variability in non-contrastive features extends to younger infants’ learning of dissimilar words, and if the effect is present for variability in non-contrastive visual features of objects. Twelve-month-old infants were habituated to novel object-label pairs featuring non-variable labels and objects (Experiment 1), variable labels paired with non-variable objects (Experiment 2), or non-variable labels paired with variable objects (Experiment 3). Following habituation, infants’ learning of the novel associations, as well as their ability to recognize familiar words, were then tested in a looking-while-listening task. Only infants who habituated to variable object exemplars in Experiment 3 demonstrated word learning at test. Recognition of familiar words was enhanced following habituation to variable stimuli in Experiments 2 and 3, consistent with other findings that infants’ ability to demonstrate linguistic knowledge is influenced by the broader context of the testing environment (e.g., Bergelson & Swingley, 2012; Fennell & Waxman, 2010; Fennell, 2012). Infants in Experiment 1 were also tested in a visual search task in which search items either did or did not vary in a task-irrelevant feature (Experiment 4). Infants who were better able to direct their attention to a shape-defined target in the more difficult, non-variable search condition showed more evidence of having learned the novel words in Experiment 1, providing evidence that visual attention and word learning are closely related.

## 3. Original study info
Infants were habituated to 2 novel object/label pairs (e.g,. FribbleA/"lif", FribbleB/"neem"). 
There were 3 habituation conditions: 
  1) Labels (single exemplar of novel object and single token of novel label)
  2) Colors (7 exemplars of novel object - varying in color - and single token of novel label)
  3) Speakers (single exemplar of novel object and 7 tokens of novel label - varying in speaker).
Infants then tested in looking while listening paradigm on novel words and familiar words (e.g., baby, doggy, ball). Audio on test trials was presented as "[Target_label]! [Carrier][Target_label]? (e.g., Baby! Where's the baby?). 

## 4. Importing decisions

- Target side and stimulus identity taken from order files, not the icoder data, as the icoder data had flipped L/R stim info.

- All trials marked non-vanilla. All imported trials have double onset ("[Target]! [Carrier][Target]?"), so they're not standard single-onset LWL. Novel trials are additionally non-vanilla by nature.

- Besides the lab's trial-level exclusion codes, children are excluded where the OUTCOME note in Baumgartner2014_subjectData.csv excludes them (e.g. "good (excluded for too few trials)", "good (no usable testNov trials)", "not eligible-language"; 12 of the 100 children with coded trials). The other 60 tested children have no coded trials, mostly "fussy".

- point_of_disambiguation = 0 because the raw data is already re-centered to target onset (critonset) via datawiz.

- CDI instrument type is "wgshort"  as per Baumgartner.

- Condition for familiar trials is just "familiar"; for novel trials it's "[habituation_condition]_novel" (e.g., "Colors_novel", "Labels_novel", "Speakers_novel").

- stimulus_image_path uses .png for novel stimuli (lif/neem) and .jpg for familiar stimuli, with "kitty" remapped to "cat" to match the image filename.

## 5. Importing ambiguity
no known ambiguities
