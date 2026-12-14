# nordmeyer_negtracker_2014

## 1. Reference
Nordmeyer, A. E., Frank, M. C. (2014). The role of context in young children's comprehension of negation. Journal of Memory and Language, 77, 25–39.
## 2. Abstract
Negation is an important concept in human language, yet little is known about children’s
ability to comprehend negative sentences. In this paper, we explore how 2–5-year-old chil-
dren’s comprehension of negation changes depending on the context in which a negative
sentence occurs. We collected eye-tracking data while children watched a video in which
they heard positive and negative sentences. Negative sentences, such as ‘‘look at the boy
with no apples,’’ referred to a boy with nothing (Experiment 1) or a boy with an alternative
object (Experiment 2). All children showed greater difficulty in resolving the referent when
negative sentences referred to the boy with nothing, despite suggestions that nonexistence
negations of this type are produced early in development. In addition, 3- and 4-year-old
children showed an initial tendency to look away from the target and towards the named
noun when the referent of the negative utterance was an alternative object. We argue that
the processing of negation in young children is influenced by the cognitive demands of the
pragmatic context in which the negative utterance occurs.

## 3. Original study info

Experiment 1:  This left a total of 79 children whose data was analyzed; 24 two-year-olds, 31 three-year-olds, and
24 four-year-olds. Each child saw 16 trials, 8 in each of positive and negative condition. During the test phase, 
the images on screen were a boy/girl with nothing and a boy/girl with the named objects. 
The phrase was "look at the boy who has [no] apples". (or other object)

Experiment 2: This procedure left a total of 77 participants whose data was analyzed; 24 two-year-olds, 28 three-
year-olds, and 25 four-year-olds. Each child saw 16 trials, 8 in each of positive and negative condition. 
The images on the screen were a boy/girl with some other objects and a boy/girl with the named objects.
The phrase was "look at the boy who has [no] apples". (or other object)


## 4. Importing decisions

We import every child of experiment 2 in the lab's master list whose gaze file has test trials (132 children; adults are left out).
The master list notes that the age of 121112_11 (12.4 years) is wrong, so we leave it empty.

Importing decision to only import the positive trials from experiment 2. This includes targets of 
"the boy who has apples" when the target is a boy with apples and the distractor is a boy with pears. 
(Raw data includes all types from experiments 1 and 2, so other conditions could be imported in the future.)

Following paper, point of disambiguation in all materials is on start of noun. (ex: in the boy who has [no] *a*pples, pod is start of apples. )

AOI boxes use a 400px dead zone in the center of the screen (left: 0–640, right: 1040–1680 on a 1680px screen), matching the paper's analysis: "excluding a 400 pixel zone in the middle of the two targets."


## 5. Importing ambiguity

Tracking failures are recorded as the coordinate (0, 0) rather than as missing, and we convert them to NA before computing AOIs.
Indicators that (0, 0) is a no-data code and not a gaze position:
- the left and right eye report always report it in unison and never independently
- (0,0) appears multiple orders of magnitude more often than positionally close values
- there is no qualitative "missing gaze" data here, indicating 0% missing data if we dont classify it this way (unrealistic) 
