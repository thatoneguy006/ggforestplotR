# Gallery

These eleven forest tables use the estimates and confidence limits
printed in individual clinical studies. Select a recreation to see it at
full size. Each entry links to the published figure and the values used
to draw it. Marker sizes, type, and spacing are approximations.

The [R scripts and
data](https://thatoneguy006.github.io/ggforestplotR/gallery/gallery-source.zip)
reproduce the figures with the development version of ggforestplotR
containing column spanners. Extract the archive at the root of the
package checkout and run
`source("pkgdown/assets/gallery/render.R", encoding = "UTF-8")`.

## SIMPLAAFY · Left atrial appendage occlusion

The two panels compare reduced-dose anticoagulation and aspirin with
dual antiplatelet therapy (DAPT). The arm names sit above a shared
event-rate label. A centered dash occupies the risk-ratio cell wherever
the trial gives no estimate, and that row has no point or interval.
[JAMA, Supplement 3, eFigure 3,
p. 16](https://jamanetwork.com/journals/jama/fullarticle/2856271) ·
[Data and R
code](https://thatoneguy006.github.io/ggforestplotR/gallery/simplaafy.R)

[![Two stacked forest tables of the six-month primary composite endpoint
by age, sex, risk score, and race or
ethnicity.](../gallery/simplaafy.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/simplaafy.png)

## DAPA-CKD · Chronic kidney disease

The same two drugs appear twice on the left. One pair of columns counts
deaths and participants, and the other gives events per 100
patient-years. On the right, hazard ratios and absolute risk differences
each have their own interaction P value. [European Heart Journal, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC8244648/#ehab094-F3) ·
[Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/kidney.txt)

[![All-cause mortality by baseline subgroup with relative and absolute
effects.](../gallery/kidney.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/kidney.png)

## monarchE · Early breast cancer

The red diamonds show invasive disease-free survival hazard ratios. Each
treatment heading spans two columns, one for participants and events and
one for the four-year rate and its confidence interval. ET denotes
endocrine therapy. [Journal of Clinical Oncology, Figure
2](https://pmc.ncbi.nlm.nih.gov/articles/PMC10950161/#fig2) ·
[Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/monarch.txt)

[![Invasive disease-free survival in the intention-to-treat population
by prespecified
subgroup.](../gallery/monarch.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/monarch.png)

## CRASH-3 · Traumatic brain injury

Severity and pupil reactivity each have a heterogeneity test on a
separate row. Arrows mark intervals extending beyond the displayed
range, while the adjacent RR column gives their full bounds. The open
diamond spans the overall confidence interval. [The Lancet, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC6853170/#fig3) ·
[Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/crash.txt)

[![Risk of head injury-related death in patients randomized within three
hours of
injury.](../gallery/crash.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/crash.png)

## WOMAN · Postpartum haemorrhage

The solid line marks a risk ratio of 1. The dotted line passes through
the overall estimate of 0.81. The filled diamond and the two-sided P
value belong to the whole trial. Asterisks mark subgroup heterogeneity
tests. The dagger indicates one participant with missing baseline data.
[The Lancet, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC5446563/#fig3) ·
[Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/woman.txt)

[![Deaths from bleeding by time since delivery, delivery type, and cause
of
haemorrhage.](../gallery/woman.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/woman.png)

## AQUAMAT · Severe malaria in children

Each section partitions children in the same artesunate-versus-quinine
trial. Its subtotal diamond shows the estimate for children included in
that comparison. The arrowheads identify confidence limits beyond the
plotted odds-ratio scale. [The Lancet, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC3033534/#fig3) ·
[Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/aquamat.txt)

[![Nine prespecified subgroup analyses of mortality in African children
with severe
malaria.](../gallery/aquamat.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/aquamat.png)

## RECOVERY · Respiratory support in COVID-19

This is the preliminary report’s dexamethasone comparison. Squares
distinguish the three respiratory-support groups, and an open diamond
gives the all-patient rate ratio. The published trend test across
support categories was χ² = 11.5 (P \< 0.001). [New England Journal of
Medicine, preliminary report, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC7383595/#f3) · [Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/recovery.txt)

[![Day-28 mortality by respiratory support at
randomization.](../gallery/recovery.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/recovery.png)

## SPRINT · Blood pressure targets

Intensive and standard treatment have separate event-count columns. The
adjusted subgroup P values sit on section headings, between the overall
row and the individual subgroup estimates. [New England Journal of
Medicine, final report, Figure
2](https://pmc.ncbi.nlm.nih.gov/articles/PMC9907774/#F2) · [Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/sprint.txt)

[![Hazard ratios for the primary cardiovascular outcome during the
intervention
period.](../gallery/sprint.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/sprint.png)

## POINT · Minor stroke and high-risk TIA

The patient count and the two event columns stay to the left of the
log-scale plot. The interaction tests align with the subgroup headings,
including the NIHSS and ABCD2 score sections that apply to different
qualifying events. [New England Journal of Medicine, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC6193486/#F3) · [Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/point.txt)

[![Primary efficacy outcome with clopidogrel plus aspirin versus aspirin
alone by predefined
subgroup.](../gallery/point.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/point.png)

## ISARIC · Hospital mortality

This prospective UK cohort uses a multivariable Cox model. The age
reference group has a point at 1 and an empty estimate cell. The
following rows show adjusted hazard ratios, confidence intervals, and
the published P values. [The BMJ, Figure
5](https://pmc.ncbi.nlm.nih.gov/articles/PMC7243036/#f5) · [Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/isaric.txt)

[![Adjusted associations of age, sex, and comorbidities with in-hospital
death.](../gallery/isaric.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/isaric.png)

## TOPCAT · Atrial fibrillation in heart failure

This post-hoc trial analysis fits four regional estimates into a compact
table. New-onset and recurrent atrial fibrillation occupy separate pairs
of rows. The hazard ratio, interval, P value, and case count all precede
the green squares. [American Journal of Cardiovascular Drugs, Figure
3](https://pmc.ncbi.nlm.nih.gov/articles/PMC6978290/#Fig3) ·
[Transcribed
data](https://thatoneguy006.github.io/ggforestplotR/gallery/topcat.txt)

[![Regional hazard ratios for new or recurrent atrial fibrillation with
spironolactone versus
placebo.](../gallery/topcat.png)](https://thatoneguy006.github.io/ggforestplotR/gallery/topcat.png)
