from pathlib import Path
header=r'''---
title: "TITLE"
subtitle: Biodiversity Monitoring Course, Module 4
institute: Biodiversity monitoring in southern Kyrgyzstan
fontsize: 10pt
format:
  beamer:
    theme: metropolis
    incremental: false
    slide-level: 2
    pdf-engine: xelatex
    keep-tex: true
    fig-crop: false
    syntax-highlighting: tango
    include-in-header:
      text: |
        \setbeamerfont{title}{size=\Large}
        \setbeamerfont{institute}{size=\footnotesize}
        \setbeamertemplate{title page}{%
          \vspace{1cm}
          {\usebeamerfont{title}\inserttitle\par}
          \vspace{0.25cm}
          {\usebeamerfont{subtitle}\insertsubtitle\par}
          \vspace{0.4cm}
          {\color{bl}\rule{\textwidth}{0.8pt}\par}
          \vspace{0.5cm}
          {\usebeamerfont{institute}\insertinstitute\par}
        }
        \definecolor{bl}{rgb}{0.16,0.32,0.75}
        \definecolor{rd}{rgb}{0.82,0.1,0.26}
classoption: c
urlcolor: teal
execute:
  error: false
---



'''
setup=r'''```{r setup, include=FALSE}
library(terra)
source("code/helpers.R")
knitr::opts_chunk$set(echo=FALSE, message=FALSE, warning=FALSE,
 fig.align="center", dev="pdf", fig.crop=FALSE, fig.width=7, fig.height=2.4,
 out.width="85%", out.height="1.45in", fig.path="figures/PREFIX-")
chunk_hook <- knitr::knit_hooks$get("chunk")
knitr::knit_hooks$set(chunk=function(x,options) {
 out <- chunk_hook(x,options)
 if(isTRUE(options$echo)) paste0("\n\\footnotesize\n\n",out,
                                "\n\\normalsize\n") else out
})
```

'''
slides=[]
def s(title,body,src):
 slides.append('## '+title+'\n\n<!-- Sources: '+src+' -->\n\n'+body.strip()+'\n\n')
def r(label,code,opts=''):
 return '\n```{r '+label+(', '+opts if opts else '')+'}\n'+code.strip()+'\n```\n'
H='Hijmans & Elith (2023)'; F='Franklin (2009)'; D='Dormann (2011)'; M='Merow et al. (2013)'
P='Davletbakov, Monitoring of otter_AD.docx; Review of national methodologies, section 7'
s('Learning outcomes','''By the end of the lecture and practical, you should be able to:

- Explain what a species distribution model predicts.
- Distinguish presence, absence, nondetection and background records.
- Choose a study region and useful environmental predictors.
- Explain sampling bias and model complexity.
- Evaluate predictions at withheld locations.
- Fit, map and interpret a simple SDM in R.''',H+', chapters 1–6; '+F+', chapter 10. Original teaching objectives.')
s('From records to a useful map', '''We know where some otter signs were found, but not the whole distribution.

A manager asks: **which river sections should we survey next?**
'''+r('records', '''mask_demo <- rast("data/river_mask.tif")
raw_demo <- read.csv("data/otter_records_raw.csv")
pdemo <- vect(subset(raw_demo, verified & year==2025 &
  uncertainty_m<100 & !is.na(longitude) & longitude>60),
  geom=c("longitude","latitude"),crs="EPSG:4326")
pdemo <- project(pdemo,crs(mask_demo))
map_plot(mask_demo,"Where records exist",pdemo)''')+'''
An SDM relates these records to habitat and predicts into gaps.''',H+', chapter 1; '+F+', chapters 1–2; SEEC 1 introductory maps. Original schematic.')
s('What is a species distribution model?','''A model linking **species records** to **environmental conditions**.

1. Describe conditions where the species was recorded.
2. Estimate an association between records and environment.
3. Apply that association to environmental maps.

The result may be a suitability score, an occurrence probability, or another
quantity. **Its meaning depends on the data and model.**''',H+', chapter 1; '+F+', sections 1.1 and 4.2.')
s('SDM and occupancy: related, but different',r'''\small

| | Occupancy module | This SDM module |
|:--|:--|:--|
| Data | Repeat visits and detection histories | Presences and environmental background |
| Missed detections | Explicit detection model | No separate detection model |
| Output | Probability of seasonal site use | Relative suitability |
| Main task | Estimate use while allowing for missed signs | Predict habitat associations across a region |

\normalsize
An occupancy model can also make a distribution map. The map itself does not
tell us whether detection has been accounted for.''',F+', sections 4.2 and 4.5; '+H+', chapter 3; local occupancy QMDs. Clarifies SEEC 2 occupancy terminology.')
s('Choose the question before choosing software','''- **Find new sites:** prioritise promising places for field checks.
- **Plan conservation:** identify habitat potentially affected by a project.
- **Understand patterns:** investigate associations with cover or elevation.
- **Explore change:** compare specified environmental scenarios.

These goals need different tests of model performance.

Our practical asks **where to look next**, not how many otters remain.''',F+', chapters 1–2 and 10; SEEC 3 slide 4.')
s('What determines where a species occurs?',r('filters','''flowchart(c("Physical conditions: water, temperature, shelter",
 "Resources and other species: prey, competitors, predators",
 "Access and history: can animals reach and persist here?",
 "Actual occurrence: part of potentially suitable habitat"))''','fig.height=3.3, out.height="2.3in"')+'''
An environmental model usually represents only some of these influences.''',F+', chapter 3; '+D+', section 13.3. Original conceptual diagram, not a formal niche partition.')
s('Suitable habitat can be empty','''Two rivers might have similar vegetation and climate, but differ in:

- Fish availability or water quality.
- Barriers and connections to occupied rivers.
- Recent persecution or local extinction.

An unoccupied place is not necessarily environmentally unsuitable.
A high score is not evidence that otters are there.''',F+', sections 3.2–3.3; '+D+', section 13.3; '+P+'. Local explanations are hypotheses.')
s('Geographical and environmental space',r('spaces','''style(c(1,2))
x <- c(1,2,2.5,7,8); y <- c(2,2.8,1.5,2.5,1.6)
plot(x,y,pch=16,col=bl,xlim=c(0,9),ylim=c(0,4),
 xlab="West to east",ylab="South to north",main="Locations")
text(x,y,LETTERS[1:5],pos=3)
a <- c(65,75,60,70,20); b <- c(2.3,2.6,2.1,2.4,3.1)
plot(a,b,pch=16,col=bl,xlim=c(0,100),ylim=c(1.8,3.5),
 xlab="Cover (%)",ylab="Elevation (km)",main="Conditions")
text(a,b,LETTERS[1:5],pos=3)''')+'''
D is far from A on the map, but has similar measured habitat.
That similarity allows prediction beyond recorded locations.''',F+', section 3.2.1; '+H+', chapter 1. Original points.')
s('A response curve describes an association',r('shapes','''style(c(1,2)); x <- seq(0,1,length.out=100)
plot(x*100,plogis(-3+6*x),type='l',lwd=3,col=bl,ylim=c(0,1),
 xlab='Riparian cover (%)',ylab='Illustrative suitability',main='Increasing')
plot(1.5+2*x,exp(-((x-.5)/.3)^2),type='l',lwd=3,col=bl,ylim=c(0,1),
 xlab='Elevation (km)',ylab='Illustrative suitability',main='Intermediate optimum')''')+'''
These are **hypotheses**, not findings about Kyrgyz otters.
The observations must support the proposed shape.''',F+', section 3.4; '+D+', section 13.2.3. First curve uses occupancy-module parameters.')
s('Association is not a cause','''Suppose records are common at lower elevations.

- Lower rivers may have more food or suitable banks.
- Lower rivers may be easier for observers to visit.
- Elevation may stand in for temperature or another missing variable.

A fitted elevation effect does not establish which explanation is correct.

**Ask what the predictor represents, and how records were collected.**''',F+', sections 3.3–3.5 and 5.3; '+D+', collinearity and interpretation.')
s('The workflow',r('workflow','''flowchart(c("Define question, season and region",
 "Check species records and environmental maps",
 "Choose background and reserve evaluation data",
 "Fit a small set of plausible relationships",
 "Check predictions, map limitations, plan field validation"))''','fig.height=3.6, out.height="2.5in"'),H+', chapters 1–6; SEEC 1 eight steps; '+F+', chapter 10.')
s('Four records that mean different things',r'''\small

| Record | What we know |
|:--|:--|
| Verified presence | Species or diagnostic evidence recorded here |
| Survey nondetection | Search completed, species not detected |
| Credible absence | Evidence supports absence at this scale and time |
| Background location | Environment for comparison; presence unknown |

\normalsize
\alert{An empty space in a presence database is not an absence.}

For secretive otters, a single negative search rarely establishes absence.''',H+', chapter 3; '+F+', sections 4.2 and 4.5.')
s('Presence records need quality control','''Keep identification, coordinates, date, method and evidence together.

- Check identification; flag uncertain signs and interview reports.
- Inspect swapped coordinates, missing locations and duplicates.
- Match location precision to the map resolution.
- Match records' dates to the environmental data.

Retain the original data and an explanation for every exclusion.''',H+', sections 2.1–2.6; SEEC 1 cleaning; '+P+'.')
s('What does background contribute?','''Imagine 60% of records are in densely vegetated river sections.
'''+r('available','''style(c(1,2))
barplot(c(60,80),names.arg=c('Records','Available'),ylim=c(0,100),
 col=c(rd,bl),ylab='Dense-cover share (%)',main='Dense cover is common')
barplot(c(60,20),names.arg=c('Records','Available'),ylim=c(0,100),
 col=c(rd,bl),ylab='Dense-cover share (%)',main='Dense cover is uncommon')''','fig.height=2.4')+'''
The same record percentage means something different in each landscape.
Background describes **conditions available for comparison**.''',H+', chapter 3; '+M+', section II and figure 1. Original numbers.')
s('Background is not known absence','''Background points sample the chosen comparison region.

- Some can fall in occupied places, including recorded cells.
- They describe the environment; they do not prove non-occurrence.
- **Pseudo-absences** are artificial comparison records; selection rules vary.
- Sampling only very unsuitable places can make discrimination look easy.

We label our response **presence/background**, not presence/absence.''',H+', chapter 3; '+M+', section III.A; '+F+', section 8.3.')
s('The comparison region changes the question',r('domain','''style(c(1,2))
for(i in 1:2) {
 plot(0,0,type='n',xlim=c(0,10),ylim=c(0,6),axes=FALSE,xlab='',ylab='',
 main=c('Entire landscape','River corridor')[i])
 rect(0,0,10,6,col='grey94',border='grey70')
 xx<-seq(0,10,length.out=100); yy<-3+sin(xx)
 lines(xx,yy,lwd=12,col='lightblue')
 if(i==1) {set.seed(5); points(runif(90,0,10),runif(90,0,6),pch=16,col=bl,cex=.5)}
 if(i==2) points(xx[seq(2,98,3)],yy[seq(2,98,3)],pch=16,col=bl,cex=.6)
 points(c(2,4,7,9),3+sin(c(2,4,7,9)),col=rd,pch=16)
}''')+'''
Left: water-associated habitat versus everything else.
Right: differences **among river environments**, our practical question.''',H+', chapter 3; '+F+', sections 4.4.5 and 8.3; SEEC 1 extent. Original schematic.')
s('Define an ecologically defensible extent','''- Use the decision area and plausible access by the species.
- Consider catchment connections, barriers and the period represented.
- Do not choose the extent only to maximise a performance score.
- Separate the **fitting region** from a new prediction region.

A political border is a management boundary, but may not be an ecological boundary.
Document and test reasonable alternative extents.''',F+', chapters 3–4 and 10; '+M+', section III.A; SEEC 1 extent.')
s('Records also reveal where people look',r('bias','''style(c(1,3)); x<-seq(0,10,length.out=100)
plot(x,rep(.5,100),type='l',lwd=3,col=bl,ylim=c(0,1),
 xlab='Distance from road',ylab='Relative level',main='Species use')
plot(x,exp(-x/3),type='l',lwd=3,col=rd,ylim=c(0,1),
 xlab='Distance from road',ylab='',main='Recording effort')
plot(x,.5*exp(-x/3),type='l',lwd=3,col=bl,ylim=c(0,1),
 xlab='Distance from road',ylab='',main='Expected records')''')+'''
There is no road preference here. The records suggest one because survey
effort declines away from roads.''',H+', section 2.7; '+M+', section III.D; SEEC 2 bias. Original illustration.')
s('Reduce bias before fitting','''- Collect records across geographical and environmental gradients.
- Record search routes and effort, including unsuccessful searches.
- Remove duplicate representations of the same evidence.
- Consider background matching known recording effort.
- Related-species records help only if their recording bias is comparable.

Thinning dense records cannot create information from unvisited rivers.''',H+', section 2.7; '+M+', section III.D; SEEC 2 target-group sampling.')
s('Choose predictors from ecological hypotheses',r'''\small

| Influence | Candidate predictor | Limitation |
|:--|:--|:--|
| Shelter and bank structure | Riparian cover (%) | Not a direct measure of safe dens |
| River and climate conditions | Elevation or temperature | Often indirect and correlated |
| Food | Fish information | May exist only at surveyed sites |
| Disturbance | Human activity | Can also indicate observer access |

\normalsize
Mapping requires values at **unsurveyed locations too**.''',F+', chapters 3 and 5; '+H+', section 4.1; '+P+'. Hypotheses, not established local effects.')
s('A raster is a table laid out as a map',r('raster','''par(mar=c(.2,.2,1,.2)); plot(0,0,type='n',xlim=c(0,10),ylim=c(0,4),
 axes=FALSE,xlab='',ylab='')
for(j in 0:2) for(i in 0:3) {
 v<-10+20*i+5*j
 rect(i,j,i+1,j+1,col=adjustcolor(bl,v/100),border='white')
 text(i+.5,j+.5,v)
}
text(2,3.5,'Cover (%)'); arrows(4.3,1.5,5.3,1.5,length=.12,lwd=2)
text(7.5,2.7,'Each cell has a row of values')
text(7.5,1.7,'Cell | Cover | Elevation',family='mono',cex=.9)
text(7.5,.9,'A    |   55  |  2.4 km',family='mono',cex=.9)''')+'''
Overlay presences and background to obtain their environmental values.''',H+', sections 4.1–4.2. Original grid.')
s('Match scale, accuracy and time','''- **Grain:** the size of a map cell or survey unit.
- **Extent:** the total region covered.
- A 1 km location uncertainty cannot identify a 30 m habitat cell reliably.
- A 500 m cell can include both riverbank and hillside.
- Historic records may not match current vegetation or river conditions.

Resampling into smaller cells does not add ecological detail.''',F+', sections 4.4.4, 4.5.2 and 5.4; '+H+', sections 2.6 and 4.1; SEEC 1 resolution.')
s('Prepare maps that align','''All predictor layers need compatible:

- Coordinate reference system (CRS).
- Cell size, grid origin and extent.
- Units, dates and definitions.
- Missing-data and habitat masks.

Transform coordinates into a new CRS; changing the CRS label alone does not
move a point correctly. Inspect overlays before extracting values.''',H+', section 4.1; terra project/compareGeom documentation. Clarifies CRS assignment in SEEC 3.')
s('Correlated predictors repeat information',r('correlation','''style(); x<-seq(1.8,3.4,length.out=60)
plot(x,18-6*x+.2*sin(x*30),pch=16,col=bl,
 xlab='Elevation (km)',ylab='Temperature (degrees C)',
 main='Two measures of a similar gradient')''','fig.height=2.3')+'''
Including both can make their separate effects unstable.
Choose the more useful ecological predictor; check transferability.
No correlation cutoff guarantees a good model.''',D+', collinearity; '+F+', section 5.5; '+H+', section 4.2. Original illustration.')
s('A few model families',r'''\small

| Approach | Basic idea |
|:--|:--|
| Envelope / BIOCLIM | Compare with conditions at known presences |
| GLM | Fit a simple, specified relationship |
| GAM | Fit smoother, more flexible curves |
| Trees / forests / boosted trees | Split conditions into groups; combine trees |
| MaxEnt | Contrast presences with background; control complexity |

\normalsize
Data quality, study extent and evaluation matter for every method.
We work through a **GLM**, then introduce **MaxEnt**.''',H+', chapter 6; '+F+', chapters 6–8; '+D+', model type.')
s('Environmental envelopes: a starting idea',r('envelope','''style(); set.seed(12); a<-runif(35,25,90); b<-runif(35,2,3)
plot(a,b,pch=16,col=bl,xlim=c(0,100),ylim=c(1.5,3.5),
 xlab='Cover (%)',ylab='Elevation (km)',main='Illustrative environmental envelope')
rect(min(a),min(b),max(a),max(b),border=rd,lwd=2)
points(c(55,10),c(2.5,3.2),pch=8,cex=1.5)''','fig.height=2.4')+'''
Inside the recorded range is not necessarily occupied. Sparse records can
miss part of the range; outliers can greatly widen it.''',H+', section 6.2; '+F+', section 8.2. Rectangle is an envelope illustration, not the full BIOCLIM algorithm.')
s('A regression links records to predictors','''A **generalised linear model (GLM)** can relate a binary response to habitat.

With good presence–absence data, logistic regression models occurrence probability.
With our presence–background data, it distinguishes **recorded presences from
sampled background**.

```r
pb ~ cover + elev_km
```

`pb` is 1 for a presence record and 0 for a background row.''',H+', sections 5.1 and 6.3.1; '+F+', section 6.3.')
s('Why use a logistic curve?',r('logistic','''style(); x<-seq(-4,4,length.out=100)
plot(x,plogis(x),type='l',col=bl,lwd=3,xlab='Combined predictor score',
 ylab='Fitted value',ylim=c(0,1)); abline(h=c(0,1),lty=3,col='grey60')''','fig.height=2.2')+'''
The model combines predictor contributions, then transforms the result to 0–1.
Software does the transformation; we interpret the curve.

**0.7 is not a 70% chance of otter presence** when background supplied the zeros.''',F+', section 6.3; '+H+', section 6.3.1. No likelihood derivation.')
s('Allow a curve when ecology suggests one','''```r
pb ~ cover + elev_km + I(elev_km^2)
```

- `cover`: an increasing or decreasing contribution on the model's link scale.
- `elev_km`: an elevation contribution.
- `I(elev_km^2)`: adds curvature, allowing an intermediate optimum.

Interpret the **combined elevation curve**, not two coefficients separately.
Adding terms requires more information.''',H+', section 6.3; '+F+', section 6.3; '+D+', model formulation.')
s('Flexibility can fit noise',r('complexity','''style(); x<-seq(0,1,length.out=100)
plot(x,plogis(-3+6*x),type='l',lwd=3,col=bl,ylim=c(0,1),
 xlab='Environmental gradient',ylab='Suitability',main='Illustrative fitted shapes')
lines(x,pmin(.98,pmax(.02,plogis(-3+6*x)+.17*sin(45*x))),col=rd,lwd=2)
legend('topleft',c('Simple pattern','Chasing fluctuations'),col=c(bl,rd),lwd=2,bty='n')''')+'''
A close fit to training records can predict poorly elsewhere.
Test flexibility using data withheld from fitting and tuning.''',H+', section 5.3; '+F+', chapters 6–7 and 9; '+D+', model simplification. Illustrations, not actual fits.')
s('MaxEnt: the presence–background idea','''MaxEnt compares conditions at presences with those available in the background.

- It can combine simple and flexible predictor transformations.
- **Regularisation** penalises complexity to reduce overfitting.
- Background extent and recording bias still influence the result.
- It cannot estimate missed detections from presences alone.

Treat the output as **relative suitability** unless a stronger probability
interpretation is justified.''',H+', section 6.4.1; '+F+', section 8.3.4; '+M+', sections II–III.')
s('MaxEnt settings are modelling decisions','''- **Features:** permitted shapes, such as linear or curved responses.
- **Regularisation:** strength of the complexity penalty.
- **Background:** environments used for comparison.
- **Output scale:** alternative transformations of the fitted prediction.

Defaults are a starting point, not evidence of ecological validity.
Use the same spatial evaluation principles as for a GLM.''',M+', sections III.A–III.E; SEEC 1 MaxEnt; maxnet documentation.')
s('Evaluation asks a new question','''**Fitting:** can the model describe the records it was given?

**Evaluation:** does it predict useful patterns at locations it has not seen?

- Hold back data before selecting or tuning models.
- Keep duplicate and nearby dependent observations together.
- Match the test to the intended use: nearby gaps, new catchments, or another year.

Training AIC compares models; it does not demonstrate spatial transfer.''',H+', section 5.3 and chapter 7; '+F+', chapter 9; '+D+', performance.')
s('Random splits can make prediction look too easy',r('split','''style(c(1,2)); set.seed(22); x<-runif(90); y<-runif(90)
z<-sample(c(bl,rd),90,TRUE)
for(i in 1:2) {
 plot(x,y,pch=16,col=if(i==1)z else ifelse(x<.65,bl,rd),axes=FALSE,
 xlab='',ylab='',main=c('Random split','Spatial separation')[i])
 if(i==2) abline(v=.65,lty=2)
 legend('bottomleft',c('Training','Test'),col=c(bl,rd),pch=16,bty='n',cex=.8)
}''')+'''
Nearby sites share habitat, observers and animal movements.
A spatial test better represents prediction into a new area.''',F+', sections 6.8 and 9.2; '+H+', chapter 7; Roberts et al. (2017). Original schematic.')
s('One spatial split is only a first check','''Our practical withholds the eastern landscape, with a buffer.

For a real project:

- Choose blocks using ecological dependence and the prediction task.
- Repeat across several blocks or catchments.
- Tune settings inside the training data.
- Reserve independent field surveys for the strongest check.

Spatial separation cannot fix misidentification or shared sampling bias.''',F+', chapter 9; '+D+', external validation; Roberts et al. (2017). Explicit practical simplification.')
s('AUC: does the model rank records higher?','''Pick a withheld presence and background location at random.

**AUC** describes how often the presence receives the higher score
(ties count half).

- **0.5:** no ranking ability relative to this background.
- **1:** all withheld presences outrank all background locations.
- Below 0.5 is possible: reversed ranking.

With background, this is not a test against known absences.
AUC depends on the comparison region and does not measure calibration.''',H+', section 5.3; '+F+', sections 9.3–9.4; '+D+', performance (range clarified).')
s('Check more than a single score','''- Are withheld presences usually ranked higher?
- Are low-scoring presences concentrated in one tributary or data source?
- Are response curves plausible and supported by observations?
- Does performance persist under sensible background changes?

With reliable presence–absence data, also check **calibration**:
are sites predicted at 0.7 occupied about 70% of the time?

Presence–background scores do not supply that occupancy check.''',H+', section 5.3; '+F+', chapter 9; '+D+', interpretation.')
s('Thresholds turn a map into a decision',r('thresholds','''style(); x<-seq(0,100,length.out=100)
plot(x,plogis(-3+.06*x),type='l',lwd=3,col=bl,
 xlab='Riparian cover (%)',ylab='Illustrative score')
abline(h=c(.3,.6),col=c(grn,rd),lty=2,lwd=2)
legend('topleft',c('Lower cutoff: more sites','Higher cutoff: fewer sites'),
 col=c(grn,rd),lty=2,bty='n',cex=.85)''','fig.height=2.4')+'''
Lower cutoffs miss fewer known presences, but send teams to more sites.
The cutoff expresses a decision, not a biological range boundary.''',H+', section 5.3; '+F+', section 9.3; '+D+', omission/commission costs.')
s('Different errors have different consequences',r'''\small

| Error or outcome | Survey-planning consequence |
|:--|:--|
| Known presence below cutoff | A place of interest could be missed |
| Unoccupied site above cutoff | Survey effort might be wasted |
| Background above cutoff | Unknown: it might actually be occupied |

\normalsize
Choose the rule using training data and the objective; measure performance
on withheld data.

Do not report background sites as confirmed false positives.''',F+', chapter 9; '+H+', chapter 3 and section 5.3; '+D+', performance.')
s('Prediction beyond the data is extrapolation',r('novel','''style(); x<-seq(0,100,length.out=100)
plot(x,plogis(-3+.06*x),type='n',ylim=c(0,1),xlab='Cover (%)',ylab='Score')
rect(70,0,100,1,col='grey92',border=NA)
lines(x,plogis(-3+.06*x),col=bl,lwd=3)
lines(x[x>70],plogis(-3+.06*70-.1*(x[x>70]-70)),col=rd,lwd=2,lty=2)
rug(seq(5,70,length.out=25)); text(84,.15,'No training\ndata',cex=.9)''','fig.height=2.5')+'''
Both curves agree where we have data and diverge beyond it.
Novel **combinations** of familiar values can also be extrapolation.''',H+', section 6.5; '+F+', sections 9.2 and 10.2; SEEC 1 extrapolation; '+D+', Figure 13.3 inspiration, newly drawn.')
s('A map needs an uncertainty companion','''Uncertainty arises from records, predictors, model choice and transfer.

Useful companions include:

- Locations of training and evaluation records.
- Areas beyond the sampled environmental range.
- Differences among models or resampled datasets.
- Confidence intervals where the method provides them.

A model confidence interval does not include every source of error.''',F+', chapters 9–10; '+D+', section 13.2.3; SEEC 3 ensembles.')
s('Ensembles combine predictions','''An **ensemble** combines predictions from several fitted models.

- Agreement can reveal a stable pattern across those models.
- Disagreement reveals sensitivity to modelling choices.
- Evaluate the combined prediction, not only its components.
- Models sharing biased data can agree and still be wrong.

An ensemble spread is not automatically a 95% confidence interval.''',H+', section 6.5; SEEC 3 slides 8–9 and 19–25; '+F+', chapter 10.')
s('Projecting habitat change is not forecasting animals','''We can supply new environmental maps to an existing model.
This assumes the fitted relationships remain useful.

- Animals may not reach newly suitable rivers.
- Barriers, prey and persecution may also change.
- Future environments may lie outside the training range.
- Different scenarios can produce different maps.

A suitability change is not a measured population trend.''',F+', chapters 1 and 10; '+D+', section 13.3; SEEC 3 future projections.')
s('What a useful SDM report contains','''- Question, species, season, spatial unit and region.
- Record sources, verification and exclusions.
- Predictors, background and model settings.
- Spatial evaluation design, results and limitations.
- Continuous predictions, uncertainty and extrapolation flags.
- A field plan to test the interpretation.

Keep the data, code and decision log so the work can be repeated.''',F+', chapter 10; '+H+', workflow. Original checklist.')
s('Discuss: an impressive otter map','''A model has AUC = 0.95. Records all came from accessible bridges;
background covers every mountain slope in the district.

1. What might explain the high AUC?
2. What would river-only background change?
3. What field data would make the map more useful?

A high score is a reason to investigate the model, not to skip investigation.''',H+', chapters 2–3 and 7; SEEC 1–2. Original exercise; answers in notes/design_and_sources.md.')
s('Carry these ideas into the practical','''**Records + environmental maps + comparison region + model + evaluation.**

Every part affects the result.

- Background is not absence.
- Suitability is not detection-corrected site use or abundance.
- Spatial prediction needs spatial evaluation.
- A model directs fieldwork; fieldwork tests the model.

Next: a complete, simulated Central Asian otter workflow.''',H+', chapters 1–6; '+F+', chapter 10. Original synthesis.')
s('Reading and resources','''- Hijmans & Elith (2023). *Species Distribution Models*, chapters 1–6.
- Franklin (2009). *Mapping Species Distributions*, chapters 3–5, 9–10.
- Dormann (2011). *Modelling Species' Distributions*.
- Merow, Smith & Silander (2013). *A practical guide to MaxEnt*.
- SEEC toolbox talks: workflow, bias and ensembles.

QMD comments identify sources slide by slide.
The practical uses R, `terra` and a short `maxnet` example.''','Supplied PDFs; official terra and maxnet documentation.')
Path('01_sdm.qmd').write_text(header.replace('TITLE','Species Distribution Models')+setup.replace('PREFIX','01-sdm')+''.join(slides))
print('Theory content slides:',len(slides))
slides=[]
s('Today: from otter records to a survey map','''**Question:** where should a team look for additional otter evidence?

We will:

1. Adapt existing field records for a presence–background analysis.
2. Check locations, habitat layers and the comparison region.
3. Fit a GLM and a short MaxEnt example in R.
4. Evaluate withheld records and map suitability with limitations.

All observations, habitat layers and numerical results are **simulated**.
The landscape is schematic, not a map of actual Kyrgyz rivers.''',H+', chapters 1–6; proposed case studies.docx (otter selected). Original exercise.')
s('Start with the existing otter protocol',r'''\begin{columns}[c]
\begin{column}{0.58\textwidth}
The supplied protocol combines:

\begin{itemize}
\item Shoreline searches for tracks and spraints.
\item Cameras at likely exits, trails and feeding places.
\item Dates, locations and photo/video evidence.
\item Interviews with identification pictures.
\end{itemize}

These can provide candidate presence records.
\end{column}
\begin{column}{0.39\textwidth}
\includegraphics[width=\textwidth]{images/otter-protocol.jpg}

\scriptsize Illustration from the supplied protocol. Credit: A. Davletbakov.
\end{column}
\end{columns}''',P+'. Protocol image copied from the occupancy module; illustration, not a local detection.')
s('What the local review actually reports','''The review describes summer 2023 and winter 2024 work in Chon-Alai:

- More than 60 km and 100 km of shoreline searched, respectively.
- Cameras deployed in likely habitat for about three months.
- Interviews with 191 residents from 18 villages.
- **No confirmed otter or otter-sign detections** in those field surveys.

A local presence-based SDM cannot be fitted from zero confirmed presences.
Our exercise supplies hypothetical detections to learn the workflow.''','Review of national methodologies.docx, sections 7.1–7.3, reporting the July 2024 study (N8). This is a secondary account, not inspection of the original report.')
s('Keep the connection with occupancy clear','''The occupancy practical used **600 m shoreline sites**, riparian cover in percent,
and recent high-flow days affecting sign detection.

We retain those definitions in this simulated example:

- More cover increases the simulated probability of site use.
- Recent high flow reduces simulated sign detection.
- We standardise high-flow conditions for this idealised record collection.

Here we keep **presence locations**, not repeat-visit detection histories.
The SDM therefore cannot estimate detection-corrected site use.''','03_occupancy/02_occupancy_practical.qmd: beta0=-3, beta1=0.06; alpha0=1.5, alpha1=-0.86. Simulation adds a labelled hypothetical elevation effect; not a reuse of the occupancy dataset.')
s('Define the prediction target before collecting data','''**Target:** relative suitability among river-corridor cells in one hypothetical
southern Kyrgyz landscape, during an autumn survey period.

- 500 m environmental grid; a cell is not a 600 m shoreline transect.
- Each presence marks the location of verified evidence.
- The river corridor defines the comparison and prediction area.
- No inference about abundance, breeding pairs or permanent residence.

A real river study should consider reach-based predictors at a suitable scale.''',F+', chapters 4–5; '+H+', chapters 1 and 3. All sizes, season and extent are teaching choices.')
s('Add the information needed for an SDM','''Keep the current evidence and observation fields. Add or standardise:

- Record ID, survey/site ID and the actual sign location.
- GPS coordinates, CRS and location uncertainty.
- Date, season, search method and verification status.
- Route, effort and conditions, including negative searches.
- Mapped habitat values throughout the prediction region.

Keep uncertain reports for follow-up; do not turn them into absences.''',P+'; '+H+', chapter 2; '+F+', chapter 4. These are proposed additions, not claimed existing fields.')
s('Collect records beyond the easiest places','''A new survey should cover tributaries, cover levels and elevations, including
places without earlier reports.

- Choose representative sections before choosing travel routes.
- Search consistently; record access failures and actual effort.
- Verify signs using photographs and expert review or cameras.
- Keep interviews separate until identification and location are credible.

Targeted cameras are useful for confirmation, but their locations are not a
representative sample of habitat.''',P+'; '+F+', section 4.4; '+H+', section 2.7.')
s('What we simplify for the teaching analysis','''- All retained records are verified signs in one autumn period.
- Recording effort and sign-detection conditions are standardised.
- Environmental maps are complete and aligned.
- Elevation has an additional **hypothetical** curved effect.
- We fit two predictors and use one spatial test split.

Real data will require more work on observation bias, environmental coverage
and independent validation. More background points cannot replace presences.''',H+', chapters 2–5; '+F+', chapter 10. Simulation assumptions in code/simulate_sdm_data.R.')
s('Open the supplied exercise','''Set the R working directory to `04_sdms`.

```r
library(terra)
library(maxnet)
source("code/helpers.R")
```

- `data/`: simulated records, predictor raster and river mask.
- `code/sdm_practical.R`: the complete executable walkthrough.
- `code/simulate_sdm_data.R`: regenerates the teaching inputs.
- `output/`: exported results and metadata.

Packages must be installed before class; the exercise needs no live downloads.''',H+', R workflow; terra and maxnet official documentation. Files are original teaching resources.')
s('Read records and keep their provenance',r('read-records','''raw <- read.csv("data/otter_records_raw.csv")
head(raw[, c("record_id","longitude","latitude",
             "verified","uncertainty_m")], 3)
''','echo=TRUE')+'''
There are `r nrow(raw)` rows, including deliberately introduced errors and duplicates.
Every row has `synthetic = TRUE`.

Never overwrite the raw file while cleaning.''',H+', sections 2.2–2.4. Original dataset.')
s('Apply explicit record-quality rules',r('quality','''keep <- with(raw, verified & year == 2025 &
  season == "autumn" & uncertainty_m <= 100 &
  !is.na(longitude) & !is.na(latitude))
records <- raw[keep, ]
write.csv(raw[!keep, ], "output/quality_exclusions.csv",
          row.names=FALSE)
''','echo=TRUE')+'''
These teaching rules retain `r nrow(records)` rows initially.
The 100 m uncertainty limit is an exercise choice, not a universal standard.
A coordinate can pass these checks and still be in the wrong place.''',H+', sections 2.3–2.6; '+F+', chapter 4. Season/year/uncertainty rules predeclared for this simulation.')
s('Load the environmental layers',r('rasters','''env <- rast("data/environment.tif")
river <- rast("data/river_mask.tif")
names(env)
res(env)
stopifnot(compareGeom(env, river))
''','echo=TRUE')+'''
`cover`: percent riparian cover; `elev_km`: elevation in kilometres;
`temperature`: a correlated teaching predictor in degrees C.

The mask is 1 in river-corridor cells and missing elsewhere.
All layers use UTM zone 43N, metres (EPSG:32643).''',H+', section 4.1; terra rast/compareGeom documentation. All environmental values synthetic.')
s('Transform the points, then inspect the overlay',r('project','''points_ll <- vect(records,
  geom=c("longitude","latitude"), crs="EPSG:4326")
points_utm <- project(points_ll, crs(env))
inside <- !is.na(extract(river, points_utm)[,2])
write.csv(records[!inside, ], "output/outside_mask.csv",
          row.names=FALSE)
records <- records[inside, ]
points_utm <- points_utm[inside, ]
''','echo=TRUE')+'''
Longitude comes before latitude. `project()` transforms coordinates.
`r sum(!inside)` record(s) fall outside the mask and are logged for review.
Do not automatically snap a questionable real record to the nearest river.''',H+', sections 2.5 and 4.1; terra vect/project/extract documentation.')
s('Collapse repeat records within a map cell',r('dedup','''records$cell <- cellFromXY(env, crds(points_utm))
one_per_cell <- !duplicated(records$cell)
write.csv(records[!one_per_cell, ],
          "output/duplicate_cells.csv", row.names=FALSE)
records <- records[one_per_cell, ]
pres <- points_utm[one_per_cell, ]
''','echo=TRUE')+'''
We retain `r nrow(records)` presence cells from `r sum(inside)` valid records.
Repeated signs in one cell do not provide independent habitat information.

This is spatial aggregation for this SDM. Preserve the original repeat visits
for occupancy analysis; do not apply this rule to detection histories.''',H+', sections 2.4 and 2.7; local occupancy data distinction.')
s('Map the retained evidence',r('clean-map','''map_plot(river,"Verified presence cells (simulated)",pres)
''')+'''
Look for isolated errors, dense clusters and entire unsampled branches.
Our schematic locations are artificial; a real overlay needs verified hydrography.

The mask excludes other habitat types from our stated prediction target.
It does not establish that otters cannot use lakes or areas outside it.''',H+', chapter 2; '+F+', chapter 4. Original schematic.')
s('Choose background from the river corridor',r('background','''set.seed(410)
bg <- spatSample(river, size=600, method="random",
  na.rm=TRUE, as.points=TRUE, values=FALSE)
nrow(bg)
''','echo=TRUE')+'''
Background samples available river environments, including some recorded cells.
We do **not** remove those cells or label background as true absence.

Uniform sampling is suitable for our simulated uniform recording effort;
real targeted records would need a defensible bias strategy.''',H+', chapter 3; '+M+', section III.A and III.D; terra spatSample documentation.')
s('Compare records with available environments',r('background-map','''map_plot(river,"Red: presences; blue: background")
points(bg,pch=16,col=adjustcolor(bl,.45),cex=.4)
points(pres,pch=16,col=rd,cex=.55)
''')+'''
Both sets lie within the same river mask.
Background represents available conditions, not an additional field survey.''',H+', chapter 3. Original simulation.')
s('Extract predictor values at both sets of locations',r('extract','''p <- extract(env, pres, ID=FALSE)
b <- extract(env, bg, ID=FALSE)
p$pb <- 1; b$pb <- 0
p$x <- crds(pres)[,1]; b$x <- crds(bg)[,1]
p$y <- crds(pres)[,2]; b$y <- crds(bg)[,2]
dat <- rbind(p,b)
stopifnot(all(complete.cases(dat)))
''','echo=TRUE')+'''
`ID=FALSE` prevents an extraction row number becoming a predictor.
`pb=0` means background. Missing habitat values must be investigated.''',H+', section 4.2; terra extract documentation.')
s('The model table',r('table','''knitr::kable(head(dat[,c("pb","cover","elev_km")],4),
 digits=2,format="latex",booktabs=TRUE)
''')+'''
Each row is either a verified presence or a background location.

- Response: `pb`.
- Candidate predictors: `cover`, `elev_km`.
- Coordinates: used to split the data geographically.

Do not use `pb ~ .`: that would silently include coordinates and other fields.''',H+', sections 4.2 and 5.1. Deliberate explicit formula instead of blanket inclusion.')
s('Reserve a spatial test before fitting',r('holdout','''train <- subset(dat, x < 329000)
test <- subset(dat, x >= 330000)
# 329000 <= x < 330000 is a 1 km buffer.
rbind(training=table(train$pb),test=table(test$pb))
stopifnot(all(c(0,1) %in% train$pb),
          all(c(0,1) %in% test$pb))
''','echo=TRUE')+'''
Both presences and background are split. The same cell cannot enter both sets.
The buffer is illustrative; real separation must reflect spatial dependence.''',F+', chapters 6 and 9; '+H+', chapter 7; Roberts et al. (2017). Single predeclared split; not a validated otter spacing rule.')
s('See what the test represents',r('holdout-map','''map_plot(river,"Western training region; eastern test region")
rect(329000,4370000,330000,4400000,col=adjustcolor('grey40',.4),border=NA)
points(train$x,train$y,pch=16,col=bl,cex=.4)
points(test$x,test$y,pch=16,col=rd,cex=.4)
abline(v=c(329000,330000),lty=2)
''')+'''
This tests transfer to an eastern block of the same artificial landscape.
It does not test another season, another country, or correction of recording bias.''',F+', chapter 9; '+H+', chapter 7. Original split diagram.')
s('Check predictors in the training data',r('cor','''round(cor(train[,c("cover","elev_km","temperature")]),2)
''','echo=TRUE')+'''
Elevation and temperature contain almost the same information here.
We retain **elevation**, as planned, and leave temperature out.

Use ecological reasoning and data quality as well as correlation.
Do not change predictor choices repeatedly after looking at test performance.''',D+', collinearity; '+H+', section 4.2; '+F+', chapter 5.')
s('Fit a simple starting model',r('linear','''m_linear <- glm(pb ~ cover + elev_km,
  family=binomial(), data=train)
stopifnot(m_linear$converged)
''','echo=TRUE')+'''
- `glm()` fits a generalised linear model.
- `binomial()` selects logistic regression for the 0/1 response.
- `data=train` protects the withheld records.

The fitted value distinguishes presence rows from background rows.
It is **not detection-corrected occupancy**.''',H+', section 6.3.1; '+F+', section 6.3; R stats::glm documentation.')
s('Add one ecologically motivated curve',r('quadratic','''m_curve <- glm(pb ~ cover + elev_km + I(elev_km^2),
  family=binomial(), data=train)
stopifnot(m_curve$converged)
AIC(m_linear, m_curve)
''','echo=TRUE')+'''
These models use exactly the same rows and background sample.
Lower AIC indicates relative support, not proof of spatial prediction.

We predeclared the curved model for the worked evaluation; both candidates
remain available for sensitivity checks. Here, AIC gives little support for
the extra curvature; a simpler model remains a reasonable choice.''',H+', sections 5.1 and 6.3; '+D+', model formulation/simplification. Predeclared main model avoids test-based tuning.')
s('Inspect the fitted model',r('coefficients','''knitr::kable(coef(summary(m_curve))[,1:2],digits=3,
 col.names=c("Estimate","SE"),format="latex",booktabs=TRUE)
''')+'''
Coefficients describe the model's link scale, not percentage-point changes.
Interpret elevation using its combined linear and squared terms.

Check convergence, extreme estimates and warnings. A fitted model is not
necessarily an adequate model; next inspect its predictions.''',H+', sections 5.1 and 5.3; '+D+', interpretation. No coefficient significance used as ecological proof.')
s('Predict for new environmental conditions',r('predict-sites','''new_sites <- data.frame(cover=c(20,50,80),
                        elev_km=c(2.5,2.5,2.5))
new_sites$score <- predict(m_curve, new_sites,
                           type="response")
round(new_sites,3)
''','echo=TRUE')+'''
`type="response"` returns 0–1 scores; the default is on the link scale.
New data must have matching names and units.

Compare scores within this fitted analysis; do not interpret them as the
probability an otter occupies the river section.''',H+', section 5.2; R stats::predict.glm documentation.')
s('Plot the cover response',r('cover-curve-code','''curve_data <- data.frame(
  cover=seq(min(train$cover),max(train$cover),length.out=100),
  elev_km=median(train$elev_km))
pr <- predict(m_curve, curve_data, type="link", se.fit=TRUE)
curve_data$score <- plogis(pr$fit)
curve_data$low <- plogis(pr$fit-1.96*pr$se.fit)
curve_data$high <- plogis(pr$fit+1.96*pr$se.fit)
''','echo=TRUE')+'''
Vary cover while holding elevation fixed. Transform link-scale intervals back
to 0–1 so their limits remain valid scores.''',D+', section 13.2.3 and Figure 13.3; '+H+', section 5.2. Approximate conditional Wald interval.')
s('Read the curve together with its support',r('cover-curve','''style(); z<-curve_data
plot(z$cover,z$score,type='n',ylim=range(z$low,z$high),
 xlab='Riparian cover (%)',ylab='Presence-background score')
polygon(c(z$cover,rev(z$cover)),c(z$low,rev(z$high)),
 col=adjustcolor(bl,.2),border=NA)
lines(z$cover,z$score,col=bl,lwd=3)
rug(train$cover[train$pb==1],col=rd)
''')+'''
The curve is conditional on median elevation. Red ticks show training presences.
The band is an approximate 95% interval **conditional on this model and sample**;
it does not include missed-sign bias or all spatial dependence.''',D+', section 13.2.3; '+F+', chapter 9. Original fitted simulation.')
s('Inspect the elevation response too',r('elevation-curve','''e <- data.frame(cover=median(train$cover),
 elev_km=seq(min(train$elev_km),max(train$elev_km),length.out=100))
e$score <- predict(m_curve,e,type="response")
style(); plot(e$elev_km,e$score,type="l",lwd=3,col=bl,
 xlab="Elevation (km)",ylab="Presence-background score")
rug(train$elev_km[train$pb==1],col=rd)
''')+'''
Read the shape over the sampled range. A model term that permits a hump
does not guarantee a well-supported optimum.

This added elevation relationship is a simulation assumption, not a result
about Kyrgyz otters.''',H+', section 5.2; '+D+', interpretation; code/simulate_sdm_data.R.')
s('Predict the withheld data',r('test-predict','''test$score <- predict(m_curve,test,type="response")
p_test <- test$score[test$pb==1]
b_test <- test$score[test$pb==0]
auc_test <- auc_pb(p_test,b_test)
round(auc_test,3)
''','echo=TRUE')+'''
AUC compares `r length(p_test)` withheld presence cells with
`r length(b_test)` background locations in the eastern block.
The helper counts pairwise rankings, with half credit for ties.''',H+', section 5.3 (rank-based AUC); '+F+', chapter 9. Helper in code/helpers.R.')
s('Inspect discrimination visually',r('scores','''style(); boxplot(list(Background=b_test,Presence=p_test),
 col=c('grey80',bl),ylab='Presence-background score',
 main=paste('Withheld eastern block: AUC =',round(auc_test,2)))
''')+'''
Overlap means some presences receive low scores and some background locations
receive high scores. Background may contain otters.

The evaluation supports only ranking under this test design; it does not
establish occupancy probabilities or unbiased habitat effects.''',H+', section 5.3; '+F+', chapter 9. Original fitted results.')
s('Choose a survey cutoff without using the test',r('cutoff','''train_score <- predict(m_curve,train,type="response")
cutoff <- unname(quantile(train_score[train$pb==1],0.10))
omission <- mean(p_test < cutoff)
bg_selected <- mean(b_test >= cutoff)
round(c(cutoff=cutoff, test_omission=omission,
        background_selected=bg_selected),3)
''','echo=TRUE')+'''
The tenth-percentile rule retains about 90% of training presences.
On the withheld data it misses **`r round(100*omission)`%** of presences.

Background selected is a measure of survey scope, **not false-positive rate**.''',H+', section 5.3; '+F+', section 9.3; '+M+', threshold discussion. Illustrative rule chosen before test inspection.')
s('Apply the model to every river cell',r('map-predict','''predictors <- mask(env[[c("cover","elev_km")]],river)
score_map <- predict(predictors,m_curve,
  type="response",na.rm=TRUE)
names(score_map) <- "presence_background_score"
''','echo=TRUE')+'''
`terra::predict()` applies the fitted relationship cell by cell.
Predictor names match the model formula; values outside the river mask stay missing.

We map the **evaluated training model**, keeping the same score scale and cutoff.''',H+', sections 5.2 and 6.3; terra predict/mask documentation.')
s('Read the continuous suitability map',r('score-map','''map_plot(score_map,"Relative suitability score (simulated)",pres)
''')+'''
Darker river cells have higher scores under this fitted model.
Dots are supplied records, not new confirmations.

The map ranks environments within the chosen corridor. It does not show
numbers of animals or verified occupied river sections.''',H+', section 5.2; '+F+', chapter 10; original simulation.')
s('Flag values outside the training range',r('novelty-code','''outside <- predictors[[1]] < min(train$cover) |
           predictors[[1]] > max(train$cover) |
           predictors[[2]] < min(train$elev_km) |
           predictors[[2]] > max(train$elev_km)
flagged <- global(outside,"sum",na.rm=TRUE)[1,1]
flagged
''','echo=TRUE')+'''
This simple screen flags at least one predictor outside its training range.
It cannot detect every novel **combination** of values within those ranges.
More complete environmental-overlap checks are needed for major transfers.''','SEEC 1 extrapolation/MESS; '+H+', section 6.5; '+F+', chapters 9–10. Deliberately limited univariate range screen.')
s('Combine priorities with the extrapolation flag',r('priority-map','''priority <- score_map >= cutoff
priority[outside == 1] <- NA
map_plot(priority,"Above cutoff, excluding range extrapolation")
''')+'''
Use selected cells as candidates for additional surveys.
Keep the continuous map and the separate extrapolation layer.

Blank cells can mean outside the river mask or flagged extrapolation.
Below-cutoff cells are not confirmed absences.''',H+', section 5.3; '+F+', chapter 10. Original decision layer, not an inferred range boundary.')
s('How much does the model choice matter?',r('sensitivity','''linear_map <- predict(predictors,m_linear,
                      type="response",na.rm=TRUE)
difference <- score_map-linear_map
map_plot(difference,"Curved minus linear model score")
''')+'''
Differences show sensitivity to one modelling decision.
They are not a confidence interval and do not identify which model is correct.

Also test record filtering, plausible extents and background choices.''',H+', section 6.5; SEEC 3 ensemble/uncertainty; '+F+', chapter 10.')
s('A short MaxEnt comparison in R',r('maxnet-fit','''library(maxnet)
xvars <- c("cover","elev_km")
mx <- maxnet(train$pb,train[,xvars],
  f=maxnet.formula(train$pb,train[,xvars],classes="lq"),
  regmult=1)
''','echo=TRUE')+'''
`lq` allows linear and quadratic features; `regmult` controls regularisation.
This uses the same training data, predictors and background as the GLM.
These settings are a teaching starting point, not locally validated settings.''',H+', section 6.4.1; '+M+', features/regularisation; official maxnet documentation. R implementation needs no Java.')
s('Evaluate MaxEnt on the same withheld block',r('maxnet-test','''mx_test <- as.numeric(predict(mx,test[,xvars],
                              type="link",clamp=FALSE))
mx_auc <- auc_pb(mx_test[test$pb==1],mx_test[test$pb==0])
round(c(GLM=auc_test,MaxEnt=mx_auc),3)
''','echo=TRUE')+'''
AUC needs rankings, so a link-scale prediction is sufficient.
Do not compare the numerical GLM and MaxEnt scores as equivalent probabilities.

Tuning MaxEnt repeatedly on this block would make it tuning data;
reserve another test or use nested spatial validation.''',H+', section 5.3; '+M+', model complexity/output scale; maxnet predict documentation.')
s('Map MaxEnt on a clearly labelled relative scale',r('maxnet-map','''mx_link <- predict(predictors,mx,type="link",
                   clamp=FALSE,na.rm=TRUE)
ref <- max(as.numeric(predict(mx,train[,xvars],
                             type="link",clamp=FALSE)))
mx_relative <- exp(mx_link-ref)
map_plot(mx_relative,"MaxEnt relative index (simulated)")
''')+'''
This index is relative to the highest training score; values elsewhere may exceed 1.
It is **not occupancy probability**. Check environmental novelty as for the GLM.''',M+', section II and output interpretations; maxnet predict and terra predict documentation. Explicit common reference avoids automatic probability interpretation.')
s('Changing the background changes the score',r('background-sensitivity','''set.seed(98)
small_bg <- train[train$pb==0, ]
small_bg <- small_bg[sample(nrow(small_bg),floor(nrow(small_bg)/2)), ]
smaller <- rbind(train[train$pb==1, ],small_bg)
m_half <- glm(formula(m_curve),binomial(),data=smaller)
round(cbind(original=new_sites$score,
  half_background=predict(m_half,new_sites,type="response")),3)
''','echo=TRUE')+'''
The same habitats get different fitted scores when the record/background ratio changes.
Keep the background definition and sampling scheme with the map.
Never sum these scores to estimate occupied sites.''',H+', chapter 3 and section 6.3; '+F+', section 8.3. Original sensitivity exercise; not a claim that only the intercept changes in finite samples.')
s('Export results with enough information to interpret them',r('export','''writeRaster(score_map,"output/glm_score.tif",overwrite=TRUE)
writeRaster(outside,"output/extrapolation.tif",overwrite=TRUE)
writeRaster(priority,"output/survey_priority.tif",overwrite=TRUE)
writeRaster(mx_relative,"output/maxent_relative.tif",overwrite=TRUE)
saveRDS(m_curve,"output/glm_model.rds")
write.csv(test,"output/heldout_predictions.csv",row.names=FALSE)
writeLines(capture.output(sessionInfo()),"output/sessionInfo.txt")
''','echo=TRUE')+'''
Include the simulation label, CRS, units, date window, background definition,
model settings, validation and cutoff in the report.''',F+', chapter 10; '+H+', reproducible workflow; terra writeRaster documentation.')
s('Report the result, not just the picture','''**Simulated result:** the predeclared GLM achieved held-out presence–background
AUC **`r round(auc_test,2)`** in the eastern block.
The training-derived cutoff omitted **`r round(100*omission)`%** of test presences.

This is **weak discrimination**, with only `r length(p_test)` test presences.
The map is a candidate for field testing, not a validated survey-allocation tool.

It does not establish local otter distribution, occupancy, abundance, or trends.
The single split, simplified habitat and uniform effort limit interpretation.''',H+', section 5.3; '+F+', chapters 9–10. Inline results computed from the simulation, not hand-entered.')
s('Use the map to design the next field check','''- Sample across high, intermediate and low predicted scores.
- Spread validation sections across tributaries and access conditions.
- Use consistent shoreline searches and verify evidence.
- Keep repeat visits when detection-corrected site use is the objective.
- Record effort, recent flow, negative searches and access failures.

Only surveying high-score sites cannot adequately test the map.
Do not interpret a single negative search as a false-positive prediction.''',P+'; '+F+', sections 4.4 and 9.2; occupancy-module survey definitions.')
s('Return to a real monitoring programme','''Before replacing the simulated files:

- Confirm enough verified, sufficiently precise presence locations exist.
- Define connected river reaches and a defensible comparison region.
- Prepare habitat layers that describe riparian conditions at a useful scale.
- Assess targeted recording and sign-detection bias.
- Use several spatial folds and an independent validation survey.

After choices are locked, a final model may use all data. Its validation evidence
still comes from the withheld predictions, not its fit to the full dataset.''',F+', chapter 10; '+H+', chapters 2–5; '+P+'. No universal sample-size threshold asserted.')
s('Now try for yourself','''**A. Habitat shape:** compare the linear and curved models on the same held-out
block. Inspect both response curves as well as AUC.

**B. Survey scope:** change the training-presence quantile from 0.10 to 0.20.
Compare held-out omission and the fraction of background selected.

**C. Discuss:** if real signs are mostly found near bridges, is uniform river
background still a defensible comparison?

Use `code/exercises.R` for runnable examples and expected interpretation.
Keep these explorations separate from claims of independent validation.''',H+', chapters 3, 5 and 6; '+F+', chapter 9. Original exercises and answer guidance.')
extra=r'''```{r local-library, include=FALSE}
# A local maxnet install is supplied for validation on the author's machine.
# On another machine install.packages(c("terra","maxnet","knitr")) once.
if(dir.exists("code/R-library"))
 .libPaths(c(normalizePath("code/R-library"),.libPaths()))
dir.create("output",showWarnings=FALSE)
```

'''
Path('02_sdm_practical.qmd').write_text(header.replace('TITLE','Species Distribution Models -- Practical')+setup.replace('PREFIX','02-sdm')+extra+''.join(slides))
print('Practical content slides:',len(slides))
