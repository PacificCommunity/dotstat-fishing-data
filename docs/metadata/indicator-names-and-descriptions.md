# CL_SAM_INDICATORS: proposed names and descriptions

Prepared in response to the review of the press release, specifically the point
that "catch" could be read as official logbook-derived catch statistics when it
is a stock assessment model output.

## What changes

**One name changes.** `catch` gains a clarifier. Every other name is unchanged.

**Thirteen descriptions are added.** The codelist currently publishes no
descriptions at all: `CL_SAM_INDICATORS+SPC+2.0.xml` contains zero
`com:Description` elements, because the generator only ever emitted `com:Name`.
The `description` column that already exists in `src/codelists.R` was never
written out. That is fixed, so the text below is generated rather than pasted.

Adding descriptions and changing a label are both additive. `isFinal="false"`
permits them in place, so no version bump is needed and 2.0 stays 2.0.

**French needs review.** The French below follows the register already used in
the codelist (`Biomasse feconde`, `Taux d'epuisement`, `Mortalite par peche`),
but it is new text and a French-speaking fisheries reader should check it before
upload.

## The table

| Code | Name (EN) | Name (FR) |
| --- | --- | --- |
| `catch` | **Catch (model estimate)** | **Prise (estimation du modele)** |

That is the only name change. Descriptions for all thirteen:

### catch

> **EN:** Catch as estimated by the stock assessment model. These are model
> outputs and can differ from the official catch statistics compiled from
> logbooks, which are published by WCPFC at https://www.wcpfc.int/scientific-data

> **FR:** Prise estimee par le modele d'evaluation des stocks. Il s'agit de
> resultats de modelisation, qui peuvent differer des statistiques officielles
> de capture etablies a partir des livres de bord et publiees par la WCPFC a
> l'adresse https://www.wcpfc.int/scientific-data

### sb, Spawning biomass

> **EN:** Model-estimated biomass of individuals capable of reproduction.

> **FR:** Biomasse des individus capables de se reproduire, estimee par le
> modele.

### tb, Total biomass

> **EN:** Model-estimated biomass of the whole population, all ages and both
> sexes.

> **FR:** Biomasse de l'ensemble de la population, tous ages et les deux sexes,
> estimee par le modele.

### sbf0, Spawning biomass in the absence of fishing

> **EN:** Spawning biomass the model estimates for the same year had the stock
> never been fished. This baseline moves from year to year with recruitment.

> **FR:** Biomasse feconde estimee par le modele pour la meme annee en l'absence
> de toute peche. Cette reference varie d'une annee a l'autre selon le
> recrutement.

### obs, Observed catch rate

> **EN:** Observed CPUE index, catch per unit of fishing effort, as supplied to
> the model. Each value carries a standard error in ERROR_VAL.

> **FR:** Indice de CPUE observe, capture par unite d'effort de peche, tel que
> fourni au modele. Chaque valeur est accompagnee d'une erreur type dans
> ERROR_VAL.

### pred, Predicted catch rate

> **EN:** Model-predicted CPUE index, catch per unit of fishing effort. The
> model's fit to the observed index.

> **FR:** Indice de CPUE predit par le modele, capture par unite d'effort de
> peche. Ajustement du modele a l'indice observe.

### f, Fishing mortality

> **EN:** Model-estimated instantaneous fishing mortality rate. A rate rather
> than a quantity, so it is never summed across sexes, areas or fisheries.

> **FR:** Taux instantane de mortalite par peche estime par le modele. S'agissant
> d'un taux et non d'une quantite, il n'est jamais additionne entre sexes, zones
> ou pecheries.

### n, Numbers at age

> **EN:** Model-estimated number of individuals by age class, in individuals.
> Stock Synthesis assessments report thousands and are converted on ingestion.

> **FR:** Nombre d'individus par classe d'age estime par le modele, exprime en
> individus. Les evaluations Stock Synthesis les declarent en milliers et sont
> converties lors de l'integration.

### rec, Recruitment

> **EN:** Model-estimated number of individuals entering the population each
> period, at the youngest age the model tracks.

> **FR:** Nombre d'individus entrant dans la population a chaque periode, au plus
> jeune age suivi par le modele, estime par le modele.

### dep, Depletion ratio sb/sbf0

> **EN:** Spawning biomass relative to the spawning biomass estimated for the
> same year with no fishing. The denominator moves from year to year with
> recruitment. Not comparable with dep_sb0.

> **FR:** Biomasse feconde rapportee a la biomasse feconde estimee pour la meme
> annee en l'absence de peche. Le denominateur varie d'une annee a l'autre selon
> le recrutement. Non comparable a dep_sb0.

### dep_sb0, Depletion ratio sb/sb0

> **EN:** Spawning biomass relative to the static unfished equilibrium, a
> constant baseline. Measured differently from dep, whose baseline moves year to
> year, and the two must not be compared.

> **FR:** Biomasse feconde rapportee a l'equilibre statique en l'absence de
> peche, reference constante. Mesure differente de dep, dont la reference varie
> d'une annee a l'autre; les deux ne doivent pas etre comparees.

### sb_sbmsy, Spawning biomass relative to SBmsy

> **EN:** Spawning biomass relative to the spawning biomass that would support
> maximum sustainable yield.

> **FR:** Biomasse feconde rapportee a la biomasse feconde permettant le
> rendement maximal durable.

### f_fmsy, Fishing mortality relative to Fmsy

> **EN:** Fishing mortality relative to the fishing mortality that would produce
> maximum sustainable yield.

> **FR:** Mortalite par peche rapportee a la mortalite par peche produisant le
> rendement maximal durable.

## If you insert by hand

In `structs/sdmx/CL_SAM_INDICATORS+SPC+2.0.xml`, `com:Description` goes directly
after the two `com:Name` elements, inside the same `str:Code`. SDMX-ML 2.1
requires that order: annotations, then names, then descriptions.

```xml
<str:Code id="catch">
  <com:Annotations>
    <com:Annotation>
      <com:AnnotationType>ORDER</com:AnnotationType>
      <com:AnnotationText xml:lang="en">40</com:AnnotationText>
      <com:AnnotationText xml:lang="fr">40</com:AnnotationText>
    </com:Annotation>
  </com:Annotations>
  <com:Name xml:lang="en">Catch (model estimate)</com:Name>
  <com:Name xml:lang="fr">Prise (estimation du modele)</com:Name>
  <com:Description xml:lang="en">Catch as estimated by the stock assessment model. These are model outputs and can differ from the official catch statistics compiled from logbooks, which are published by WCPFC at https://www.wcpfc.int/scientific-data</com:Description>
  <com:Description xml:lang="fr">Prise estimee par le modele d'evaluation des stocks. Il s'agit de resultats de modelisation, qui peuvent differer des statistiques officielles de capture etablies a partir des livres de bord et publiees par la WCPFC a l'adresse https://www.wcpfc.int/scientific-data</com:Description>
</str:Code>
```

Running `Rscript src/data.R` regenerates the file with all of this in place, so
hand editing is only needed if you want to upload before touching the pipeline.

Upload with the usual structure call. A codelist upload replaces the artefact
rather than merging, so send the whole file, and check that both languages
survive:

```
POST {api}/structure    body = the XML bytes, Authorization: Bearer <token>
```
