# Questions for the assessment authors

Draft message. Recipients differ by assessment: questions 1, 2 and 4 are for
SPC OFP stock assessment; question 3 concerns the two Stock Synthesis
assessments, so oceanic whitetip should go to Dragonfly Data Science
(Philipp Neubauer, Kath Large) and swordfish to SPC OFP (Jemery Day).

---

Subject: Publishing stock assessment model outputs on PDH.Stat, five questions

We are preparing to publish the model output time series from six diagnostic
assessments on PDH.Stat, drawing directly from the `ofp-sam-*-diagnostic`
repositories on GitHub: yellowfin 2023, bigeye 2023, albacore 2024, skipjack
2025, oceanic whitetip 2025 and swordfish 2025. The data will sit in an existing
dataflow, `DF_SAM_CATCH`, which already carries the 2023 and 2024 tuna
assessments.

Alongside the numbers we want to publish proper documentation of where they came
from and how they should be read. Five things we cannot answer from the
repositories or the assessment reports alone.

**1. Under what licence may we publish these outputs, and how should each
assessment be attributed?**

None of the six repositories carries a licence file, and GitHub reports no
licence for any of them. We cannot state terms of reuse for a public dataset
without this. If there is a standard SPC or WCPFC position for stock assessment
outputs, that would settle all six at once.

On attribution, we plan to credit each assessment by its report author list, and
to note that the oceanic whitetip assessment was produced by Dragonfly Data
Science under WCPFC funding with SPC providing the data, and that the swordfish
conditional age-at-length data are CSIRO otolith readings provided by Jess
Farley. Please correct us if that is not how you would like it stated.

**2. In the two Stock Synthesis assessments, is sex index 1 female and sex index 2
male?**

The outputs are sex-disaggregated, but neither report states which numeric index
is which, and the oceanic whitetip report does not describe sex structure at all.
We have inferred the mapping from `biology.csv`, where sex 1 carries a non-zero
maturity ogive and sex 2 is identically zero in both assessments, and for
swordfish sex 1 also reaches a larger maximum length. We are confident, but we
would rather have it confirmed than inferred: if we have it backwards, every
sex-disaggregated series we publish is silently inverted, and nothing downstream
would reveal it.

**3. What are the units of numbers at age in the Stock Synthesis outputs?**

`natage.csv` reports `N` by sex and age, but neither report states a unit for it.
We have assumed thousands of individuals, which is the Stock Synthesis convention
and is consistent with the magnitudes, and we currently attach a note to that
effect on every affected observation. MULTIFAN-CL reports individuals, so if our
assumption is wrong the two software families are out by a factor of a thousand
against each other and cross-species comparison of numbers at age would be
misleading.

**4. Have we characterised the diagnostic model correctly?**

We want to be explicit that these are diagnostic model outputs, and that the
uncertainty grid or model ensemble, not the diagnostic run, is the basis for
management advice. We also note that the ensembles do not carry full time series,
since estimation uncertainty is computed only for the key reference point
quantities, so the diagnostic model is the only source of complete series.

Our intended wording is that a user should not derive stock status from these
series, and that a depletion value here will not match a published stock status
figure. Does that read correctly to you, and is there anything you would add or
put differently?

**5. Are there caveats we should carry that are not in the reports?**

We have taken caveats from the reports themselves, including the swordfish
retrospective diagnostics and the statement that population scale is not well
determined, the yellowfin regional biomass allocation, and the reduced
reliability of recruitment estimates at the ends of the series. If there is
anything you would not want published without a caveat, or any series you would
prefer we omit, we would rather hear it now than after loading.

**Two smaller points, for information rather than decision.**

The March 2025 column rename in the TAF outputs (`ssb` to `sb` in `biomass.csv`,
`t` to `catch` in `catch.csv`) has been applied to the 2023 repositories but not
to skipjack 2025, which still publishes the earlier names. Our reader accepts
both, so nothing is broken, but you may want to know they have diverged.

The yellowfin report's text gives 41 fisheries while its Table 1 lists 37 for the
five-region model; the outputs contain 37, so we have followed the table.

---

## Notes for us, not to be sent

- The question about which single date `DATA_SOURCE_DATE` should carry has been
  dropped. Reports attach to partial keys, so each assessment carries its own
  date and no choice is needed.
- Whether the diagnostic-versus-ensemble caveat also belongs in the dataflow
  description rather than only in the metadata panel is a PDH.Stat editorial
  decision, not one for the authors. Question 4 asks them only to confirm the
  characterisation is accurate.
- If the answer to question 3 confirms thousands, the note still moves out of the
  `COMMENT` data attribute and into referential metadata keyed on `SPECIES` and
  `INDICATOR`; that is independent of the answer.
