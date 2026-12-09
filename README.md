# WorldDisgust: Lay Beliefs about Disease Detection

Data, analysis code, and materials. Mirrored from the OSF project at <https://osf.io/dxb4t>.

## Citation

Ackerman, J. M., Samore, T., Fessler, D. M. T., Kupfer, T. R., … Shastry, M., … & Zezelj, I. (2025). I see sick people: Beliefs about sensory detection of infectious disease are largely consistent across cultures. *Brain, Behavior, and Immunity, 128*, 737–750. https://doi.org/10.1016/j.bbi.2025.04.020

## Summary

Data and analysis code for a cross-cultural study of lay beliefs about which senses (sight, smell, sound, touch, taste) people rely on to tell whether others are sick with an infectious disease. The data cover tens of thousands of responses collected across many countries as part of the WorldDisgust project.

## Contents

```
WorldDisgust - Lay Beliefs - Translation Deviations.docx
Data and Analysis Code/
  2F Country Distance 1pml adj.xlsx
  world-disgust_lay-beliefs_analysis_main_text_results.R
  world-disgust_lay-beliefs_analysis_supplement_results.R
  world-disgust_lay-beliefs_data.csv
  world-disgust_lay-beliefs_functions-and-objects.R
  world-disgust_lay-beliefs_processing.R
```

`WorldDisgust - Lay Beliefs - Translation Deviations.docx` documents deviations in the translated survey versions. Run `world-disgust_lay-beliefs_processing.R` first, then the main-text and supplement scripts (helper functions are in `world-disgust_lay-beliefs_functions-and-objects.R`).

## Running the analyses

The analyses are in R. Open each study folder as your working directory (or open the `.R` file from inside it) and run the script. The data file is read from the same folder.

## Contact

Madhulika Shastry · shastry.16@osu.edu · [madhulika-shastry.github.io](https://madhulika-shastry.github.io)
