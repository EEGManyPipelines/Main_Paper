### File structure
The three folders contain code to calculate and average the difference wave for three hypothesis. Every folder has three main scripts:
1. the 'makeGrandAverage' script computes the grand-average ERPs for two (hypothesis-specific) different conditions 
2. the 'difference_wave_mean_amp' code subtracts one condition GA ERP from the other to create a difference wave and averages in a chosen channel and time window of interest
3. the 'getIndicesGeneral' is a function that helps extract condition markers from teams that had unusual marker structures.

### Data availability
The code uses standardized preprocessed EEG data (Curated preprocessed EEG data) from the EEGManyPipelines data repository https://brainlife.io/pub/EEGManyPipelines
