# PJErrorObs
This is the home for modeling scripts which quantify several sources of observation error (both detection and measurement error) of individual tree crown maps, for two study sites. One study site is located in the western NV and dominated by *Pinus monophylla* and the other is in central OR and dominated by *juniperus occidentalis*. These mapped tree crowns were derived from historical aerial imagery (1963-2020), using two different detection algorithms. All scripts within this repository can be used to recreate the analysis and figures presented in *Quantifying observation error in a sixty-year image time series for landscape wide demographic inference*. Data is currently available on request and will be archived in a public repository (e.g., zenodo) upon acceptance in an academic journal.

Brief descriptions of the 3 subfolders:

1) age_based_detection_error - data prepping scripts written in R and Stan models for quantifying the age at first detection. 

2) class_distribution_detection_error - data prepping scripts written in R and Stan models for quantifying the detection error of individual tree crown maps, derived from historical aerial imagery. Detection error is quantified across a set of discrete size classes, and image-years.

3) size_measurement_error - data prepping scripts written in R and Stan models for quantifying the measurement error as a function of tree crown size.
   
4) bias_corrected_counts_example - scripts which pull crown counts data for test landscapes and apply fit observation models, to corrected biased count estimates, for the two automated crown detection methods.
