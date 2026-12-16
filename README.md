# Transparency-assessment --> Method development and analysis

Scripts marked with _FINAL are what was used in the final analysis of prompt performances and transparency assessment.

There is a script for:

1. Eligibility Screening: Model_performance_eligibility_screening_FINAL
2. Data extraction across transparency domains: Model_performance_Data_extraction_tagged_and_not_tagged_FINAL
3. Figures from analysis of model performance: Figures from analyses_FINAL_12_2026
4. Transparency assessment of from data extracted with validated prompts: Transparency analysis_FINAL_12_2026

Furthermore, there is uploaded raw data from:

1. Pilot batches: PDS100 and PDS500
2. Eligibility screening
      PDS_eligibility_screening_samples_data.xlsx	--> Manual review of the LLM's eligibility decisions, for each prompt
       version
       
3. Data extraction across transparency domains
       export_all_Data_V.2.xlsx	Text extracted by the LLM and manual review of the five transparency domains, for prompt
       versions V2.1 and V2.2
   
4. Transparency assessment and overrides: The analysis code assigns each extracted text to a category, using search patterns
   --> The script: Transparency analysis_FINAL_12_2026, is used here.
   
       - Flagged cells that match no category and need manual devisions before script can continue: cells_to_decide.xlsx
       - Reviewers decisions + those found during manual review in the validation: overrides.xlsx


