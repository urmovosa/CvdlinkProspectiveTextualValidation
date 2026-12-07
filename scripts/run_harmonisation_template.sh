#!/usr/bin/env Rscript

workdir="[Full path to your work directory]"
dataset_name="[Dataset name: IMSP/UMFCD/TAUH/HYMC]"
input_path="[Path to original unharmonised data]"

mkdir ${workdir}/output/

Rscript HarmoniseDataset.R   \
--workdir ${workdir}   \
--dataset ${dataset_name}   \
--input ${input_path}   \
--output "../output/"   \
--feature_definition_table "../ValidationFiles/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx"   \
--validation_rule_database "../ValidationFiles/ValidationRulesProspectiveData.yaml" \
2>&1 | tee ${workdir}/runlog_$(date +%F_%H-%M-%S).log
