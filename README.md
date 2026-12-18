# FOTO-NL chemical pollution monitoring data for Dutch surface waters

[Download the dataset on Figshare](https://doi.org/10.6084/m9.figshare.35392696) · [Version 1 used in the paper](https://doi.org/10.6084/m9.figshare.35392696.v1) · [Workflow guide](README_WORKFLOW_DETAILED.md)

This repository contains the R and Snakemake workflow for *Long-term chemical pollution monitoring data of surface waters in the Netherlands* by Thomas Hofman, Matthias Hof, Jaap Postma, Rineke Keijzers, Jaap Slootweg, Bas van der Wal and Leo Posthuma.

## Choosing a dataset

The 21 Dutch regional water boards and Rijkswaterstaat supplied monitoring data for 14 January 1954 to 8 January 2020. The two tables overlap. Read the CSVs with a semicolon delimiter and a decimal point, and keep location codes as text.

| Figshare file | Measurements | Use |
| --- | ---: | --- |
| `foto_nl_dataset_raw.csv` | 51,523,698 | Collated records used for the monitoring summaries |
| `foto_nl_dataset_clean.csv` | 35,724,975 | Harmonized records used for the Delfland case study |

Both tables are available as R objects in `rds_outputs.zip`. For the published results, see `summary_statistics.zip` and `example_pesticides_delfland.zip`. The HTML reports in this repository document an earlier run.

## Citation

Hofman, T., Hof, M., Postma, J., Keijzers, R., Slootweg, J., van der Wal, B. & Posthuma, L. (2026). *FOTO-NL chemical pollution monitoring data for Dutch surface waters* (version 1). Figshare. [https://doi.org/10.6084/m9.figshare.35392696.v1](https://doi.org/10.6084/m9.figshare.35392696.v1).

The [Figshare dataset](https://doi.org/10.6084/m9.figshare.35392696) is licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). See [LICENSE](LICENSE) for the code. Please also cite the associated data paper when using the workflow.

## Reproducing the published datasets

Download `auxiliary_workflow_input.zip` and `script_0_output.zip` from version 1. Place the first in a folder named `figshare` next to the repository and the second in `figshare/workflow_outputs/`. This follows the paths in the dataset's `MANIFEST.txt`. For a full download, arrange all six generated files in `workflow_outputs/` and run `sha256sum -c SHA256SUMS` from the data folder.

Start with the 21 standardized board tables in `script_0_output.zip`. They preserve decisions made using historical reference workbooks outside the archive. Reconstructing the tables from the provider exports alone can change identifiers, units and row counts.

Run these commands from the repository root in a fresh checkout with Conda, Bash and unzip. The workflow recreates its workspaces under `output/publication/`. Check the memory requirements in [the configuration](config/snakemake_pipeline.yaml) before running.

```bash
conda env create -f environment.yml
conda activate foto-nl-20260402
unzip ../figshare/auxiliary_workflow_input.zip -d ../figshare
mkdir -p output/publication
unzip ../figshare/workflow_outputs/script_0_output.zip -d output/publication
snakemake --cores 4 \
  --allowed-rules all script1_clean prepare_workspace_raw script2_clean script2_raw script3_clean script3_raw \
  --config env_name=foto-nl-20260402 pipeline_root=output/publication
```

The rule list starts the run at stage 1. To inspect or reconstruct the original exports separately, extract `water_board_data_script_0_input.zip` into `../figshare/` and follow the [reconstruction instructions](README_WORKFLOW_DETAILED.md#11-reconstructing-the-provider-tables-and-running-all-stages).

## Repository contents

### Main workflow scripts

- `script_0_raw_input_processing.R`
  Command-line entry point for script_0. Reconstructs standardized per-board `board_input.csv` files from raw board-delivered exports.
- `script_1_read_and_clean.Rmd`
  Reads the script_0 outputs, merges all boards, harmonizes Aquo codes, CAS numbers, units, modifiers, and limit handling, and writes the stage-1 cleaned products.
- `script_2_spatial_analysis.Rmd`
  Applies the Dutch spatial filter to the clean branch and writes the final clean dataset.
- `script_2_spatial_analysis_raw.Rmd`
  Applies the Dutch spatial filter to the broader raw branch and writes the final raw dataset.
- `script_3_summary_statistics.Rmd`
  Produces summary tables and figures from the stage-2 outputs. In the current standalone workflow the intended summary-statistics branch is the raw branch.
- `PesticesDelfland.R`
  Example downstream analysis script using the clean final dataset for a Delfland case study.

### Workflow orchestration and environment

- `Snakefile`
  Orchestrates the full workflow from script_0 through stage 3.
- `config/snakemake_pipeline.yaml`
  Default workflow configuration, including input locations and optional branches.
- `environment.yml`
  Conda environment specification for reproducing the packaged workflow.

### Helper code and support data

- `helpers/script_0/`
  Script_0 engine and board configuration files.
- `helpers/r/`
  Stage-1 helper functions such as CAS validation and Excel date conversion.
- `helpers/python/`
  Optional comparison and QA helper scripts.
- `resources/lookups/`
  Fallback lookup and adjustment tables used by script_0 when they are not available directly under the raw board input tree.
- `resources/support_tables/`
  Stage-1 support objects used for CAS completion, target units, and molecular-weight based conversions.

### Rendered reports

- `reports/stage1_read_and_clean.html`
- `reports/stage2_spatial_analysis_clean.html`
- `reports/stage2_spatial_analysis_raw.html`
- `reports/stage3_summary_statistics.html`

### Input inventories

- `manifests/raw_script_0_input_manifest.tsv`
- `manifests/auxiliary_workflow_input_manifest.tsv`

### Acknowledgements

This project was funded by RIVM and STOWA under the SPR-BIOTICHS project. The authors thank the Dutch Waterboards and Rijkswaterstaat for their data contributions.

### Corresponding authors

- Thomas Hofman: thomas.hofman@rivm.nl
- Leo Posthuma: leo.posthuma@rivm.nl
