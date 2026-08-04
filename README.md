This github repository has data and code for Salvadori, E. A., Messinger, D. S., Cobo-Lewis, A. B., Ertuğrul, I. Ö, & Colonnesi, C. (in press as of 2026 August 3). Smiling in time: The interactive development of infant smiling with mothers, fathers, and strangers. *Philosophical Transactions of the Royal Society B.* The code and data accompanying the published version of the article are at <https://figshare.com/s/fce3c8fdb08f39d66004> (The figshare includes 5 GB of files that aren't on the github repo: the output from running code on the cluster, as described below in item 4.)

Data are processed locally. Then data and code are copied to cluster. Output from cluster is downloaded back to local machine. Post-processing and visualization take place locally.

All relevant source files run on local machine (for data prep and for postprocessing) and run on cluster (for compute-intensive model fitting) are in a single repository on github.

Instead of just including code and primary data, the repository on figshare also includes the output from the cluster (though the github repo doesn't include these intermediate files, which exceed 5 GB).

If a peer reviewer with access to the figshare repo wishes to examine output without running the cluster code (which took 10 hours to run) then start at step 5 below in the flow of processing (loading the cluster output into a local environment and proceeding with post-processing etc)

The complete flow of processing (where the root / refers to the root of the repository) is:

1.  `/src/local_prep/smiles_load_and_code_raw_data.R` loads and processes human-coded data from `/data/local_data/smile_4_8_M.F.E_A&I_24.7.25.xlsx` and places the output at `/smiles.stacked.DT.rds`

2.  `/smiles.stacked.DT.rds` and `/src/cluster_code/smiles_fit_models_on_cluster.R` are manually placed together in a single directory on the cluster (that is, `smiles.stacked.DT.rds` and `smiles_fit_models_on_cluster.R` are siblings in the same directory on the cluster)

3.  `smiles_fit_models_on_cluster.R` is run on the cluster (`module load R/4.4.1` followed by `Rscript --vanilla smiles_fit_models_on_cluster.R |& tee smiles_fit_models_on_cluster.out`). This fits 19 models in parallel. A snapshot of the R environment from the control node is saved on the cluster as `submitted.smiles_bam.RData` and out the output from the control node's run as `smiles_fit_models_on_cluster.out` but rslurm puts the output from the 19 runs in a tree at `_rslurm_time_bam_coord`

4.  The output files from the cluster (`smiles_fit_models_on_cluster.out`, `submitted.smiles_bam.RData`, and the tree at `_rslurm_time_bam_coord`) are manually downloaded to the local machine in `/data/cluster_output/`. Even though these files represent output of code they still appear in the figshare repository to facilitate replication without a cluster (though aren't in the github repository).

5.  The cluster output is loaded into a local R enviroment by `/src/local_postprocessing/post_load_cluster_data.R`

6.  Data feeding Table S6 (Obtained weights of each fixed effect) are computed by `/src/local_postprocessing/post_obtained_weights_of_each_fixed_effect.R`

7.  `/src/local_postprocessing/table_of_models.R` creates the data to feed Table S3 (obtained AICc weighting and presence/absence of fixed effects for each of 19 fitted models)

8.  Descriptive tables (Table S4 and S5) are computed by `/src/local_postprocessing/descriptives.R`

9.  `/src/local_postprocessing/post_cif_surv_haz_plots.R` makes all the plots with time on the x axis (Figure 3 cumulative incidence functions for the 8 single-transition cells, Figure S2 survival and CIF functions for all 16 cells, Figure S3 survival and CIF functions for the gender effect, Figure S1 absolute hazard curves)

10. `/src/local_postprocessing/post_coef_plots.R` makes Figure 2 (baseline hazards and hazard ratios)

11. `/src/local_reliability_check/reliability_check.R` performs the reliability and validation of the manual coding, testing how well PyAFAR data in `/data/local_data/PyAFAR/` subdirectories predict the manually coded data that are the focus of the present manuscript.

12. `/src/local_postprocessing/post_fixed_effect_coef_tables.R` generates the contents of Table S7: Baseline hazard rates and hazard ratios for all between-session Fixed Effects

13. `/src/local_postprocessing/post_random_effects_table.R` generates the contents of Table S8: Random-effect and residual variances and intraclass correlations (ICCs)

14. `/src/post_contrasts_among_parametric_coefficients.R` generates a Table S9 of pairwise contrasts among time-0 baseline hazards and among each of the 4 sets of parametric coefficients (the Infant.age coefficients, Adult.type coefficients (father-vs-mother and stranger-and-mother), and Child.gender coefficients. These are contrasts among the coefficients in Figure 2.

Other .R files in `/src/local_prep/`, `/src/local_postprocessing/`, and `/src/local_reliability_check/` define functions used by the R files in the flow above.

Other key files and folders:

- `/equations for manuscript.qmd` LaTeX equations and expressions used in manuscript
- `/img/` png files used for labeling multi-panel graphs created by `/src/local_postprocessing/post_cif_surv_haz_plots.R` and `/src/local_postprocessing/post_coef_plots.R`
