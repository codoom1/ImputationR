# Contributing

1. Restore the R environment with `renv::restore()`.
2. Keep real or restricted study data outside version control.
3. Run `Rscript R/validate_repo.R` before opening a pull request.
4. For changes affecting results, run a small pipeline check with
   `B=1 SIM_N=100 Rscript R/run_pipeline.R`.
5. Render manuscript formats sequentially with `Rscript R/render_manuscript.R`.

Generated files under `outputs/` should not be committed.
