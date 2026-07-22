# Publication checklist

Before making the repository public:

- [x] Set the `repository-code` field in `CITATION.cff` to the published GitHub repository.
- [ ] Run `Rscript run_all.R` on the publication machine.
- [ ] Confirm `Rscript tests/run_tests.R` passes.
- [ ] Inspect every PDF and PNG figure.
- [ ] Confirm figures contain no embedded titles.
- [ ] Confirm the dissertation uses `[h!]` for figure placement.
- [ ] Review `outputs/session_info.txt`.
- [ ] Confirm no raw confidential industrial data are included.
- [ ] Confirm seeds remain arbitrary fixed integers with no temporal encoding.
- [ ] Commit generated R outputs and tag release `v1.0.0`.

- [ ] Confirm that R-generated LaTeX table fragments compile in the dissertation.
- [ ] Run the manuscript synchronization script from a clean repository checkout.
