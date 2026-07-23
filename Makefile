.PHONY: all setup test sync clean

all:
	Rscript run_all.R

setup:
	Rscript -e 'pkgs <- c("ggplot2", "e1071", "isotree"); missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]; if (length(missing)) install.packages(missing, repos="https://cloud.r-project.org")'

test:
	Rscript tests/run_tests.R

sync:
	@test -n "$(DISSERTATION_ROOT)" || (echo "Set DISSERTATION_ROOT=/path/to/dissertation" && exit 1)
	Rscript scripts/sync_to_dissertation.R "$(DISSERTATION_ROOT)"

clean:
	rm -f outputs/data/mechanism_*replication_level.csv
	rm -f outputs/data/detector_robustness_*replication_level.csv
	rm -f outputs/data/two_phase_*replication_level.csv
	rm -f outputs/data/engineering_allocation_replication_level.csv
	rm -f outputs/data/*_summary.csv
	rm -f outputs/figures/*.pdf outputs/figures/*.png
	rm -f outputs/tables/*.csv outputs/tables/*.md
	rm -f outputs/session_info.txt outputs/config_snapshot.R
