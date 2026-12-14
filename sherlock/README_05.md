# Running 05 (full hierarchical model, pilot) on Sherlock

18 fits, one per array task (`jobs_05.txt`): 1-10 are simulation checks, 11-18 are
the three real tables. Uses the same checkout (`~/conjoint_response_quality`) and R
module as 04 (see `README.md`). Data are public (Low Risk).

Work on Sherlock is subject to `/etc/agents/AGENTS.md` there. Read the live file and its
topic files each session; saved copies go out of date.

## 1. Copy (your machine)
```sh
SUNET=<sunetid>
cd ~/Dropbox/projects/conjoint_response_quality
rsync -avR 05_full_model.R R/common.R stan/*.stan sherlock/ \
  data/rows/irw_conjoint_v4_2__{lemi_2020_multiracial_candidates,nelson_2020_covid_job_offers,phillips_2021_emental_health}.csv.gz \
  $SUNET@login.sherlock.stanford.edu:conjoint_response_quality/
```

## 2. Set up once (Sherlock, compute node)
CmdStan goes in `$GROUP_HOME/software/cmdstan` (about 1.2 GB); there is no module for it.
```sh
cd ~/conjoint_response_quality && mkdir -p sherlock/logs results/full_model/fits
sh_dev -c 4 -m 8GB -t 01:00:00
source sherlock/modules.sh
Rscript sherlock/setup_05.R   # must end with: models compiled: TRUE
exit
```

## 3. Test one fit, then submit the rest
```sh
sbatch --time=06:00:00 --array=1 sherlock/run_05.sbatch
squeue --me                           # no more than once a minute
tail -5 sherlock/logs/full_1.out      # once it has run for ~10 minutes
```
Use the first fit (`seff <jobid>`) to set the time and memory for the others before
submitting `--array=2-18`. The `phillips` fits (17, 18) have about four times the data.

## 4. Copy the summaries back (your machine)
```sh
rsync -av $SUNET@login.sherlock.stanford.edu:conjoint_response_quality/results/full_model/fits/ \
  ~/Dropbox/projects/conjoint_response_quality/results/full_model/fits/
```
