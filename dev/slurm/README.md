# A Slurm cluster in a container

Runs `runArraySimulation()` and friends through an actual Slurm scheduler, without access to a
cluster. The container has a controller, the job history (`sacct`), and two virtual nodes that
claim 8 CPUs and 16 GB each. From the package directory:

```
docker build -t simdesign-slurm dev/slurm

# install the current checkout and run test-slurm.R (about 3 minutes)
docker run --rm --init --cap-add SYS_PTRACE --hostname slurm -v "$PWD":/pkg:ro simdesign-slurm

# or look around: sbatch, squeue, scancel, sacct, ... work as on a cluster
docker run --rm -it --init --cap-add SYS_PTRACE --hostname slurm -v "$PWD":/pkg:ro simdesign-slurm bash
```

On GitHub these tests are run by `.github/workflows/slurm.yml`, when the R code or the files in this
directory change, or by hand from the Actions tab.

In PowerShell use `${PWD}` instead of `$PWD`. `SYS_PTRACE` lets Slurm read the memory use of the
jobs; without it memory limits are not enforced. The host name must be `slurm`.

The image is based on `rocker/r-ver` (Ubuntu 24.04). Another one with R can be used via
`--build-arg BASE=...`, preferably based on a stable release of Debian or Ubuntu.

Not covered, as it depends on the cluster: `module load`, time and array limits of the site,
shared file systems (both nodes use the same disk), nodes that differ in hardware or R version,
and memory limits via cgroups (here Slurm checks the memory every second instead).
