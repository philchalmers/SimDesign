# A Slurm cluster with two (virtual) nodes in one container, for testing array jobs.
# See README.md. The base is a stable Ubuntu release with a fixed version of R, as Slurm and its
# database are easily broken by incompatible versions in distributions that are always updated
# (container-simdesign uses Debian testing, where slurmdbd 26.05 does not start with MariaDB 11.8)
ARG BASE=rocker/r-ver:4.5.3
FROM ${BASE}
USER root
ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update && \
    apt-get install -y --no-install-recommends slurmctld slurmd slurmdbd slurm-client munge mariadb-server libuv1-dev && \
    rm -rf /var/lib/apt/lists/*
# imports of SimDesign, and packages for the tests. All installed packages are loaded once, as some
# are only used by a job and would otherwise fail there (fs, for instance, needs libuv)
RUN Rscript -e 'pkgs <- c("parallelly", "dplyr", "sessioninfo", "pbapply", "future", "future.apply", \
                          "progressr", "codetools", "e1071", "qs2", "testthat", "future.batchtools"); \
                missing <- function() pkgs[!sapply(pkgs, requireNamespace, quietly=TRUE)]; \
                if(length(missing())) install.packages(missing()); \
                if(length(missing())) stop("not installed: ", toString(missing())); \
                pkgs <- rownames(installed.packages(priority="NA")); \
                if(length(missing())) stop("cannot be loaded: ", toString(missing()))'
# the scripts for real clusters contain "module load r", which has nothing to do here
RUN printf '#!/bin/sh\nexit 0\n' > /usr/local/bin/module && chmod +x /usr/local/bin/module
RUN useradd -m sim
COPY slurm.conf slurmdbd.conf cgroup.conf /etc/slurm/
RUN chmod 600 /etc/slurm/slurmdbd.conf
COPY start.sh /usr/local/bin/start-slurm
# (the first part is for files that were checked out on Windows)
RUN sed -i "s/\r$//" /etc/slurm/*.conf /usr/local/bin/start-slurm && chmod +x /usr/local/bin/start-slurm
ENTRYPOINT ["start-slurm"]
