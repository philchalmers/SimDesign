# A Slurm cluster with two (virtual) nodes in one container, for testing array jobs.
# See README.md. Any Debian or Ubuntu image that has R can be used as BASE.
ARG BASE=ghcr.io/philchalmers/container-simdesign:latest
FROM ${BASE}
USER root
ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update && \
    apt-get install -y --no-install-recommends slurmctld slurmd slurmdbd slurm-client munge mariadb-server && \
    rm -rf /var/lib/apt/lists/*
# packages that are not in the image
RUN Rscript -e 'pkgs <- c("e1071", "qs2", "testthat", "future.batchtools"); \
                pkgs <- pkgs[!sapply(pkgs, requireNamespace, quietly=TRUE)]; \
                if(length(pkgs)) install.packages(pkgs)'
# the scripts for real clusters contain "module load r", which has nothing to do here
RUN printf '#!/bin/sh\nexit 0\n' > /usr/local/bin/module && chmod +x /usr/local/bin/module
RUN useradd -m sim
COPY slurm.conf slurmdbd.conf /etc/slurm/
RUN chmod 600 /etc/slurm/slurmdbd.conf
COPY start.sh /usr/local/bin/start-slurm
# (the first part is for files that were checked out on Windows)
RUN sed -i "s/\r$//" /etc/slurm/*.conf /usr/local/bin/start-slurm && chmod +x /usr/local/bin/start-slurm
ENTRYPOINT ["start-slurm"]
