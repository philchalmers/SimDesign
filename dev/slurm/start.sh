#!/bin/bash
# Start the cluster, install the package that is mounted in /pkg, and run the given command
# as an ordinary user (default: the tests)
set -e
# the Slurm programs often stop without a message, so say which one it was and show the logs
trap 'echo "start-slurm failed (line $LINENO): $BASH_COMMAND"; tail -n 20 /var/log/slurm*.log' ERR
mkdir -p /run/munge /var/spool/slurmctld /var/spool/slurmd-node1 /var/spool/slurmd-node2
[ -f /etc/munge/munge.key ] || { dd if=/dev/urandom of=/etc/munge/munge.key bs=1 count=1024 status=none; }
chown -R munge:munge /run/munge /etc/munge /var/lib/munge /var/log/munge
chmod 755 /run/munge; chmod 400 /etc/munge/munge.key
su -s /bin/bash munge -c /usr/sbin/munged

service mariadb start > /dev/null
slurmdbd
for i in $(seq 30); do
    sacctmgr -n show cluster > /dev/null 2>&1 && break
    [ $i = 30 ] && { echo "slurmdbd did not start"; cat /var/log/slurmdbd.log; exit 1; }
    sleep 1
done
sacctmgr -i add cluster simdesign > /dev/null
sacctmgr -i add account test > /dev/null
sacctmgr -i add user sim account=test > /dev/null

slurmctld
for node in node1 node2; do slurmd -N $node; done

for i in $(seq 30); do
    [ "$(sinfo -h -N -t idle -o %N | wc -l)" = 2 ] && break
    [ $i = 30 ] && { sinfo; cat /var/log/slurm*.log; exit 1; }
    sleep 1
done
sinfo

if [ -d /pkg ]; then
    cp -r /pkg /tmp/SimDesign
    sed -i "s/\r$//" /tmp/SimDesign/tests/tests/mpi/* # sbatch refuses Windows line endings
    R CMD INSTALL --no-docs /tmp/SimDesign > /tmp/install.log 2>&1 || { cat /tmp/install.log; exit 1; }
    chmod -R a+rX /tmp/SimDesign
fi
[ $# = 0 ] && set -- Rscript -e "testthat::test_file('/tmp/SimDesign/dev/slurm/test-slurm.R', stop_on_failure=TRUE)"
cd /home/sim
exec setpriv --reuid=sim --regid=sim --init-groups env HOME=/home/sim USER=sim "$@"
