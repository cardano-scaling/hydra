# Benchmark PR comments

`CI`, `Compute cost differences`, and `Compute e2e benchmark differences`
prepare Markdown reports and upload dedicated `pr-comment-*-attempt-N`
artifacts. This also happens for fork PRs after any required workflow approval.
The report jobs have no permission to post PR comments; CI retains
`checks: write` for test reports.

`publish-benchmark-comments.yaml` runs on their `workflow_run` completion and
posts or updates the three report comments with `pull-requests: write`.
It checks out its own trusted default-branch commit, downloads only the named
report artifact, and treats the Markdown as data. It never checks out or runs
code from the PR, including report-generation scripts.

The publisher resolves the PR through GitHub's run metadata, falling back to
the fork owner and branch when metadata omits the PR number. It requires a
unique open PR matching the run's head repository, commit and branch.
Cancelled runs, superseded runs, old rerun attempts, and missing reports leave
existing comments alone.
Artifacts include the attempt number so a failed rerun cannot publish an
earlier attempt's report. Partial e2e comparisons still publish when some
benchmark legs fail, provided at least one pair survives. Reports have a
1 MiB limit on both the archive and the extracted text. A run from another
fork does not supersede this PR's report even if its branch and commit match.

Comment bodies match the previous publishers: the generated Markdown is
posted without added markers or footers, and existing bot comments are found
using the same report headings. Reports longer than 65,536 JavaScript string
characters use the previous action's truncation behavior and
`...*[Comment body truncated]*` suffix. Run details stay in workflow logs.

Run the publisher's mocked GitHub API tests with:

```shell
node --test .github/scripts/publish-benchmark-comment.test.js
```

The tests also run in CI and `just check`. The `workflow_run` publisher becomes
active after it is merged into the default branch. For an end-to-end check,
open a fork PR after that merge, approve its workflows if required, and check
that each report appears on the PR. Push another commit and rerun an older
run to check that old results cannot replace the current report. No extra
repository secret or write token for fork jobs is needed.

# Cardano runner setup

This explains how to install a cardano runner for the Hydra project.

This runner is used by our smoke-tests and allows us to keep on disk an, as up to date as possible, cardano-node database.

# Instance requirements

To host cardano-node instances for `preview`, `preprod` and `mainnet` we need *at least*:

- 150GB of disk space
- 18GB of RAM 

In AWS an `r5.xlarge` instance type would fit.

# Instance access

Use a shared key to create the instance, connect to it and ensure core
contributors have access to it using their SSH keys from github. For example:

``` shell
for GHUSER in ch1bo ffakenz v0d1ch locallycompact noonio; do
  echo "# ${GHUSER}" >> ~/.ssh/authorized_keys
  curl https://github.com/${GHUSER}.keys >> ~/.ssh/authorized_keys
done
```

# Prepare pre-requisites

Install the following pre-requisites:
* `git`
* `docker`
* `docker compose`

For instance on Ubuntu:
```bash
sudo apt install git docker.io docker-compose-v2
```

Ensure we can run docker commands:

``` bash
sudo usermod -aG docker $(whoami)
```

Prepare the common directory for cardano database:
```bash
sudo mkdir -p /data/cardano
sudo chown "$(whoami)" /data/cardano
```

# Add the server as a github runner

In the project settings, go to Actions/Runners and click on [New self-hosted runner](https://github.com/cardano-scaling/hydra/settings/actions/runners/new) and follow the procedure.

:warning: When asked, add the following label to this runner: `cardano`

# Customize github runner for nix

So that the jobs can find nix later, you should customize the runner settings by adding some
variables to the `.env` file:

```bash
cat <<EOF >>$HOME/actions-runner/.env
PATH=$HOME/.nix-profile/bin:/nix/var/nix/profiles/default/bin:/usr/local/bin:/usr/bin:/bin
NIX_PROFILES="/nix/var/nix/profiles/default $HOME/.nix-profile"
NIX_SSL_CERT_FILE="/etc/ssl/certs/ca-certificates.crt"
EOF
```

Nix should be installed by our actions. However we saw that the github token installed into `/etc/nix/nix.conf` might not be kept up-to-date. Removing it seems to be fine

``` shell
sudo sed '/access-tokens/d' -i /etc/nix/nix.conf
```

# Install github runner as a systemd unit


So that github runner runs as a daemon on the machine, [install it](https://docs.github.com/en/actions/hosting-your-own-runners/configuring-the-self-hosted-runner-application-as-a-service):


```bash
sudo ./svc.sh install
```

You can now start the service:

```bash
sudo ./svc.sh start
```
