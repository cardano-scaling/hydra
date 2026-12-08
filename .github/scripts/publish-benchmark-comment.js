const fs = require('node:fs/promises');
const path = require('node:path');

const reports = {
  'CI': {
    workflow: '.github/workflows/ci-nix.yaml',
    artifact: 'pr-comment-benchmarks',
    file: 'comment-body.md',
    marker: '<!-- hydra-benchmarks -->',
    legacy: '<details>\n<summary><b>Transaction costs</b></summary>',
  },
  'Compute cost differences': {
    workflow: '.github/workflows/tx-cost-diff.yaml',
    artifact: 'pr-comment-tx-cost',
    file: 'diff.md',
    marker: '<!-- hydra-tx-cost-diff -->',
    legacy: '# Transaction cost differences',
  },
  'Compute e2e benchmark differences': {
    workflow: '.github/workflows/bench-e2e-diff.yaml',
    artifact: 'pr-comment-bench-e2e',
    file: 'bench-e2e-diff.md',
    marker: '<!-- hydra-bench-e2e-diff -->',
    legacy: '# End-to-end benchmark differences',
  },
};

// All routing information comes from GitHub, never from the artifact.
async function currentReport({github, context, core}) {
  const repo = context.repo;
  const trigger = context.payload.workflow_run;
  const {data: run} = await github.rest.actions.getWorkflowRun({...repo, run_id: trigger.id});
  const report = reports[run.name];
  if (!report || run.event !== 'pull_request' || run.status !== 'completed'
      || !['success', 'failure'].includes(run.conclusion)
      || run.run_attempt !== trigger.run_attempt || !run.head_repository) {
    core.info('No publishable PR run.');
    return;
  }
  const {data: workflow} = await github.rest.actions.getWorkflow({...repo, workflow_id: run.workflow_id});
  if (workflow.path !== report.workflow) {
    core.info('The source workflow path does not match the report.');
    return;
  }

  let candidates = run.pull_requests || [];
  // GitHub can omit pull_requests and commit associations for fork runs.
  // Resolve the fork owner and branch, then verify the repository and SHA.
  if (!candidates.length) {
    candidates = await github.paginate(github.rest.pulls.list, {
      ...repo, state: 'open',
      head: `${run.head_repository.owner.login}:${run.head_branch}`, per_page: 100,
    });
  }
  const matches = [];
  for (const candidate of candidates) {
    const {data: pr} = await github.rest.pulls.get({...repo, pull_number: candidate.number});
    if (pr.state === 'open' && pr.base.repo.full_name === `${repo.owner}/${repo.repo}`
        && pr.head.sha === run.head_sha && pr.head.ref === run.head_branch
        && pr.head.repo?.full_name === run.head_repository.full_name) {
      matches.push(pr);
    }
  }
  if (matches.length !== 1) {
    core.info('No unique, open PR at the benchmarked commit.');
    return;
  }

  // A newer run, including one still in progress or cancelled, supersedes
  // this report. Re-running an older run must not restore its results.
  const runs = await github.paginate(github.rest.actions.listWorkflowRuns, {
    ...repo, workflow_id: run.workflow_id, event: 'pull_request',
    head_sha: run.head_sha, per_page: 100,
  });
  if (runs.some(other => other.head_branch === run.head_branch && other.run_number > run.run_number)) {
    core.info('A newer benchmark run supersedes this report.');
    return;
  }
  return {repo, run, report, pr: matches[0]};
}

async function prepare(args) {
  const current = await currentReport(args);
  if (!current) return;
  const artifacts = await args.github.paginate(args.github.rest.actions.listWorkflowRunArtifacts, {
    ...current.repo, run_id: current.run.id, per_page: 100,
  });
  const matches = artifacts.filter(artifact => artifact.name === `${current.report.artifact}-attempt-${current.run.run_attempt}` && !artifact.expired);
  // Bound the archive as well as the extracted text. There is only one short
  // Markdown file in each dedicated comment artifact.
  if (matches.length !== 1 || matches[0].size_in_bytes > 1024 * 1024) {
    args.core.info('No unique, unexpired comment artifact within the size limit.');
    return;
  }
  args.core.setOutput('artifact_id', String(matches[0].id));
}

async function publish(args) {
  const {github, core} = args;
  const current = await currentReport(args);
  if (!current) return;
  const {repo, run, report, pr} = current;
  const filename = path.join('benchmark-comment', report.file);
  const stat = await fs.lstat(filename);
  if (!stat.isFile() || stat.size === 0 || stat.size > 60000) {
    throw new Error('The comment must be a nonempty regular file of at most 60000 bytes.');
  }
  const text = new TextDecoder('utf-8', {fatal: true}).decode(await fs.readFile(filename));
  const body = `${report.marker}\n${text}\n\n[Source run](${run.html_url}) · Commit \`${run.head_sha}\` · Attempt ${run.run_attempt}\n`;
  const comments = await github.paginate(github.rest.issues.listComments, {
    ...repo, issue_number: pr.number, per_page: 100,
  });
  const botComments = comments.filter(comment => comment.user?.login === 'github-actions[bot]');
  const existing = botComments.find(comment => comment.body?.startsWith(report.marker))
    || botComments.find(comment => comment.body?.startsWith(report.legacy));
  // Recheck after artifact processing and comment lookup, before any write.
  const latest = await currentReport(args);
  if (!latest || latest.pr.number !== pr.number) return;
  if (existing) {
    await github.rest.issues.updateComment({...repo, comment_id: existing.id, body});
  } else {
    await github.rest.issues.createComment({...repo, issue_number: pr.number, body});
  }
  core.info(`Published ${report.artifact} on PR #${pr.number}.`);
}

module.exports = {prepare, publish};
