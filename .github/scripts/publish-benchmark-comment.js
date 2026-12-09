const fs = require('node:fs/promises');
const path = require('node:path');

const reports = {
  'CI': {
    workflow: '.github/workflows/ci-nix.yaml',
    artifact: 'pr-comment-benchmarks',
    file: 'comment-body.md',
    comment: 'Transaction costs',
  },
  'Compute cost differences': {
    workflow: '.github/workflows/tx-cost-diff.yaml',
    artifact: 'pr-comment-tx-cost',
    file: 'diff.md',
    comment: 'Transaction cost differences',
  },
  'Compute e2e benchmark differences': {
    workflow: '.github/workflows/bench-e2e-diff.yaml',
    artifact: 'pr-comment-bench-e2e',
    file: 'bench-e2e-diff.md',
    comment: 'End-to-end benchmark differences',
  },
};

// All routing information comes from GitHub, never from the artifact.
async function resolveReport({github, context, core}) {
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
    if (matchesPR(pr, repo, run)) {
      matches.push(pr);
    }
  }
  if (matches.length !== 1) {
    core.info('No unique, open PR at the benchmarked commit.');
    return;
  }

  return {repo, run, report, pr: matches[0]};
}

async function hasNewerRun({github, core}, {repo, run}) {
  const runs = await github.paginate(github.rest.actions.listWorkflowRuns, {
    ...repo, workflow_id: run.workflow_id, event: 'pull_request',
    head_sha: run.head_sha, per_page: 100,
  });
  const newer = runs.some(other =>
    other.head_repository?.full_name === run.head_repository.full_name
      && other.head_branch === run.head_branch && other.run_number > run.run_number);
  if (newer) core.info('A newer benchmark run supersedes this report.');
  return newer;
}

// Recheck only mutable state before posting; workflow identity and PR routing
// remain the ones resolved from GitHub before reading the artifact.
async function stillCurrent(args, {repo, run, pr}) {
  const {data: latestRun} = await args.github.rest.actions.getWorkflowRun({...repo, run_id: run.id});
  const {data: latestPR} = await args.github.rest.pulls.get({...repo, pull_number: pr.number});
  return latestRun.status === 'completed' && latestRun.run_attempt === run.run_attempt
    && ['success', 'failure'].includes(latestRun.conclusion)
    && latestPR.number === pr.number && matchesPR(latestPR, repo, run)
    && !await hasNewerRun(args, {repo, run});
}

function matchesPR(pr, repo, run) {
  return pr.state === 'open' && pr.base.repo.full_name === `${repo.owner}/${repo.repo}`
    && pr.head.sha === run.head_sha && pr.head.ref === run.head_branch
    && pr.head.repo?.full_name === run.head_repository.full_name;
}

// Match the previous create-or-update-comment action, including its suffix
// and JavaScript string-length limit rather than a UTF-8 byte limit.
function commentBody(text, core) {
  const warning = '...*[Comment body truncated]*';
  if (text.length > 65536) {
    core.warning('Comment body is too long. Truncating to 65536 characters.');
    return text.substring(0, 65536 - warning.length) + warning;
  }
  return text;
}

async function prepare(args) {
  const current = await resolveReport(args);
  if (!current || await hasNewerRun(args, current)) return;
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
  const current = await resolveReport(args);
  if (!current) return;
  const {repo, run, report, pr} = current;
  const filename = path.join('benchmark-comment', report.file);
  const stat = await fs.lstat(filename);
  if (!stat.isFile() || stat.size === 0 || stat.size > 1024 * 1024) {
    throw new Error('The report must be a nonempty regular file of at most 1 MiB.');
  }
  const text = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true}).decode(await fs.readFile(filename));
  const body = commentBody(text, core);
  const comments = await github.paginate(github.rest.issues.listComments, {
    ...repo, issue_number: pr.number, per_page: 100,
  });
  const botComments = comments.filter(comment => comment.user?.login === 'github-actions[bot]');
  const existing = botComments.find(comment => comment.body?.includes(report.comment));
  // Recheck after artifact processing and comment lookup, before any write.
  if (!await stillCurrent(args, current)) {
    core.info('The PR or run is no longer current; leaving its comment unchanged.');
    return;
  }
  if (existing) {
    await github.rest.issues.updateComment({...repo, comment_id: existing.id, body});
  } else {
    await github.rest.issues.createComment({...repo, issue_number: pr.number, body});
  }
  core.info(`Published ${report.artifact} on PR #${pr.number} from ${run.html_url} `
    + `(commit ${run.head_sha}, attempt ${run.run_attempt}).`);
}

module.exports = {prepare, publish};
