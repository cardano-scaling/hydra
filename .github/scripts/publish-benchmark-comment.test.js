const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const os = require('node:os');
const path = require('node:path');
const {test, before, after} = require('node:test');
const {prepare, publish} = require('./publish-benchmark-comment.js');

let temporary;
let originalDirectory;
before(async () => {
  originalDirectory = process.cwd();
  temporary = await fs.mkdtemp(path.join(os.tmpdir(), 'benchmark-publisher-'));
  process.chdir(temporary);
  await fs.mkdir('benchmark-comment');
});
after(async () => {
  process.chdir(originalDirectory);
  await fs.rm(temporary, {recursive: true, force: true});
});

function fixture() {
  const run = {
    id: 101, name: 'CI', workflow_id: 7, event: 'pull_request', status: 'completed',
    conclusion: 'success', run_number: 20, run_attempt: 1,
    head_sha: 'abc123', head_branch: 'contributor-branch', pull_requests: [],
    head_repository: {full_name: 'contributor/hydra', owner: {login: 'contributor'}},
    html_url: 'https://github.com/cardano-scaling/hydra/actions/runs/101',
  };
  const pr = {
    number: 42, state: 'open', base: {repo: {full_name: 'cardano-scaling/hydra'}},
    head: {sha: 'abc123', ref: 'contributor-branch', repo: {full_name: 'contributor/hydra'}},
  };
  const artifacts = [{id: 55, name: 'pr-comment-benchmarks-attempt-1', expired: false, size_in_bytes: 500}];
  const output = {};
  const writes = [];
  const comments = [];
  const associated = [pr];
  const runs = [run];
  const workflow = {path: '.github/workflows/ci-nix.yaml'};
  const github = {
    rest: {
      actions: {
        getWorkflowRun: async () => ({data: run}),
        getWorkflow: async () => ({data: workflow}),
        listWorkflowRuns: async () => runs,
        listWorkflowRunArtifacts: async () => artifacts,
      },
      pulls: {
        get: async () => ({data: pr}),
        list: async args => {
          assert.equal(args.head, 'contributor:contributor-branch');
          assert.equal(args.state, 'open');
          return associated;
        },
      },
      issues: {
        listComments: async () => comments,
        createComment: async args => writes.push({kind: 'create', ...args}),
        updateComment: async args => writes.push({kind: 'update', ...args}),
      },
    },
    paginate: async (method, args) => method(args),
  };
  const args = {
    github,
    context: {repo: {owner: 'cardano-scaling', repo: 'hydra'}, payload: {workflow_run: {...run}}},
    core: {info: () => {}, setOutput: (key, value) => { output[key] = value; }},
  };
  return {args, run, pr, artifacts, output, writes, comments, associated, runs, workflow};
}

test('resolves a fork PR when workflow metadata has no PR number', async () => {
  const f = fixture();
  await prepare(f.args);
  assert.equal(f.output.artifact_id, '55');
});

test('uses GitHub PR associations rather than artifact-supplied routing', async () => {
  const f = fixture();
  f.run.pull_requests = [{number: 42}];
  f.args.github.rest.pulls.get = async args => {
    assert.equal(args.pull_number, 42);
    return {data: f.pr};
  };
  f.args.github.rest.pulls.list = () => {
    throw new Error('The fallback must not run when GitHub supplies the PR.');
  };
  await prepare(f.args);
  assert.equal(f.output.artifact_id, '55');
});

test('skips closed PRs, changed commits, wrong repositories and ambiguous associations', async () => {
  for (const change of [
    f => { f.pr.state = 'closed'; },
    f => { f.pr.head.sha = 'new-commit'; },
    f => { f.pr.head.ref = 'other-branch'; },
    f => { f.pr.base.repo.full_name = 'other/repository'; },
    f => { f.pr.head.repo.full_name = 'other/hydra'; },
    f => { f.associated.push({...f.pr, number: 43}); },
  ]) {
    const f = fixture();
    change(f);
    await prepare(f.args);
    assert.deepEqual(f.output, {});
  }
});

test('skips cancelled runs, dispatches, incomplete reruns and older attempts', async () => {
  for (const change of [
    f => { f.run.conclusion = 'cancelled'; },
    f => { f.run.event = 'workflow_dispatch'; },
    f => { f.run.status = 'in_progress'; },
    f => { f.run.run_attempt = 2; },
    f => { f.workflow.path = '.github/workflows/untrusted.yaml'; },
  ]) {
    const f = fixture();
    change(f);
    await prepare(f.args);
    assert.deepEqual(f.output, {});
  }
});

test('a newer run at the same commit supersedes an older rerun', async () => {
  const f = fixture();
  f.runs.push({...f.run, id: 102, run_number: 21, status: 'in_progress'});
  await prepare(f.args);
  assert.deepEqual(f.output, {});
});

test('rejects missing, duplicate, expired, oversized and previous-attempt artifacts', async () => {
  for (const change of [
    f => { f.artifacts.length = 0; },
    f => { f.artifacts.push({...f.artifacts[0], id: 56}); },
    f => { f.artifacts[0].expired = true; },
    f => { f.artifacts[0].size_in_bytes = 1024 * 1024 + 1; },
    f => { f.artifacts[0].name = 'pr-comment-benchmarks-attempt-0'; },
  ]) {
    const f = fixture();
    change(f);
    await prepare(f.args);
    assert.deepEqual(f.output, {});
  }
});

test('publishes partial e2e results even when a benchmark leg fails', async () => {
  const f = fixture();
  f.run.name = 'Compute e2e benchmark differences';
  f.run.conclusion = 'failure';
  f.workflow.path = '.github/workflows/bench-e2e-diff.yaml';
  f.artifacts[0].name = 'pr-comment-bench-e2e-attempt-1';
  await prepare(f.args);
  assert.equal(f.output.artifact_id, '55');
});

test('routes transaction cost reports to their dedicated artifact', async () => {
  const f = fixture();
  f.run.name = 'Compute cost differences';
  f.workflow.path = '.github/workflows/tx-cost-diff.yaml';
  f.artifacts[0].name = 'pr-comment-tx-cost-attempt-1';
  await prepare(f.args);
  assert.equal(f.output.artifact_id, '55');
});

test('posts text as data with trusted provenance and ignores user comments', async () => {
  const f = fixture();
  f.comments.push({id: 9, user: {login: 'contributor'}, body: '<!-- hydra-benchmarks -->'});
  await fs.writeFile('benchmark-comment/comment-body.md', '$(touch executed)\n# Results');
  await publish(f.args);
  assert.equal(f.writes.length, 1);
  assert.equal(f.writes[0].kind, 'create');
  assert.equal(f.writes[0].issue_number, 42);
  assert.match(f.writes[0].body, /^<!-- hydra-benchmarks -->\n\$\(touch executed\)/);
  assert.ok(f.writes[0].body.includes(f.run.html_url));
  await assert.rejects(fs.stat('executed'), {code: 'ENOENT'});
});

test('updates the existing bot comment, including comments from the old workflow', async () => {
  for (const body of ['<!-- hydra-benchmarks -->\nOld results', '<details>\n<summary><b>Transaction costs</b></summary>']) {
    const f = fixture();
    f.comments.push({id: 10, user: {login: 'github-actions[bot]'}, body});
    await fs.writeFile('benchmark-comment/comment-body.md', '# New results');
    await publish(f.args);
    assert.equal(f.writes[0].kind, 'update');
    assert.equal(f.writes[0].comment_id, 10);
  }
});

test('rechecks the PR after reading results, before posting', async () => {
  const f = fixture();
  await fs.writeFile('benchmark-comment/comment-body.md', '# Results');
  f.args.github.rest.issues.listComments = async () => {
    f.pr.head.sha = 'new-commit';
    return [];
  };
  await publish(f.args);
  assert.deepEqual(f.writes, []);
});

test('does not redirect a report to a different PR during the final check', async () => {
  const f = fixture();
  await fs.writeFile('benchmark-comment/comment-body.md', '# Results');
  f.args.github.rest.issues.listComments = async () => {
    f.pr = {...f.pr, number: 43};
    f.args.github.rest.pulls.get = async () => ({data: f.pr});
    f.associated.splice(0, 1, f.pr);
    return [];
  };
  await publish(f.args);
  assert.deepEqual(f.writes, []);
});

test('rejects empty, oversized and non-UTF-8 comment files', async () => {
  for (const content of ['', 'x'.repeat(60001), Buffer.from([0xff])]) {
    const f = fixture();
    await fs.writeFile('benchmark-comment/comment-body.md', content);
    await assert.rejects(publish(f.args));
    assert.deepEqual(f.writes, []);
  }
});

test('rejects symlinks in place of the report', async () => {
  const f = fixture();
  await fs.unlink('benchmark-comment/comment-body.md');
  await fs.writeFile('outside.md', '# Outside');
  await fs.symlink('../outside.md', 'benchmark-comment/comment-body.md');
  await assert.rejects(publish(f.args), /regular file/);
  assert.deepEqual(f.writes, []);
});
