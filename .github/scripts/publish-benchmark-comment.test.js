const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const os = require('node:os');
const path = require('node:path');
const {test, before, beforeEach, after} = require('node:test');
const {prepare, publish} = require('./publish-benchmark-comment.js');

let temporary;
let originalDirectory;
before(async () => {
  originalDirectory = process.cwd();
  temporary = await fs.mkdtemp(path.join(os.tmpdir(), 'benchmark-publisher-'));
  process.chdir(temporary);
});
beforeEach(async () => {
  await fs.rm('benchmark-comment', {recursive: true, force: true});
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
  const warnings = [];
  const calls = {workflow: 0, discovery: 0};
  const comments = [];
  const associated = [pr];
  const runs = [run];
  const workflow = {path: '.github/workflows/ci-nix.yaml'};
  const github = {
    rest: {
      actions: {
        getWorkflowRun: async () => ({data: structuredClone(run)}),
        getWorkflow: async () => { calls.workflow++; return {data: workflow}; },
        listWorkflowRuns: async () => runs,
        listWorkflowRunArtifacts: async () => artifacts,
      },
      pulls: {
        get: async args => ({data: structuredClone(associated.find(candidate => candidate.number === args.pull_number))}),
        list: async args => {
          calls.discovery++;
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
    core: {info: () => {}, warning: message => warnings.push(message), setOutput: (key, value) => { output[key] = value; }},
  };
  return {args, run, pr, artifacts, output, writes, warnings, comments, associated, runs, workflow, calls};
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

test('a different fork at the same commit and branch does not supersede this run', async () => {
  const f = fixture();
  f.runs.push({
    ...f.run, id: 102, run_number: 21,
    head_repository: {full_name: 'another-contributor/hydra', owner: {login: 'another-contributor'}},
  });
  await prepare(f.args);
  assert.equal(f.output.artifact_id, '55');
  await fs.writeFile('benchmark-comment/comment-body.md', '# Transaction costs\n');
  await publish(f.args);
  assert.equal(f.writes.length, 1);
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
  const text = '# End-to-end benchmark differences\n\nPartial results\n';
  await fs.writeFile('benchmark-comment/bench-e2e-diff.md', text);
  await publish(f.args);
  assert.equal(f.writes.length, 1);
  assert.equal(f.writes[0].body, text);
});

test('routes transaction cost reports to their dedicated artifact', async () => {
  const f = fixture();
  f.run.name = 'Compute cost differences';
  f.workflow.path = '.github/workflows/tx-cost-diff.yaml';
  f.artifacts[0].name = 'pr-comment-tx-cost-attempt-1';
  await prepare(f.args);
  assert.equal(f.output.artifact_id, '55');
});

const reportCases = [
  {
    name: 'CI', workflow: 'ci-nix.yaml', file: 'comment-body.md',
    text: '<details>\n<summary><b>Transaction costs</b></summary>\n\n| Cost | Value |\n| --- | --- |\n| Fee | 42 |\n\n</details>\n\n',
  },
  {
    name: 'Compute cost differences', workflow: 'tx-cost-diff.yaml', file: 'diff.md',
    text: '# Transaction cost differences\n\n| Cost | Change |\n| --- | --- |\n| Fee | +1 |\n',
  },
  {
    name: 'Compute e2e benchmark differences', workflow: 'bench-e2e-diff.yaml', file: 'bench-e2e-diff.md',
    text: '# End-to-end benchmark differences\n\n| Throughput | Change |\n| --- | --- |\n| TPS | +1 |\n\n[Workflow run](https://github.com/cardano-scaling/hydra/actions/runs/101)\n',
  },
];

for (const report of reportCases) {
  test(`${report.name}: creates and updates exactly the original report`, async () => {
    for (const update of [false, true]) {
      const f = fixture();
      f.run.name = report.name;
      f.workflow.path = '.github/workflows/' + report.workflow;
      f.comments.push({id: 8, user: {login: 'github-actions[bot]'}, body: '# Unrelated report'});
      f.comments.push({id: 9, user: {login: 'contributor'}, body: report.text});
      if (update) {
        f.comments.push({id: 10, user: {login: 'github-actions[bot]'}, body: '\n' + report.text});
      }
      await fs.writeFile(path.join('benchmark-comment', report.file), report.text);
      await publish(f.args);
      assert.equal(f.writes.length, 1);
      assert.equal(f.writes[0].kind, update ? 'update' : 'create');
      assert.equal(update ? f.writes[0].comment_id : f.writes[0].issue_number, update ? 10 : 42);
      assert.equal(f.writes[0].body, report.text);
      assert.deepEqual(f.warnings, []);
      assert.equal(f.calls.workflow, 1);
      assert.equal(f.calls.discovery, 1);
    }
  });
}

test('treats shell syntax and a UTF-8 BOM as report text', async () => {
  const f = fixture();
  const text = '\ufeff# Transaction costs\n$(touch executed)\n';
  await fs.writeFile('benchmark-comment/comment-body.md', text);
  await publish(f.args);
  assert.equal(f.writes[0].body, text);
  await assert.rejects(fs.stat('executed'), {code: 'ENOENT'});
});

test('publishes reports above 60000 bytes and at the old character limit unchanged', async () => {
  for (const text of ['x'.repeat(61000), 'x'.repeat(65536), '✓'.repeat(65536), '🚀'.repeat(32768)]) {
    const f = fixture();
    await fs.writeFile('benchmark-comment/comment-body.md', text);
    await publish(f.args);
    assert.equal(f.writes[0].body, text);
    assert.deepEqual(f.warnings, []);
  }
});

test('truncates long ASCII and Unicode reports exactly like the old comment action', async () => {
  const suffix = '...*[Comment body truncated]*';
  for (const character of ['x', '✓']) {
    for (const update of [false, true]) {
      const f = fixture();
      if (update) {
        f.comments.push({id: 10, user: {login: 'github-actions[bot]'}, body: 'Transaction costs'});
      }
      await fs.writeFile('benchmark-comment/comment-body.md', character.repeat(65537));
      await publish(f.args);
      assert.equal(f.writes[0].kind, update ? 'update' : 'create');
      assert.equal(f.writes[0].body, character.repeat(65536 - suffix.length) + suffix);
      assert.equal(f.writes[0].body.length, 65536);
      assert.deepEqual(f.warnings, ['Comment body is too long. Truncating to 65536 characters.']);
    }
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

test('rechecks run freshness after reading results, before posting', async () => {
  for (const change of [
    f => { f.pr.state = 'closed'; },
    f => { f.run.status = 'in_progress'; },
    f => { f.run.run_attempt++; },
    f => { f.run.conclusion = 'cancelled'; },
    f => { f.runs.push({...f.run, id: 102, run_number: 21}); },
  ]) {
    const f = fixture();
    await fs.writeFile('benchmark-comment/comment-body.md', '# Transaction costs\n');
    f.args.github.rest.issues.listComments = async () => {
      change(f);
      return [];
    };
    await publish(f.args);
    assert.deepEqual(f.writes, []);
  }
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

test('rejects empty, oversized and non-UTF-8 report files', async () => {
  for (const content of ['', 'x'.repeat(1024 * 1024 + 1), Buffer.from([0xff])]) {
    const f = fixture();
    await fs.writeFile('benchmark-comment/comment-body.md', content);
    await assert.rejects(publish(f.args));
    assert.deepEqual(f.writes, []);
  }
});

test('rejects symlinks in place of the report', async () => {
  const f = fixture();
  await fs.writeFile('outside.md', '# Outside');
  await fs.symlink('../outside.md', 'benchmark-comment/comment-body.md');
  await assert.rejects(publish(f.args), /regular file/);
  assert.deepEqual(f.writes, []);
});
