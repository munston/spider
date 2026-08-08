import * as fs from 'node:fs';
import * as path from 'node:path';
import { integer, parseArgs, required, value } from './args';
import { repoRoot } from './git';
import { nowIso, readJson, writeJson } from './process';

const FORMAT = 'LS_FORK_ACCELERATOR_V1';
const NAME_RE = /^[A-Za-z0-9][A-Za-z0-9._-]*$/;
const DEFAULT_AGENTS = ['ed', 'edd', 'eddy'];

interface AgentCell {
  responsibility: string;
  owned_paths: string[];
  lookahead: string;
  plan: string;
  patch_goal: string;
  notes: string;
  attempts: Array<Record<string, unknown>>;
  accepted: Record<string, unknown> | null;
}

interface Slot {
  index: number;
  objective: string;
  status: string;
  agents: Record<string, AgentCell>;
}

interface AcceleratorState {
  format: string;
  name: string;
  gizmo: string;
  gadget: string;
  agents: string[];
  global_objective: string;
  created_at: string;
  updated_at?: string;
  cursor: { slot: number };
  rules: string[];
  slots: Slot[];
}

function clean(kind: string, raw: string): string {
  const name = raw.trim();
  if (!NAME_RE.test(name)) throw new Error(`invalid ${kind}: ${raw}`);
  return name;
}

function statePath(root: string, gizmo: string, gadget: string, name: string): string {
  return path.join(root, 'forks', 'accelerators', clean('gizmo', gizmo), clean('gadget', gadget), `${clean('accelerator', name)}.json`);
}

function template(): AgentCell {
  return { responsibility: '', owned_paths: [], lookahead: '', plan: '', patch_goal: '', notes: '', attempts: [], accepted: null };
}

function makeSlot(index: number, agents: string[]): Slot {
  return { index, objective: '', status: 'open', agents: Object.fromEntries(agents.map(agent => [agent, template()])) };
}

function load(gizmo: string, gadget: string, name: string): AcceleratorState {
  const file = statePath(repoRoot(), gizmo, gadget, name);
  if (!fs.existsSync(file)) throw new Error(`missing accelerator: ${file}`);
  const state = readJson<AcceleratorState>(file);
  if (state.format !== FORMAT) throw new Error(`invalid accelerator format: ${file}`);
  return state;
}

function save(state: AcceleratorState): string {
  state.updated_at = nowIso();
  const file = statePath(repoRoot(), state.gizmo, state.gadget, state.name);
  writeJson(file, state);
  return file;
}

function slot(state: AcceleratorState, index: number): Slot {
  const found = state.slots.find(item => item.index === index);
  if (!found) throw new Error(`unknown slot: ${index}`);
  return found;
}

function cell(state: AcceleratorState, agent: string, index: number): AgentCell {
  const found = slot(state, index).agents[agent];
  if (!found) throw new Error(`agent ${agent} is not active in slot ${index}`);
  return found;
}

function collisions(target: Slot): Array<[string, string[]]> {
  const owners = new Map<string, string[]>();
  for (const [agent, item] of Object.entries(target.agents)) {
    for (const owned of item.owned_paths) owners.set(owned, [...(owners.get(owned) ?? []), agent]);
  }
  return [...owners.entries()].filter(([, agents]) => agents.length > 1);
}

function textOption(args: ReturnType<typeof parseArgs>, name: string): string | undefined {
  const direct = value(args, `--${name}`);
  const file = value(args, `--${name}-file`);
  if (direct !== undefined && file !== undefined) throw new Error(`use either --${name} or --${name}-file`);
  return file ? fs.readFileSync(file, 'utf8') : direct;
}

export function acceleratorCli(argv: string[]): number {
  const command = argv[0];
  const args = parseArgs(argv.slice(1));
  const [gizmo, gadget, name, ...rest] = args.positional;
  if (!command) throw new Error('missing accelerator command');
  if (command === 'init') {
    const agentIndex = argv.indexOf('--agents');
    const agents: string[] = [];
    if (agentIndex >= 0) {
      for (let index = agentIndex + 1; index < argv.length && !argv[index].startsWith('--'); index += 1) agents.push(argv[index]);
    }
    if (!agents.length) agents.push(...DEFAULT_AGENTS);
    const count = integer(value(args, '--slots'), 7);
    const file = statePath(repoRoot(), required(gizmo, 'gizmo'), required(gadget, 'gadget'), required(name, 'name'));
    if (fs.existsSync(file) && !args.flags.has('--force')) throw new Error(`accelerator already exists: ${file}`);
    const state: AcceleratorState = {
      format: FORMAT, name: clean('name', name), gizmo: clean('gizmo', gizmo), gadget: clean('gadget', gadget),
      agents, global_objective: textOption(args, 'objective') ?? '', created_at: nowIso(), cursor: { slot: 1 },
      rules: [
        'Each agent keeps a distinct responsibility track.',
        'For every turn, each agent maintains current implementation, next-slot complete plan, and plus-two lookahead.',
        'Compile or verification failures enter an attempt loop for the same slot.',
        'A slot advances only after every active agent has an accepted patch or is explicitly marked skipped.',
        'JSON landing records replay history; lane propagation belongs to audited amalgamation.',
      ],
      slots: Array.from({ length: count }, (_, index) => makeSlot(index + 1, agents)),
    };
    console.log(save(state));
    return 0;
  }
  const state = load(required(gizmo, 'gizmo'), required(gadget, 'gadget'), required(name, 'name'));
  if (command === 'status') {
    const targets = args.flags.has('--all') ? state.slots : [slot(state, state.cursor.slot)];
    console.log(`${state.gizmo}/${state.gadget} accelerator ${state.name} current=${state.cursor.slot}`);
    for (const item of targets) {
      console.log(`slot ${item.index}: ${item.status} ${item.objective}`);
      for (const [agent, itemCell] of Object.entries(item.agents)) {
        console.log(`  ${agent}: ${itemCell.accepted ? 'accepted' : 'open'} attempts=${itemCell.attempts.length}`);
      }
      for (const [owned, agents] of collisions(item)) console.log(`  collision ${owned}: ${agents.join(', ')}`);
    }
    return 0;
  }
  if (command === 'set-slot') {
    const index = Number.parseInt(required(rest[0], 'slot'), 10);
    const target = slot(state, index);
    target.objective = textOption(args, 'objective') ?? target.objective;
    target.status = value(args, '--status', target.status) as string;
    console.log(save(state));
    return 0;
  }
  if (command === 'set-agent') {
    const agent = required(rest[0], 'agent');
    const index = Number.parseInt(required(rest[1], 'slot'), 10);
    const target = cell(state, agent, index);
    target.responsibility = textOption(args, 'responsibility') ?? target.responsibility;
    target.owned_paths = value(args, '--paths')?.split(',').map(item => item.trim()).filter(Boolean) ?? target.owned_paths;
    target.lookahead = textOption(args, 'lookahead') ?? target.lookahead;
    target.plan = textOption(args, 'plan') ?? target.plan;
    target.patch_goal = textOption(args, 'patch-goal') ?? target.patch_goal;
    target.notes = textOption(args, 'notes') ?? target.notes;
    console.log(save(state));
    return 0;
  }
  if (command === 'attempt') {
    const agent = required(rest[0], 'agent');
    const index = Number.parseInt(required(rest[1], 'slot'), 10);
    cell(state, agent, index).attempts.push({
      created_at: nowIso(),
      status: value(args, '--status', 'draft'),
      patch: value(args, '--patch'),
      json_patch_sha256: value(args, '--json-patch-sha256'),
      verification: value(args, '--verification'),
      error: textOption(args, 'error') ?? '',
      note: textOption(args, 'note') ?? '',
    });
    console.log(save(state));
    return 0;
  }
  if (command === 'accept') {
    const agent = required(rest[0], 'agent');
    const index = Number.parseInt(required(rest[1], 'slot'), 10);
    cell(state, agent, index).accepted = {
      created_at: nowIso(), skipped: args.flags.has('--skip'), patch: value(args, '--patch'),
      json_patch_sha256: value(args, '--json-patch-sha256'), ledger_path: value(args, '--ledger-path'),
      sequence: value(args, '--sequence') ? Number.parseInt(value(args, '--sequence') as string, 10) : undefined,
      note: textOption(args, 'note') ?? '',
    };
    console.log(save(state));
    return 0;
  }
  if (command === 'packet') {
    const agent = required(rest[0], 'agent');
    const index = integer(value(args, '--slot'), state.cursor.slot);
    const current = cell(state, agent, index);
    console.log(`${state.gizmo}/${state.gadget} ${state.name} slot ${index} agent ${agent}`);
    console.log(`objective: ${slot(state, index).objective}`);
    console.log(`responsibility: ${current.responsibility}`);
    console.log(`owned paths: ${current.owned_paths.join(', ')}`);
    console.log(`patch goal: ${current.patch_goal}`);
    console.log(`plan: ${current.plan}`);
    console.log(`lookahead: ${current.lookahead}`);
    console.log(`notes: ${current.notes}`);
    return 0;
  }
  if (command === 'advance') {
    const current = slot(state, state.cursor.slot);
    const ready = Object.values(current.agents).every(item => item.accepted !== null);
    if (!ready && !args.flags.has('--force')) throw new Error(`slot ${current.index} still has unaccepted agents`);
    current.status = 'complete';
    if (state.cursor.slot >= state.slots.length) throw new Error('already at final slot');
    state.cursor.slot += 1;
    console.log(save(state));
    return 0;
  }
  throw new Error(`unknown accelerator command: ${command}`);
}
