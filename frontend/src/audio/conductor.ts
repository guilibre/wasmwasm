export type NodeKind =
    | 'state'
    | 'fork'
    | 'join'
    | 'passthrough'
    | 'transform_push'
    | 'transform_pop'
    | 'branch'
    | 'merge'
    | 'signal_emit'
    | 'reverse'
    | 'legato'
    | 'skip'
    | 'repeat';

export type BinOp =
    | 'add'
    | 'sub'
    | 'mul'
    | 'div'
    | 'mod'
    | 'pow'
    | 'eq'
    | 'neq'
    | 'lt'
    | 'gt'
    | 'lte'
    | 'gte'
    | 'and'
    | 'or';

import { to_seconds, wire_to_number, type WireNumber } from './rational';
import {
    active_tempo,
    resolve_event,
    ScoreWalker,
    type WalkState,
    type WireParams,
} from './score_walk';

export type ExprNode =
    | { kind: 'number'; value: WireNumber }
    | { kind: 'string'; value: string }
    | { kind: 'null' }
    | { kind: 'skip' }
    | { kind: 'ident'; name: string }
    | { kind: 'ternary'; cond: ExprNode; then: ExprNode; else: ExprNode }
    | { kind: 'binary'; op: BinOp; lhs: ExprNode; rhs: ExprNode };

export interface TransformEntry {
    paramName: string;
    expr: ExprNode;
}

export interface GraphNode {
    id: number;
    kind: NodeKind;
    params?: Record<string, WireNumber | string>;
    rest?: boolean;
    joinArity?: number;
    transforms?: TransformEntry[];
    listenChannel?: string;
    tempo?: WireNumber;
    cond?: ExprNode;
    mergeThenExitId?: number;
    mergeElseExitId?: number;
    signalId?: string;
    reverseBodyEntryId?: number;
    reverseBodyExitId?: number;
    legatoId?: number;
    skipCount?: number;
    repeatBodyEntryId?: number;
    repeatBodyExitId?: number;
    repeatCount?: number;
    next: number[];
}

export interface ScoreScale {
    name: string;
    values: number[];
}

export interface ScoreGraph {
    version: number;
    tempo?: WireNumber;
    seed?: number;
    scales: ScoreScale[];
    nodes: GraphNode[];
    entries: number[][];
    transformPopOfPush: Record<number, number>;
}

export interface InstrumentExports {
    instantiate: (id: number) => number;
    set_param: (id: number, index: number, value: number) => number;
}

export type ParamIndex = Record<string, Record<string, number>>;
export type InstrumentExportsMap = Record<string, InstrumentExports>;

export interface TokenParams {
    instrument_id: string | null;
    params: Record<string, number | string>;
}

export interface InstrumentCallbackHandler {
    call(p: Record<string, number | string>, ap: TokenParams[]): Record<string, number>;
}

export type InstrumentCallbackMap = Record<string, new () => InstrumentCallbackHandler>;

interface Token extends TokenParams {
    node_id: number;
    state: WalkState;
    seconds_remaining: number;
    seconds_remaining_error: number;
    instance_id: number;
    pending_legato_id?: number;
}

function kahan_subtract(value: number, amount: number, error: number): [number, number] {
    const y = amount + error;
    const t = value - y;
    const new_error = t - value + y;
    return [t, new_error];
}

function make_token(node_id: number, state: WalkState): Token {
    return {
        node_id,
        state,
        seconds_remaining: 0,
        seconds_remaining_error: 0,
        instance_id: -1,
        instrument_id: null,
        params: {},
    };
}

const max_steps_per_tick = 64;
const global_instance_id = 0;

export class Conductor {
    private readonly walker: ScoreWalker;
    private readonly param_index: ParamIndex;
    private readonly exports: InstrumentExportsMap;
    private readonly sample_rate: number;
    private readonly instrument_callback_handlers: Record<string, InstrumentCallbackHandler>;
    private readonly has_score_tempo: boolean;

    private bpm: number;
    private next_instance_id = 0;
    private tokens: Token[] = [];
    private join_arrivals: Map<number, number> = new Map();
    private legato_voices: Map<number, { instance_id: number; instrument_id: string }> = new Map();
    private signals: Map<string, WireParams> = new Map();

    constructor(
        graph: ScoreGraph,
        param_index: ParamIndex,
        exports: InstrumentExportsMap,
        sample_rate: number,
        bpm: number,
        instrument_callbacks: InstrumentCallbackMap = {},
    ) {
        this.walker = new ScoreWalker(graph);
        this.param_index = param_index;
        this.exports = exports;
        this.sample_rate = sample_rate;
        const global_exports = this.exports['global'];
        if (global_exports) global_exports.instantiate(global_instance_id);
        this.has_score_tempo = graph.tempo !== undefined;
        this.bpm = graph.tempo === undefined ? bpm : wire_to_number(graph.tempo);
        this.instrument_callback_handlers = Object.fromEntries(
            Object.entries(instrument_callbacks).map(([instrument_id, ctor]) => [
                instrument_id,
                new ctor(),
            ]),
        );

        const initial = graph.entries
            .flat()
            .map((node_id, index) => make_token(node_id, this.walker.initial_state(index)));
        this.tokens = this.resolve_ready(initial);
    }

    set_bpm(bpm: number): void {
        if (!this.has_score_tempo) this.bpm = bpm;
    }

    tick(num_samples: number): void {
        const seconds_this_tick = num_samples / this.sample_rate;
        const tokens = this.tokens;
        let first_due = -1;
        for (let i = 0; i < tokens.length; i++) {
            const [next, next_error] = kahan_subtract(
                tokens[i].seconds_remaining,
                seconds_this_tick,
                tokens[i].seconds_remaining_error,
            );
            tokens[i].seconds_remaining = next;
            tokens[i].seconds_remaining_error = next_error;
            if (first_due === -1 && tokens[i].seconds_remaining <= 0) first_due = i;
        }
        if (first_due === -1) return;

        const ready: Token[] = [];
        let write = first_due;
        for (let i = first_due; i < tokens.length; i++) {
            const token = tokens[i];
            if (token.seconds_remaining <= 0) {
                this.destroy_instance(token);
                if (this.advance_past_current_node(token)) ready.push(token);
            } else {
                tokens[write++] = token;
            }
        }
        tokens.length = write;

        for (const token of this.resolve_ready(ready)) tokens.push(token);
    }

    destroy_all(): void {
        for (const token of this.tokens) this.destroy_instance(token);
        this.tokens = [];
        this.join_arrivals.clear();
        this.legato_voices.clear();
    }

    private resolve_ready(initial_queue: Token[]): Token[] {
        const queue = initial_queue;
        const resolved: Token[] = [];
        let steps = 0;
        let read = 0;
        while (read < queue.length) {
            const token = queue[read++];
            if (++steps > max_steps_per_tick) {
                throw new Error('conductor: exceeded max steps per tick (instant loop?)');
            }
            for (const t of this.walk_forward(token)) {
                if (t.seconds_remaining <= 0) {
                    if (this.advance_past_current_node(t)) queue.push(t);
                } else {
                    resolved.push(t);
                }
            }
        }
        return resolved;
    }

    private advance_past_current_node(token: Token): boolean {
        const next = this.walker.next_after(token.node_id, token.state);
        if (next === null) return false;
        token.node_id = next;
        return true;
    }

    private destroy_instance(token: Token): void {
        if (token.instance_id === -1 || token.instrument_id === null) return;
        token.instance_id = -1;
        token.instrument_id = null;
    }

    private walk_forward(token: Token): Token[] {
        const { walker } = this;
        const { state } = token;
        const visited = new Set<number>();
        let body_stack = state.body_stack;
        let node_id: number | null = token.node_id;
        while (node_id !== null) {
            if (state.body_stack !== body_stack) {
                body_stack = state.body_stack;
                visited.clear();
            }
            if (visited.has(node_id))
                throw new Error(
                    `conductor: graph cycle with no state node (zero-duration infinite loop at node ${node_id})`,
                );
            visited.add(node_id);

            const node = walker.node(node_id);
            const kind = walker.effective_kind(node, state.direction);

            if (kind === 'state') {
                if (state.skip_remaining > 0) {
                    state.skip_remaining -= 1;
                    visited.clear();
                    node_id = walker.next_after(node.id, state);
                    continue;
                }
                token.node_id = node.id;
                this.enter_state(token, node);
                return [token];
            }

            if (kind === 'fork')
                return walker
                    .fork_states(node, state)
                    .flatMap((child) => this.walk_forward(make_token(child.node_id, child.state)));

            if (kind === 'join') {
                const arrived = (this.join_arrivals.get(node.id) ?? 0) + 1;
                if (arrived < walker.join_arity(node)) {
                    this.join_arrivals.set(node.id, arrived);
                    return [];
                }
                this.join_arrivals.set(node.id, 0);
                node_id = walker.after_join(node, state);
                continue;
            }

            if (kind === 'legato') token.pending_legato_id = node.legatoId;
            if (kind === 'signal_emit') this.signals.set(node.signalId!, node.params ?? {});
            node_id = walker.step(node, state);
        }
        return [];
    }

    private enter_state(token: Token, node: GraphNode): void {
        const legato_id = token.pending_legato_id;
        token.pending_legato_id = undefined;

        const { score_params, dur_beats, instrument } = resolve_event(
            node,
            token.state,
            this.signals,
        );
        const dur_seconds = to_seconds(dur_beats, active_tempo(token.state, this.bpm));
        token.state.score_params = score_params;
        token.params = { ...score_params };
        if (typeof token.params.dur === 'number') token.params.dur = dur_seconds;
        token.seconds_remaining += dur_seconds;

        if (!instrument) return;
        const exports = this.exports[instrument];
        if (!exports) {
            if (instrument === 'global') return;
            throw new Error(`conductor: unknown instrument '${instrument}'`);
        }

        let id: number;
        if (instrument === 'global') {
            id = global_instance_id;
        } else {
            const existing_voice =
                legato_id !== undefined ? this.legato_voices.get(legato_id) : undefined;
            const reuse_voice =
                existing_voice !== undefined && existing_voice.instrument_id === instrument;

            if (reuse_voice) {
                id = existing_voice.instance_id;
            } else {
                id = this.next_instance_id;
                const result = exports.instantiate(id);
                if (result < 0)
                    throw new Error(
                        `conductor: failed to instantiate instrument '${instrument}' (no free slot)`,
                    );
                ++this.next_instance_id;
                if (this.next_instance_id >= 128) this.next_instance_id = 0;
            }
        }

        token.instance_id = id;
        token.instrument_id = instrument;

        if (instrument !== 'global') {
            const next_legato_id = this.walker.next_legato_id(node.id, token.state);
            if (next_legato_id !== undefined) {
                this.legato_voices.set(next_legato_id, {
                    instance_id: id,
                    instrument_id: instrument,
                });
                token.params['legato'] = 1;
            } else {
                if (legato_id !== undefined) this.legato_voices.delete(legato_id);
                token.params['legato'] = 0;
            }
        }

        const index_table = this.param_index[instrument] ?? {};
        const handler = this.instrument_callback_handlers[instrument];
        const params = handler ? handler.call(token.params, this.tokens) : token.params;
        for (const [name, value] of Object.entries(params)) {
            const index = index_table[name];
            if (index === undefined) continue;
            if (typeof value !== 'number' || Number.isNaN(value)) {
                throw new Error(
                    `conductor: instrument callback for '${instrument}' did not return a number for '${name}'`,
                );
            }
            exports.set_param(id, index, value);
        }
    }
}
