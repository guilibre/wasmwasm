import type { ExprNode, GraphNode, NodeKind, ScoreGraph, TransformEntry } from './conductor';
import { RandomStream } from './random_stream';
import { Rational, wire_to_number, type WireNumber } from './rational';

export type Direction = 'forward' | 'backward';

export type WireParams = Record<string, WireNumber | string>;
export type ScoreParams = Record<string, number | string>;

export interface TransformFrame {
    push_id: number;
    transforms: TransformEntry[];
    listen_channel?: string;
    tempo?: WireNumber;
    body_depth: number;
}

export interface BodyFrame {
    marker_id: number;
    body_entry_id: number;
    body_exit_id: number;
    remaining: number;
    outer_direction: Direction;
}

export interface WalkState {
    direction: Direction;
    score_params: ScoreParams;
    transform_stack: TransformFrame[];
    body_stack: BodyFrame[];
    skip_remaining: number;
    random: RandomStream;
    random_stack: RandomStream[];
}

export const SKIP: unique symbol = Symbol('skip');

class MissingParamError extends Error {}

function flip(direction: Direction): Direction {
    return direction === 'forward' ? 'backward' : 'forward';
}

function clip(value: number): number {
    return Math.max(0, Math.min(1, value));
}

function draw(probability: number, random: RandomStream): number {
    if (probability === 0 || probability === 1) return probability;
    return random.next() < probability ? 1 : 0;
}

function is_truthy(cond: ExprNode, params: ScoreParams, random: RandomStream): boolean {
    if (cond.kind === 'ident') return Object.prototype.hasOwnProperty.call(params, cond.name);
    return (eval_expr(cond, params, random) ?? 0) !== 0;
}

export function eval_expr(
    expr: ExprNode,
    params: ScoreParams,
    random: RandomStream,
): number | string | null | typeof SKIP {
    switch (expr.kind) {
        case 'number':
            return wire_to_number(expr.value);
        case 'string':
            return expr.value;
        case 'null':
            return null;
        case 'skip':
            return SKIP;
        case 'ident': {
            const value = params[expr.name];
            if (value === undefined)
                throw new MissingParamError(
                    `conductor: parameter '${expr.name}' is not defined on this atom`,
                );
            return value;
        }
        case 'ternary':
            return is_truthy(expr.cond, params, random)
                ? eval_expr(expr.then, params, random)
                : eval_expr(expr.else, params, random);
        case 'binary': {
            const lhs = eval_expr(expr.lhs, params, random);
            const rhs = eval_expr(expr.rhs, params, random);
            if (lhs === SKIP || rhs === SKIP)
                throw new Error("conductor: 'skip' cannot be used as an operand");
            if (lhs === null || rhs === null)
                throw new Error("conductor: 'null' cannot be used as an operand");
            if (typeof lhs === 'number' && typeof rhs === 'number')
                switch (expr.op) {
                    case 'add':
                        return lhs + rhs;
                    case 'sub':
                        return lhs - rhs;
                    case 'mul':
                        return lhs * rhs;
                    case 'div':
                        if (rhs === 0) throw new Error('conductor: division by zero');
                        return lhs / rhs;
                    case 'mod':
                        if (rhs === 0) throw new Error('conductor: division by zero');
                        return lhs % rhs;
                    case 'pow':
                        return Math.pow(lhs, rhs);
                    case 'eq':
                        return lhs === rhs ? 1 : 0;
                    case 'neq':
                        return lhs !== rhs ? 1 : 0;
                    case 'lt':
                        return lhs < rhs ? 1 : 0;
                    case 'gt':
                        return lhs > rhs ? 1 : 0;
                    case 'lte':
                        return lhs <= rhs ? 1 : 0;
                    case 'gte':
                        return lhs >= rhs ? 1 : 0;
                    case 'and':
                        return draw(clip(lhs) * clip(rhs), random);
                    case 'or':
                        return draw(clip(lhs) + clip(rhs) - clip(lhs) * clip(rhs), random);
                    default:
                        throw new Error('invalid number operation');
                }
            if (typeof lhs === 'string' && typeof rhs === 'string')
                switch (expr.op) {
                    case 'add':
                        return lhs + rhs;
                    case 'eq':
                        return lhs === rhs ? 1 : 0;
                    case 'neq':
                        return lhs !== rhs ? 1 : 0;
                    default:
                        throw new Error('invalid string operation');
                }

            throw new Error(`conductor: lhs has type ${typeof lhs} but rhs has type ${typeof rhs}`);
        }
    }
}

function to_score_params(params: WireParams): ScoreParams {
    const result: ScoreParams = {};
    for (const [name, value] of Object.entries(params))
        result[name] = typeof value === 'string' ? value : wire_to_number(value);
    return result;
}

function eval_transform(
    transform: TransformEntry,
    params: WireParams,
    is_rest: boolean,
    random: RandomStream,
): number | string | null | typeof SKIP {
    try {
        return eval_expr(transform.expr, to_score_params(params), random);
    } catch (e) {
        if (is_rest && e instanceof MissingParamError) return SKIP;
        throw e;
    }
}

export interface ResolvedEvent {
    score_params: ScoreParams;
    dur_beats: Rational;
    instrument: string | null;
}

export function resolve_event(
    node: GraphNode,
    state: WalkState,
    signals: Map<string, WireParams>,
): ResolvedEvent {
    const is_rest = node.rest === true;
    let params: WireParams = node.params ?? {};
    for (let i = state.transform_stack.length - 1; i >= 0; i--) {
        const frame = state.transform_stack[i];
        if (frame.listen_channel !== undefined) {
            params = { ...params, ...signals.get(frame.listen_channel) };
            continue;
        }
        for (const transform of frame.transforms) {
            const value = eval_transform(transform, params, is_rest, state.random);
            if (value === SKIP) continue;
            params = { ...params };
            if (value === null) delete params[transform.paramName];
            else params[transform.paramName] = value;
        }
    }
    const { dur, instrument } = params;
    return {
        score_params: to_score_params(params),
        dur_beats:
            dur === undefined || typeof dur === 'string' ? Rational.ZERO : Rational.from_wire(dur),
        instrument: !is_rest && typeof instrument === 'string' && instrument ? instrument : null,
    };
}

export function active_tempo(state: WalkState, score_tempo: number): number {
    for (let i = state.transform_stack.length - 1; i >= 0; i--) {
        const { tempo } = state.transform_stack[i];
        if (tempo !== undefined) return wire_to_number(tempo);
    }
    return score_tempo;
}

export class ScoreWalker {
    readonly nodes_by_id: Map<number, GraphNode>;
    private readonly prev_of: Map<number, number[]>;
    private readonly push_of_pop: Map<number, number>;
    private readonly root_random: RandomStream;

    constructor(graph: ScoreGraph) {
        this.nodes_by_id = new Map(graph.nodes.map((n) => [n.id, n]));
        this.prev_of = new Map();
        for (const node of graph.nodes) {
            for (const succ of node.next) {
                const preds = this.prev_of.get(succ);
                if (preds) preds.push(node.id);
                else this.prev_of.set(succ, [node.id]);
            }
        }
        this.push_of_pop = new Map(
            Object.entries(graph.transformPopOfPush).map(([push_id, pop_id]) => [
                pop_id,
                Number(push_id),
            ]),
        );
        this.root_random =
            graph.seed === undefined ? RandomStream.unseeded() : RandomStream.from_seed(graph.seed);
    }

    initial_state(entry_index: number): WalkState {
        return {
            direction: 'forward',
            score_params: {},
            transform_stack: [],
            body_stack: [],
            skip_remaining: 0,
            random: this.root_random.split(entry_index),
            random_stack: [],
        };
    }

    node(id: number): GraphNode {
        const node = this.nodes_by_id.get(id);
        if (!node) throw new Error(`conductor: unknown node id ${id}`);
        return node;
    }

    succs_of(node: GraphNode, direction: Direction): number[] {
        return direction === 'backward' ? (this.prev_of.get(node.id) ?? []) : node.next;
    }

    effective_kind(node: GraphNode, direction: Direction): NodeKind {
        if (direction === 'forward') return node.kind;
        if (node.kind === 'fork') return 'join';
        if (node.kind === 'join') return 'fork';
        if (node.kind === 'transform_push') return 'transform_pop';
        if (node.kind === 'transform_pop') return 'transform_push';
        return node.kind;
    }

    join_arity(node: GraphNode): number {
        return node.kind === 'fork' ? node.next.length : (node.joinArity ?? 1);
    }

    fork_states(node: GraphNode, state: WalkState): { node_id: number; state: WalkState }[] {
        const branches = this.succs_of(node, state.direction);
        const continuation = state.random.split(branches.length);
        return branches.map((node_id, index) => ({
            node_id,
            state: {
                direction: state.direction,
                score_params: state.score_params,
                transform_stack: state.transform_stack,
                body_stack: state.body_stack,
                skip_remaining: state.skip_remaining,
                random: state.random.split(index),
                random_stack: [...state.random_stack, continuation],
            },
        }));
    }

    after_join(node: GraphNode, state: WalkState): number | null {
        const continuation = state.random_stack[state.random_stack.length - 1];
        if (continuation) {
            state.random = continuation;
            state.random_stack = state.random_stack.slice(0, -1);
        }
        return this.next_after(node.id, state);
    }

    next_after(node_id: number, state: WalkState): number | null {
        const frame = state.body_stack[state.body_stack.length - 1];
        if (frame !== undefined && frame.body_exit_id === node_id) {
            const outer = state.body_stack.slice(0, -1);
            if (frame.remaining > 0) {
                state.body_stack = [...outer, { ...frame, remaining: frame.remaining - 1 }];
                return frame.body_entry_id;
            }
            state.body_stack = outer;
            state.direction = frame.outer_direction;
            return this.next_after(frame.marker_id, state);
        }
        const succs = this.succs_of(this.node(node_id), state.direction);
        return succs.length === 0 ? null : succs[0];
    }

    step(node: GraphNode, state: WalkState): number | null {
        switch (this.effective_kind(node, state.direction)) {
            case 'repeat':
                return this.enter_body(
                    node,
                    state,
                    node.repeatBodyEntryId!,
                    node.repeatBodyExitId!,
                    state.direction,
                    node.repeatCount! - 1,
                );
            case 'reverse':
                return this.enter_body(
                    node,
                    state,
                    node.reverseBodyEntryId!,
                    node.reverseBodyExitId!,
                    flip(state.direction),
                    0,
                );
            case 'skip':
                state.skip_remaining += node.skipCount!;
                break;
            case 'transform_push':
                this.push_transform(node, state);
                break;
            case 'transform_pop':
                this.pop_transform(node, state);
                break;
            case 'branch':
                if (state.direction === 'backward') break;
                return node.next[is_truthy(node.cond!, state.score_params, state.random) ? 0 : 1];
            case 'merge':
                if (state.direction === 'forward') break;
                return is_truthy(node.cond!, state.score_params, state.random)
                    ? node.mergeThenExitId!
                    : node.mergeElseExitId!;
        }
        return this.next_after(node.id, state);
    }

    next_legato_id(state_node_id: number, state: WalkState): number | undefined {
        const probe = { ...state };
        const visited = new Set<number>();
        let node_id = this.next_after(state_node_id, probe);
        while (node_id !== null && !visited.has(node_id)) {
            visited.add(node_id);
            const node = this.node(node_id);
            const kind = this.effective_kind(node, probe.direction);
            if (kind === 'legato') return node.legatoId;
            if (kind === 'state' || kind === 'fork' || kind === 'join') return undefined;
            if (node.cond !== undefined && (kind === 'branch') === (probe.direction === 'forward'))
                return undefined;
            node_id = this.step(node, probe);
        }
        return undefined;
    }

    private enter_body(
        marker: GraphNode,
        state: WalkState,
        entry_id: number,
        exit_id: number,
        direction: Direction,
        remaining: number,
    ): number {
        const [body_entry_id, body_exit_id] =
            direction === 'forward' ? [entry_id, exit_id] : [exit_id, entry_id];
        state.body_stack = [
            ...state.body_stack,
            {
                marker_id: marker.id,
                body_entry_id,
                body_exit_id,
                remaining,
                outer_direction: state.direction,
            },
        ];
        state.direction = direction;
        return body_entry_id;
    }

    private push_id_of(node: GraphNode): number | undefined {
        return node.kind === 'transform_push' ? node.id : this.push_of_pop.get(node.id);
    }

    private push_transform(node: GraphNode, state: WalkState): void {
        const push_id = this.push_id_of(node);
        if (push_id === undefined) return;
        const push = this.node(push_id);
        state.transform_stack = [
            ...state.transform_stack,
            {
                push_id: push.id,
                transforms: push.transforms ?? [],
                listen_channel: push.listenChannel,
                tempo: push.tempo,
                body_depth: state.body_stack.length,
            },
        ];
    }

    private pop_transform(node: GraphNode, state: WalkState): void {
        const push_id = this.push_id_of(node);
        const index = state.transform_stack.findLastIndex((frame) => frame.push_id === push_id);
        if (index === -1) return;
        const { body_depth } = state.transform_stack[index];
        state.transform_stack = state.transform_stack.slice(0, index);
        if (state.body_stack.length > body_depth)
            state.body_stack = state.body_stack.slice(0, body_depth);
    }
}
