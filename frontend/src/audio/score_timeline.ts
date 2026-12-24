import type { GraphNode, ScoreGraph } from './conductor';
import { Rational, to_seconds, wire_to_number } from './rational';
import {
    active_tempo,
    resolve_event,
    ScoreWalker,
    type ScoreParams,
    type WalkState,
    type WireParams,
} from './score_walk';

export interface TracedNote {
    start_seconds: number;
    dur_seconds: number;
    start_beats: Rational;
    dur_beats: Rational;
    freq: number;
    instrument?: string;
    params: Record<string, number | string>;
}

export interface CycleResult {
    events: TracedNote[];
    has_next: boolean;
}

export type TraceResult =
    | { kind: 'linear'; events: TracedNote[]; truncated: boolean }
    | {
          kind: 'cyclic';
          cycle_count: number;
          hit_cap: boolean;
          get_cycle: (index: number) => CycleResult;
      };

const MAX_EVENTS = 5000;
const MAX_CYCLES = 200;
const MAX_TOKEN_STEPS = 20000;

interface SimToken {
    node_id: number;
    state: WalkState;
    time: Rational;
    is_root: boolean;
    cycle_index: number;
    own_visited: Set<number>;
}

interface TaggedEvent extends TracedNote {
    cycle_index: number;
}

function strip_cycle_index(e: TaggedEvent): TracedNote {
    return {
        start_seconds: e.start_seconds,
        dur_seconds: e.dur_seconds,
        start_beats: e.start_beats,
        dur_beats: e.dur_beats,
        freq: e.freq,
        instrument: e.instrument,
        params: e.params,
    };
}

function resolve_freq(params: ScoreParams, graph: ScoreGraph): number {
    if (typeof params.freq === 'number') return params.freq;
    if (
        typeof params.degree !== 'number' ||
        typeof params.octave !== 'number' ||
        typeof params.scale !== 'number'
    )
        return 0;
    const scale = graph.scales[params.scale];
    if (!scale || scale.values.length === 0) return 0;
    const n = scale.values.length;
    const idx = ((params.degree % n) + n) % n;
    return (
        440 *
        scale.values[idx] *
        Math.pow(2, Math.floor(params.degree / n)) *
        Math.pow(2, params.octave)
    );
}

export class ScoreTracer {
    private readonly graph: ScoreGraph;
    private readonly bpm: number;
    private readonly start_node_id: number;
    private readonly stop_after_node_id: number | undefined;

    constructor(
        graph: ScoreGraph,
        bpm: number,
        start_node_id: number,
        stop_after_node_id?: number,
    ) {
        this.graph = graph;
        this.bpm = graph.tempo === undefined ? bpm : wire_to_number(graph.tempo);
        this.start_node_id = start_node_id;
        this.stop_after_node_id = stop_after_node_id;
    }

    trace(): TraceResult {
        const walker = new ScoreWalker(this.graph);
        const score_tempo = Rational.from_wire(this.bpm);
        const events: TaggedEvent[] = [];
        const signals = new Map<string, WireParams>();
        const join_arrivals = new Map<number, number>();
        const root_visited_in_cycle = new Set<number>();
        let current_cycle_index = 0;
        let cyclic = false;
        let truncated = false;
        let hit_cap = false;
        let reached_stop = false;

        const mark_visit = (token: SimToken, node_id: number): boolean => {
            if (!token.is_root) {
                if (token.own_visited.has(node_id)) return false;
                token.own_visited.add(node_id);
                return true;
            }
            if (root_visited_in_cycle.has(node_id)) {
                cyclic = true;
                current_cycle_index++;
                root_visited_in_cycle.clear();
                if (current_cycle_index >= MAX_CYCLES) {
                    hit_cap = true;
                    return false;
                }
            }
            root_visited_in_cycle.add(node_id);
            token.cycle_index = current_cycle_index;
            return true;
        };

        const enter_state = (token: SimToken, node: GraphNode): SimToken[] => {
            if (!mark_visit(token, node.id)) return [];
            const { score_params, dur_beats, instrument } = resolve_event(
                node,
                token.state,
                signals,
            );
            const local_tempo = active_tempo(token.state, this.bpm);
            const dur_seconds = to_seconds(dur_beats, local_tempo);
            const score_beats = dur_beats.mul(score_tempo).div(Rational.from_wire(local_tempo));
            const params = { ...score_params };
            if (typeof params.dur === 'number') params.dur = dur_seconds;
            events.push({
                start_seconds: to_seconds(token.time, this.bpm),
                dur_seconds,
                start_beats: token.time,
                dur_beats: score_beats,
                freq: resolve_freq(params, this.graph),
                instrument: instrument ?? undefined,
                params,
                cycle_index: token.cycle_index,
            });
            token.state.score_params = score_params;
            token.node_id = node.id;
            token.time = token.time.add(score_beats);

            if (node.id === this.stop_after_node_id) {
                reached_stop = true;
                return [];
            }
            return [token];
        };

        const walk = (token: SimToken): SimToken[] => {
            const { state } = token;
            const visited = new Set<number>();
            let body_stack = state.body_stack;
            let node_id: number | null = token.node_id;
            while (node_id !== null) {
                if (events.length >= MAX_EVENTS) {
                    truncated = true;
                    hit_cap = true;
                    return [];
                }
                if (state.body_stack !== body_stack) {
                    body_stack = state.body_stack;
                    visited.clear();
                }
                if (visited.has(node_id)) return [];
                visited.add(node_id);

                const node = walker.nodes_by_id.get(node_id);
                if (!node) return [];
                const kind = walker.effective_kind(node, state.direction);

                if (kind === 'state') {
                    if (state.skip_remaining === 0) return enter_state(token, node);
                    state.skip_remaining -= 1;
                    visited.clear();
                    node_id = walker.next_after(node.id, state);
                    continue;
                }

                if (kind === 'fork')
                    return walker.fork_states(node, state).flatMap((child) =>
                        walk({
                            ...child,
                            time: token.time,
                            is_root: false,
                            cycle_index: token.cycle_index,
                            own_visited: new Set(),
                        }),
                    );

                if (kind === 'join') {
                    const arrived = (join_arrivals.get(node.id) ?? 0) + 1;
                    if (arrived < walker.join_arity(node)) {
                        join_arrivals.set(node.id, arrived);
                        return [];
                    }
                    join_arrivals.set(node.id, 0);
                    node_id = walker.after_join(node, state);
                    continue;
                }

                if (kind === 'signal_emit') signals.set(node.signalId!, node.params ?? {});
                node_id = walker.step(node, state);
            }
            return [];
        };

        const live: SimToken[] = walk({
            node_id: this.start_node_id,
            state: walker.initial_state(0),
            time: Rational.ZERO,
            is_root: true,
            cycle_index: 0,
            own_visited: new Set(),
        });

        let steps = 0;
        while (live.length > 0) {
            if (++steps > MAX_TOKEN_STEPS) {
                truncated = true;
                break;
            }
            let min_i = 0;
            for (let i = 1; i < live.length; i++)
                if (live[i].time.lessThan(live[min_i].time)) min_i = i;
            const token = live[min_i];
            live.splice(min_i, 1);

            const next = walker.next_after(token.node_id, token.state);
            if (next === null) continue;
            token.node_id = next;
            live.push(...walk(token));
        }

        if (!cyclic || reached_stop) {
            return {
                kind: 'linear',
                events: events.map(strip_cycle_index),
                truncated,
            };
        }

        const cycle_count = current_cycle_index + 1;
        return {
            kind: 'cyclic',
            cycle_count,
            hit_cap,
            get_cycle: (index: number): CycleResult => ({
                events: events.filter((e) => e.cycle_index === index).map(strip_cycle_index),
                has_next: index + 1 < cycle_count,
            }),
        };
    }
}
