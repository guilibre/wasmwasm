import { NodeChangeset, EdgeChangeset } from '@xyflow/react';
import type { Edge, Node, NodeChange } from '@xyflow/react';
import { scan_arity, scan_params, parse_out_name, parse_in_name } from './code_scanning';
import {
    default_nodes,
    default_global_nodes,
    unique_instrument_id,
    in_node_id,
    sync_global_in_nodes,
} from './instrument_sync';
import type {
    OrchestraState,
    PatchState,
    PatchAction,
    HistoryState,
    InstrumentState,
    ScoreParamBindings,
    BlockData,
    PatchLink,
    SerializedOrchestra,
} from './patch_types';
import type { StringKey } from '../../i18n/strings';
import { get_default_code } from './templates';
import { fingerprint, to_export_data } from './patch_content';

const DEFAULT_EXAMPLE_INSTRUMENT_ID = 'Lead';

function make_default_instrument(): InstrumentState {
    const code = get_default_code('Example');
    const arity = scan_arity(code);
    const params = scan_params(code);
    const block_id = `block_example_default`;
    const block_node: Node = {
        id: block_id,
        type: 'block',
        position: { x: 0, y: -150 },
        data: { name: 'Example', code, ...arity, params } satisfies BlockData,
    };
    return {
        id: DEFAULT_EXAMPLE_INSTRUMENT_ID,
        nodes: [...default_nodes(), block_node],
        edges: [
            {
                id: `e_${block_id}_out_0_out_out_0`,
                source: block_id,
                sourceHandle: `out_0`,
                target: 'out',
                targetHandle: `out_0`,
                type: undefined,
            },
        ],
    };
}

const NO_HISTORY = new Set<PatchAction['type']>([
    'select',
    'set_view',
    'set_active_instrument',
    'apply_layout',
    'apply_global_layout',
    'undo',
    'redo',
]);

const STORAGE_KEY = 'wasmwasm_patch';
const DEFAULT_BPM = 120;

const DEFAULT_ORCHESTRA: OrchestraState = {
    bpm: DEFAULT_BPM,
    active_id: null,
    instruments: [],
    global_nodes: default_global_nodes(),
    global_edges: [],
};

const EMPTY_BASELINE = fingerprint(
    to_export_data({
        orchestra: DEFAULT_ORCHESTRA,
        score_source: '',
        score_param_bindings: {},
        global_callback_source: '',
    }),
);

function normalize_orchestra(orchestra: Partial<SerializedOrchestra>): OrchestraState {
    const instruments = (orchestra.instruments ?? []).map((i) => {
        const nodes = (i.nodes ?? default_nodes()).map((n) => ({ ...n, position: { x: 0, y: 0 } }));
        const has_instrument_in = nodes.some((n) => n.type === 'instrument_in');
        return {
            ...i,
            nodes: has_instrument_in
                ? nodes
                : [
                      ...nodes,
                      {
                          id: 'in',
                          type: 'instrument_in',
                          position: { x: 0, y: 200 },
                          data: { name: 'IN 2', num_channels: 2 },
                      },
                  ],
            edges: i.edges ?? [],
        };
    }) as InstrumentState[];
    const global_nodes = sync_global_in_nodes(
        instruments,
        (orchestra.global_nodes ?? default_global_nodes()).map((n) => ({
            ...n,
            position: { x: 0, y: 0 },
        })),
    );
    return {
        bpm: orchestra.bpm ?? DEFAULT_BPM,
        active_id: orchestra.active_id ?? null,
        instruments,
        global_nodes,
        global_edges: orchestra.global_edges ?? [],
    };
}

function normalize_score_param_bindings(
    bindings: ScoreParamBindings | undefined,
): ScoreParamBindings {
    const normalized: ScoreParamBindings = {};
    for (const [instrument_id, source] of Object.entries(bindings ?? {})) {
        if (typeof source === 'string') normalized[instrument_id] = source;
    }
    return normalized;
}

function load_initial_patch(): PatchState {
    try {
        const saved = localStorage.getItem(STORAGE_KEY);
        if (saved) {
            const {
                orchestra,
                score_source,
                score_param_bindings,
                global_callback_source,
                link,
                baseline,
            } = JSON.parse(saved);
            if (orchestra) {
                return {
                    orchestra: normalize_orchestra(orchestra),
                    selected_id: null,
                    view: 'global',
                    score_source: (score_source as string | undefined) ?? '',
                    score_param_bindings: normalize_score_param_bindings(score_param_bindings),
                    global_callback_source: (global_callback_source as string | undefined) ?? '',
                    load_serial: 0,
                    link: (link as PatchLink | null | undefined) ?? null,
                    baseline: (baseline as string | undefined) ?? EMPTY_BASELINE,
                };
            }
        }
    } catch (_e) {
        console.error(_e);
    }
    return {
        orchestra: DEFAULT_ORCHESTRA,
        selected_id: null,
        view: 'global',
        score_source: '',
        score_param_bindings: {},
        global_callback_source: '',
        load_serial: 0,
        link: null,
        baseline: EMPTY_BASELINE,
    };
}

export function load_initial(): HistoryState {
    return { past: [], present: load_initial_patch(), future: [], storage_error: null };
}

function get_active(state: PatchState): InstrumentState | undefined {
    return state.orchestra.instruments.find((i) => i.id === state.orchestra.active_id);
}

function map_active(state: PatchState, fn: (i: InstrumentState) => InstrumentState): PatchState {
    return {
        ...state,
        orchestra: {
            ...state.orchestra,
            instruments: state.orchestra.instruments.map((i) =>
                i.id === state.orchestra.active_id ? fn(i) : i,
            ),
        },
    };
}

function patch_reducer(state: PatchState, action: PatchAction): PatchState {
    switch (action.type) {
        case 'nodes_change': {
            const active = get_active(state);
            if (!active) return state;
            const filtered_changes = action.changes.filter(
                (c) => !(c.type === 'remove' && (c.id === 'out' || c.id === 'in')),
            );
            const removed_ids = new Set(
                filtered_changes
                    .filter((c): c is NodeChange & { type: 'remove' } => c.type === 'remove')
                    .map((c) => c.id),
            );
            return map_active(state, (i) => ({
                ...i,
                nodes: new NodeChangeset(filtered_changes).applyTo(i.nodes),
                edges:
                    removed_ids.size > 0
                        ? i.edges.filter(
                              (e) =>
                                  (!removed_ids.has(e.source) && !removed_ids.has(e.target)) ||
                                  e.source === 'out' ||
                                  e.target === 'out',
                          )
                        : i.edges,
            }));
        }
        case 'edges_change': {
            const active = get_active(state);
            if (!active) return state;
            const edge_ids = new Set(active.edges.map((e) => e.id));
            const relevant = action.changes.filter((c) => c.type !== 'add' && edge_ids.has(c.id));
            if (relevant.length === 0) return state;
            return map_active(state, (i) => ({
                ...i,
                edges: new EdgeChangeset(relevant).applyTo(i.edges),
            }));
        }
        case 'connect': {
            const active = get_active(state);
            if (!active) return state;
            const { source, sourceHandle, target, targetHandle } = action.connection;
            const occupied = active.edges.some(
                (e) => e.target === target && e.targetHandle === (targetHandle ?? null),
            );
            if (occupied) return state;
            const new_edge: Edge = {
                id: `e_${source}_${sourceHandle}_${target}_${targetHandle}`,
                source,
                sourceHandle: sourceHandle ?? null,
                target,
                targetHandle: targetHandle ?? null,
                type: undefined,
            };
            return map_active(state, (i) => ({ ...i, edges: [...i.edges, new_edge] }));
        }
        case 'global_nodes_change': {
            const filtered_changes = action.changes.filter(
                (c) =>
                    !(
                        c.type === 'remove' &&
                        state.orchestra.global_nodes.find((n) => n.id === c.id)?.type !== 'block'
                    ),
            );
            const removed_ids = new Set(
                filtered_changes
                    .filter((c): c is NodeChange & { type: 'remove' } => c.type === 'remove')
                    .map((c) => c.id),
            );
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    global_nodes: new NodeChangeset(filtered_changes).applyTo(
                        state.orchestra.global_nodes,
                    ),
                    global_edges:
                        removed_ids.size > 0
                            ? state.orchestra.global_edges.filter(
                                  (e) => !removed_ids.has(e.source) && !removed_ids.has(e.target),
                              )
                            : state.orchestra.global_edges,
                },
            };
        }
        case 'global_edges_change': {
            const edge_ids = new Set(state.orchestra.global_edges.map((e) => e.id));
            const relevant = action.changes.filter((c) => c.type !== 'add' && edge_ids.has(c.id));
            if (relevant.length === 0) return state;
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    global_edges: new EdgeChangeset(relevant).applyTo(state.orchestra.global_edges),
                },
            };
        }
        case 'global_connect': {
            const { source, sourceHandle, target, targetHandle } = action.connection;
            const occupied = state.orchestra.global_edges.some(
                (e) => e.target === target && e.targetHandle === (targetHandle ?? null),
            );
            if (occupied) return state;
            const new_edge: Edge = {
                id: `e_${source}_${sourceHandle}_${target}_${targetHandle}`,
                source,
                sourceHandle: sourceHandle ?? null,
                target,
                targetHandle: targetHandle ?? null,
                type: undefined,
            };
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    global_edges: [...state.orchestra.global_edges, new_edge],
                },
            };
        }
        case 'set_view':
            return { ...state, selected_id: null, view: action.view };
        case 'select':
            return { ...state, selected_id: action.id };
        case 'add_node':
            if (!get_active(state)) return state;
            return map_active(state, (i) => ({ ...i, nodes: [...i.nodes, action.node] }));
        case 'update_code': {
            if (!get_active(state)) return state;
            const arity = scan_arity(action.code);
            const params = scan_params(action.code);
            return map_active(state, (i) => ({
                ...i,
                edges: i.edges.filter((e) => {
                    if (e.source === action.id) {
                        const idx = parseInt((e.sourceHandle ?? '').replace('out_', ''));
                        if (!isNaN(idx) && idx >= arity.num_outputs) return false;
                    }
                    if (e.target === action.id) {
                        const idx = parseInt((e.targetHandle ?? '').replace('in_', ''));
                        if (!isNaN(idx) && idx >= arity.num_inputs) return false;
                    }
                    return true;
                }),
                nodes: i.nodes.map((n) =>
                    n.id === action.id
                        ? { ...n, data: { ...n.data, code: action.code, ...arity, params } }
                        : n,
                ),
            }));
        }
        case 'update_name': {
            const active = get_active(state);
            if (!active) return state;
            const target_node = active.nodes.find((n) => n.id === action.id);
            if (target_node?.type === 'out') {
                const num_channels = parse_out_name(action.name);
                if (num_channels === null) return state;
                const next_state = map_active(state, (i) => ({
                    ...i,
                    nodes: i.nodes.map((n) =>
                        n.id === action.id
                            ? { ...n, data: { name: `OUT ${num_channels}`, num_channels } }
                            : n,
                    ),
                }));
                const updated_active = get_active(next_state)!;
                const in_id = in_node_id(updated_active.id);
                return {
                    ...next_state,
                    orchestra: {
                        ...next_state.orchestra,
                        global_nodes: sync_global_in_nodes(
                            next_state.orchestra.instruments.map((i) =>
                                i.id === updated_active.id ? updated_active : i,
                            ),
                            next_state.orchestra.global_nodes,
                        ),
                        global_edges: next_state.orchestra.global_edges.filter((e) => {
                            if (e.source !== in_id) return true;
                            const idx = parseInt((e.sourceHandle ?? '').replace('in_', ''));
                            return isNaN(idx) || idx < num_channels;
                        }),
                    },
                };
            }
            if (target_node?.type === 'instrument_in') {
                const num_channels = parse_in_name(action.name);
                if (num_channels === null) return state;
                const next_state = map_active(state, (i) => ({
                    ...i,
                    nodes: i.nodes.map((n) =>
                        n.id === action.id
                            ? { ...n, data: { name: `IN ${num_channels}`, num_channels } }
                            : n,
                    ),
                }));
                const updated_active = get_active(next_state)!;
                const in_id = in_node_id(updated_active.id);
                return {
                    ...next_state,
                    orchestra: {
                        ...next_state.orchestra,
                        global_nodes: sync_global_in_nodes(
                            next_state.orchestra.instruments.map((i) =>
                                i.id === updated_active.id ? updated_active : i,
                            ),
                            next_state.orchestra.global_nodes,
                        ),
                        global_edges: next_state.orchestra.global_edges.filter((e) => {
                            if (e.target !== in_id) return true;
                            const idx = parseInt((e.targetHandle ?? '').replace('in_', ''));
                            return isNaN(idx) || idx < num_channels;
                        }),
                    },
                };
            }
            return map_active(state, (i) => ({
                ...i,
                nodes: i.nodes.map((n) =>
                    n.id === action.id ? { ...n, data: { ...n.data, name: action.name } } : n,
                ),
            }));
        }
        case 'add_global_node':
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    global_nodes: [...state.orchestra.global_nodes, action.node],
                },
            };
        case 'update_global_code': {
            const arity = scan_arity(action.code);
            const params = scan_params(action.code);
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    global_edges: state.orchestra.global_edges.filter((e) => {
                        if (e.source === action.id) {
                            const idx = parseInt((e.sourceHandle ?? '').replace('out_', ''));
                            if (!isNaN(idx) && idx >= arity.num_outputs) return false;
                        }
                        if (e.target === action.id) {
                            const idx = parseInt((e.targetHandle ?? '').replace('in_', ''));
                            if (!isNaN(idx) && idx >= arity.num_inputs) return false;
                        }
                        return true;
                    }),
                    global_nodes: state.orchestra.global_nodes.map((n) =>
                        n.id === action.id
                            ? { ...n, data: { ...n.data, code: action.code, ...arity, params } }
                            : n,
                    ),
                },
            };
        }
        case 'update_global_name':
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    global_nodes: state.orchestra.global_nodes.map((n) =>
                        n.id === action.id ? { ...n, data: { ...n.data, name: action.name } } : n,
                    ),
                },
            };
        case 'update_score_source':
            return { ...state, score_source: action.source };
        case 'load_score_example': {
            const has_default_instrument = state.orchestra.instruments.some(
                (i) => i.id === DEFAULT_EXAMPLE_INSTRUMENT_ID,
            );
            if (has_default_instrument) {
                return {
                    ...state,
                    score_source: action.source,
                    load_serial: state.load_serial + 1,
                };
            }
            const default_instrument = make_default_instrument();
            const instruments = [...state.orchestra.instruments, default_instrument];
            const dac_id =
                state.orchestra.global_nodes.find((n) => n.type === 'dac')?.id ?? 'master_dac';
            const in_id = in_node_id(default_instrument.id);
            const patch_edge = (channel: 0 | 1): Edge => ({
                id: `e_${in_id}_out_${channel}_${dac_id}_dac_${channel === 0 ? 'l' : 'r'}`,
                source: in_id,
                sourceHandle: `out_${channel}`,
                target: dac_id,
                targetHandle: channel === 0 ? 'dac_l' : 'dac_r',
                type: undefined,
            });
            return {
                ...state,
                score_source: action.source,
                load_serial: state.load_serial + 1,
                orchestra: {
                    ...state.orchestra,
                    active_id: state.orchestra.active_id ?? default_instrument.id,
                    instruments,
                    global_nodes: sync_global_in_nodes(instruments, state.orchestra.global_nodes),
                    global_edges: [...state.orchestra.global_edges, patch_edge(0)],
                },
            };
        }
        case 'update_score_param_bindings':
            return { ...state, score_param_bindings: action.bindings };
        case 'update_global_callback_source':
            return { ...state, global_callback_source: action.source };
        case 'set_orchestra_bpm':
            return { ...state, orchestra: { ...state.orchestra, bpm: action.bpm } };
        case 'add_instrument': {
            const n = state.orchestra.instruments.length + 1;
            const id = unique_instrument_id(`instrument${n}`, state.orchestra.instruments);
            const instr: InstrumentState = {
                id: id,
                nodes: default_nodes(),
                edges: [],
            };
            const instruments = [...state.orchestra.instruments, instr];
            return {
                ...state,
                selected_id: null,
                orchestra: {
                    ...state.orchestra,
                    active_id: instr.id,
                    instruments,
                    global_nodes: sync_global_in_nodes(instruments, state.orchestra.global_nodes),
                },
            };
        }
        case 'remove_instrument': {
            const remaining = state.orchestra.instruments.filter((i) => i.id !== action.id);
            const active_id =
                state.orchestra.active_id === action.id
                    ? (remaining[remaining.length - 1]?.id ?? null)
                    : state.orchestra.active_id;
            const in_id = in_node_id(action.id);
            return {
                ...state,
                selected_id: null,
                orchestra: {
                    ...state.orchestra,
                    active_id,
                    instruments: remaining,
                    global_nodes: sync_global_in_nodes(remaining, state.orchestra.global_nodes),
                    global_edges: state.orchestra.global_edges.filter(
                        (e) => e.source !== in_id && e.target !== in_id,
                    ),
                },
            };
        }
        case 'rename_instrument': {
            const renamed = unique_instrument_id(
                action.name,
                state.orchestra.instruments,
                action.id,
            );
            const old_in_id = in_node_id(action.id);
            const new_in_id = in_node_id(renamed);

            const instruments = state.orchestra.instruments.map((i) =>
                i.id === action.id ? { ...i, id: renamed } : i,
            );
            const global_nodes = sync_global_in_nodes(
                instruments,
                state.orchestra.global_nodes.map((n) =>
                    n.id === old_in_id ? { ...n, id: new_in_id } : n,
                ),
            );
            const global_edges = state.orchestra.global_edges.map((e) => ({
                ...e,
                source: e.source === old_in_id ? new_in_id : e.source,
                target: e.target === old_in_id ? new_in_id : e.target,
            }));

            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    active_id:
                        state.orchestra.active_id === action.id
                            ? renamed
                            : state.orchestra.active_id,
                    instruments,
                    global_nodes,
                    global_edges,
                },
            };
        }
        case 'set_active_instrument':
            return {
                ...state,
                selected_id: null,
                orchestra: { ...state.orchestra, active_id: action.id },
            };
        case 'load': {
            const loaded: PatchState = {
                orchestra: normalize_orchestra(action.data.orchestra),
                selected_id: null,
                view: 'instrument',
                score_source: action.data.score_source ?? state.score_source,
                score_param_bindings: action.data.score_param_bindings
                    ? normalize_score_param_bindings(action.data.score_param_bindings)
                    : state.score_param_bindings,
                global_callback_source:
                    action.data.global_callback_source ?? state.global_callback_source,
                load_serial: state.load_serial + 1,
                link: action.link,
                baseline: EMPTY_BASELINE,
            };
            if (!action.is_saved) return loaded;
            return { ...loaded, baseline: fingerprint(to_export_data(loaded)) };
        }
        case 'apply_layout':
            return {
                ...state,
                orchestra: {
                    ...state.orchestra,
                    instruments: state.orchestra.instruments.map((i) =>
                        i.id === action.instrument_id ? { ...i, nodes: action.nodes } : i,
                    ),
                },
            };
        case 'apply_global_layout':
            return {
                ...state,
                orchestra: { ...state.orchestra, global_nodes: action.nodes },
            };
        default:
            return state;
    }
}

function save(state: PatchState): StringKey | null {
    try {
        localStorage.setItem(
            STORAGE_KEY,
            JSON.stringify({
                ...to_export_data(state),
                link: state.link,
                baseline: state.baseline,
            }),
        );
        return null;
    } catch (e) {
        console.error(e);
        return 'cannot_save_patch_locally';
    }
}

function is_passive_change(action: PatchAction): boolean {
    switch (action.type) {
        case 'nodes_change':
        case 'global_nodes_change':
            return action.changes.every((c) => c.type === 'select' || c.type === 'dimensions');
        case 'edges_change':
        case 'global_edges_change':
            return action.changes.every((c) => c.type === 'select');
        default:
            return false;
    }
}

function map_history(history: HistoryState, fn: (state: PatchState) => PatchState): HistoryState {
    const present = fn(history.present);
    return {
        past: history.past.map(fn),
        present,
        future: history.future.map(fn),
        storage_error: save(present),
    };
}

export function reducer(history: HistoryState, action: PatchAction): HistoryState {
    if (action.type === 'mark_saved') {
        const { load_serial, link, baseline } = action;
        return map_history(history, (state) =>
            state.load_serial === load_serial ? { ...state, link, baseline } : state,
        );
    }
    if (action.type === 'sync_link') {
        const { id, link } = action;
        return map_history(history, (state) => {
            if (state.link?.id !== id) return state;
            return link ? { ...state, link } : { ...state, link, baseline: EMPTY_BASELINE };
        });
    }
    if (action.type === 'undo') {
        if (history.past.length === 0) return history;
        const prev = history.past[history.past.length - 1];
        const storage_error = save(prev);
        return {
            past: history.past.slice(0, -1),
            present: prev,
            future: [history.present, ...history.future],
            storage_error,
        };
    }
    if (action.type === 'redo') {
        if (history.future.length === 0) return history;
        const next = history.future[0];
        const storage_error = save(next);
        return {
            past: [...history.past, history.present],
            present: next,
            future: history.future.slice(1),
            storage_error,
        };
    }

    const next_present = patch_reducer(history.present, action);
    if (next_present === history.present) return history;

    const storage_error = save(next_present);

    if (NO_HISTORY.has(action.type) || is_passive_change(action)) {
        return { ...history, present: next_present, storage_error };
    }
    return {
        past: [...history.past, history.present],
        present: next_present,
        future: [],
        storage_error,
    };
}
