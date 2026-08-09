import { useCallback, useEffect, useMemo, useReducer, useRef, useState } from 'react';
import type { Node, NodeChange, EdgeChange, Connection } from '@xyflow/react';
import { scan_arity, scan_params } from './code_scanning';
import { elk_layout } from './elk_auto_layout';
import { reducer, load_initial } from './patch_reducer';
import { fingerprint, is_valid_patch_export, to_export_data } from './patch_content';
import type {
    BlockData,
    PatchExportData,
    PatchLink,
    PatchView,
    ScoreParamBindings,
} from './patch_types';
import { get_default_code } from './templates';
import { useT } from '../../i18n/lang_context';

export function usePatchStore() {
    const t = useT();
    const [history, dispatch] = useReducer(reducer, undefined, load_initial);
    const state = history.present;
    const [import_error, set_import_error] = useState<string | null>(null);

    const active_instrument =
        state.orchestra.instruments.find((i) => i.id === state.orchestra.active_id) ?? null;
    const view = state.view;
    const nodes =
        view === 'global' ? state.orchestra.global_nodes : (active_instrument?.nodes ?? []);
    const edges =
        view === 'global' ? state.orchestra.global_edges : (active_instrument?.edges ?? []);

    const [layout_serial, set_layout_serial] = useState(0);

    const active_instrument_ref = useRef(active_instrument);
    useEffect(() => {
        active_instrument_ref.current = active_instrument;
    });

    const load_serial_ref = useRef(state.load_serial);
    useEffect(() => {
        load_serial_ref.current = state.load_serial;
    });

    useEffect(() => {
        if (view !== 'instrument') return;
        const instrument = active_instrument_ref.current;
        if (!instrument) return;
        const id = instrument.id;
        const load_serial_at_start = load_serial_ref.current;
        elk_layout(instrument.nodes, instrument.edges).then((laid_out) => {
            if (load_serial_ref.current !== load_serial_at_start) return;
            dispatch({ type: 'apply_layout', instrument_id: id, nodes: laid_out });
            set_layout_serial((s) => s + 1);
        });
    }, [state.orchestra.active_id, view, state.load_serial]);

    const global_nodes_ref = useRef(state.orchestra.global_nodes);
    const global_edges_ref = useRef(state.orchestra.global_edges);
    useEffect(() => {
        global_nodes_ref.current = state.orchestra.global_nodes;
        global_edges_ref.current = state.orchestra.global_edges;
    });

    useEffect(() => {
        if (view !== 'global') return;
        const load_serial_at_start = load_serial_ref.current;
        elk_layout(global_nodes_ref.current, global_edges_ref.current).then((laid_out) => {
            if (load_serial_ref.current !== load_serial_at_start) return;
            dispatch({ type: 'apply_global_layout', nodes: laid_out });
            set_layout_serial((s) => s + 1);
        });
    }, [view, state.load_serial]);

    const selected_node = nodes.find((n) => n.id === state.selected_id) ?? null;

    const on_nodes_change = useCallback(
        (changes: NodeChange[]) =>
            dispatch(
                view === 'global'
                    ? { type: 'global_nodes_change', changes }
                    : { type: 'nodes_change', changes },
            ),
        [view],
    );
    const on_edges_change = useCallback(
        (changes: EdgeChange[]) =>
            dispatch(
                view === 'global'
                    ? { type: 'global_edges_change', changes }
                    : { type: 'edges_change', changes },
            ),
        [view],
    );
    const on_connect = useCallback(
        (connection: Connection) =>
            dispatch(
                view === 'global'
                    ? { type: 'global_connect', connection }
                    : { type: 'connect', connection },
            ),
        [view],
    );
    const select = useCallback((id: string | null) => dispatch({ type: 'select', id }), []);
    const set_view = useCallback((v: PatchView) => dispatch({ type: 'set_view', view: v }), []);
    const add_block = useCallback(
        (name: string, position: { x: number; y: number }) => {
            const id = `block_${Date.now()}`;
            const code = get_default_code(name);
            const arity = scan_arity(code);
            const params = scan_params(code);
            const node: Node = {
                id,
                type: 'block',
                position,
                data: {
                    name,
                    code,
                    ...arity,
                    params,
                } satisfies BlockData,
            };
            dispatch(
                view === 'global' ? { type: 'add_global_node', node } : { type: 'add_node', node },
            );
            dispatch({ type: 'select', id });
        },
        [view],
    );
    const update_code = useCallback(
        (id: string, code: string) =>
            dispatch(
                view === 'global'
                    ? { type: 'update_global_code', id, code }
                    : { type: 'update_code', id, code },
            ),
        [view],
    );
    const update_name = useCallback(
        (id: string, name: string) =>
            dispatch(
                view === 'global'
                    ? { type: 'update_global_name', id, name }
                    : { type: 'update_name', id, name },
            ),
        [view],
    );
    const set_orchestra_bpm = useCallback(
        (bpm: number) => dispatch({ type: 'set_orchestra_bpm', bpm }),
        [],
    );
    const add_instrument = useCallback(() => dispatch({ type: 'add_instrument' }), []);
    const remove_instrument = useCallback(
        (id: string) => dispatch({ type: 'remove_instrument', id }),
        [],
    );
    const rename_instrument = useCallback(
        (id: string, name: string) => dispatch({ type: 'rename_instrument', id, name }),
        [],
    );
    const set_active_instrument = useCallback(
        (id: string) => dispatch({ type: 'set_active_instrument', id }),
        [],
    );
    const undo = useCallback(() => dispatch({ type: 'undo' }), []);
    const redo = useCallback(() => dispatch({ type: 'redo' }), []);

    const update_score_source = useCallback(
        (source: string) => dispatch({ type: 'update_score_source', source }),
        [],
    );

    const load_score_example = useCallback(
        (source: string) => dispatch({ type: 'load_score_example', source }),
        [],
    );

    const update_score_param_bindings = useCallback(
        (bindings: ScoreParamBindings) =>
            dispatch({ type: 'update_score_param_bindings', bindings }),
        [],
    );

    const update_global_callback_source = useCallback(
        (source: string) => dispatch({ type: 'update_global_callback_source', source }),
        [],
    );

    const export_patch = useCallback(() => {
        const blob = new Blob(
            [
                JSON.stringify(
                    {
                        orchestra: state.orchestra,
                        score_source: state.score_source,
                        score_param_bindings: state.score_param_bindings,
                        global_callback_source: state.global_callback_source,
                    },
                    null,
                    2,
                ),
            ],
            { type: 'application/json' },
        );
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        a.download = 'patch.json';
        a.click();
        URL.revokeObjectURL(url);
    }, [
        state.orchestra,
        state.score_source,
        state.score_param_bindings,
        state.global_callback_source,
    ]);

    const import_patch = useCallback(
        (file: File) => {
            const reader = new FileReader();
            reader.onload = (e) => {
                try {
                    const parsed = JSON.parse(e.target!.result as string);
                    if (!is_valid_patch_export(parsed)) {
                        set_import_error(t('invalid_patch_file'));
                        return;
                    }
                    set_import_error(null);
                    dispatch({ type: 'load', data: parsed, link: null, is_saved: false });
                } catch (_e) {
                    console.error(_e);
                    set_import_error(t('cannot_read_patch_file'));
                }
            };
            reader.readAsText(file);
        },
        [t],
    );

    const load_patch = useCallback(
        (data: PatchExportData, link: PatchLink, is_saved: boolean) =>
            dispatch({ type: 'load', data, link, is_saved }),
        [],
    );
    const mark_saved = useCallback(
        (load_serial: number, link: PatchLink, baseline: string) =>
            dispatch({ type: 'mark_saved', load_serial, link, baseline }),
        [],
    );
    const sync_link = useCallback(
        (id: number, link: PatchLink | null) => dispatch({ type: 'sync_link', id, link }),
        [],
    );

    const { orchestra, score_source, score_param_bindings, global_callback_source } = state;
    const export_data = useMemo(
        () =>
            to_export_data({
                orchestra,
                score_source,
                score_param_bindings,
                global_callback_source,
            }),
        [orchestra, score_source, score_param_bindings, global_callback_source],
    );
    const content_fingerprint = useMemo(() => fingerprint(export_data), [export_data]);

    return {
        orchestra: state.orchestra,
        nodes,
        edges,
        view,
        set_view,
        selected_id: state.selected_id,
        selected_node,
        score_source: state.score_source,
        update_score_source,
        load_score_example,
        score_param_bindings: state.score_param_bindings,
        update_score_param_bindings,
        global_callback_source: state.global_callback_source,
        update_global_callback_source,
        can_undo: history.past.length > 0,
        can_redo: history.future.length > 0,
        undo,
        redo,
        on_nodes_change,
        on_edges_change,
        on_connect,
        select,
        add_block,
        update_code,
        update_name,
        set_orchestra_bpm,
        add_instrument,
        remove_instrument,
        rename_instrument,
        set_active_instrument,
        export_patch,
        import_patch,
        import_error,
        load_patch,
        mark_saved,
        sync_link,
        link: state.link,
        export_data,
        content_fingerprint,
        is_dirty: content_fingerprint !== state.baseline,
        load_serial: state.load_serial,
        layout_serial,
        storage_error: history.storage_error,
    };
}
