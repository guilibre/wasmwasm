import type { OrchestraState, PatchExportData, PatchState } from './patch_types';

type PatchContent = Pick<
    PatchState,
    'orchestra' | 'score_source' | 'score_param_bindings' | 'global_callback_source'
>;

function serialize_orchestra(orchestra: OrchestraState) {
    return {
        bpm: orchestra.bpm,
        active_id: orchestra.active_id,
        instruments: orchestra.instruments.map((i) => ({
            id: i.id,
            nodes: i.nodes.map((n) => ({
                id: n.id,
                type: n.type,
                data: n.data,
            })),
            edges: i.edges.map((e) => ({
                id: e.id,
                type: e.type,
                source: e.source,
                sourceHandle: e.sourceHandle,
                target: e.target,
                targetHandle: e.targetHandle,
            })),
        })),
        global_nodes: orchestra.global_nodes.map((n) => ({
            id: n.id,
            type: n.type,
            data: n.data,
        })),
        global_edges: orchestra.global_edges.map((e) => ({
            id: e.id,
            type: e.type,
            source: e.source,
            sourceHandle: e.sourceHandle,
            target: e.target,
            targetHandle: e.targetHandle,
        })),
    };
}

export function to_export_data(content: PatchContent): PatchExportData {
    return {
        orchestra: serialize_orchestra(content.orchestra),
        score_source: content.score_source,
        score_param_bindings: content.score_param_bindings,
        global_callback_source: content.global_callback_source,
    };
}

export function fingerprint(data: PatchExportData): string {
    const text = JSON.stringify({ ...data, orchestra: { ...data.orchestra, active_id: null } });
    let h1 = 0xdeadbeef;
    let h2 = 0x41c6ce57;
    for (let i = 0; i < text.length; i++) {
        const code = text.charCodeAt(i);
        h1 = Math.imul(h1 ^ code, 2654435761);
        h2 = Math.imul(h2 ^ code, 1597334677);
    }
    return `${text.length}-${(h1 >>> 0).toString(36)}-${(h2 >>> 0).toString(36)}`;
}

export function is_valid_patch_export(value: unknown): value is PatchExportData {
    if (typeof value !== 'object' || value === null) return false;
    const orchestra = (value as { orchestra?: unknown }).orchestra;
    if (typeof orchestra !== 'object' || orchestra === null) return false;
    const { instruments, global_nodes } = orchestra as {
        instruments?: unknown;
        global_nodes?: unknown;
    };
    return Array.isArray(instruments) && Array.isArray(global_nodes);
}
