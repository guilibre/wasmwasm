import { useCallback, useEffect, useRef } from 'react';
import { InvalidPatchDataError } from '../../api/error_key';
import {
    create_patch,
    delete_patch,
    get_patch,
    get_public_patch,
    get_version,
    update_patch,
} from '../../api/patches';
import type { CurrentUser, PatchSummary } from '../../api/types';
import { useT } from '../../i18n/lang_context';
import { is_valid_patch_export } from '../store/patch_content';
import type { PatchLink } from '../store/patch_types';
import type { usePatchStore } from '../store/use_patch_store';

export type SaveMode = 'update' | 'create';

export interface SaveOptions {
    mode: SaveMode;
    title: string;
    is_public: boolean;
}

export type RemotePatchesController = ReturnType<typeof useRemotePatches>;

export function useRemotePatches(
    store: ReturnType<typeof usePatchStore>,
    user: CurrentUser | null,
) {
    const t = useT();
    const {
        link,
        is_dirty,
        load_patch,
        mark_saved,
        sync_link,
        export_data,
        content_fingerprint,
        load_serial,
    } = store;

    const is_dirty_ref = useRef(is_dirty);
    useEffect(() => {
        is_dirty_ref.current = is_dirty;
    });

    const open = useCallback(
        (data: unknown, next_link: PatchLink, is_saved: boolean): boolean => {
            if (!is_valid_patch_export(data)) throw new InvalidPatchDataError();
            if (is_dirty_ref.current && !window.confirm(t('open_confirm_replace'))) return false;
            load_patch(
                {
                    orchestra: data.orchestra,
                    score_source: data.score_source ?? '',
                    score_param_bindings: data.score_param_bindings ?? {},
                    global_callback_source: data.global_callback_source ?? '',
                },
                next_link,
                is_saved,
            );
            return true;
        },
        [load_patch, t],
    );

    const open_mine = useCallback(
        async (id: number) => {
            const { data, title, owner, is_public } = await get_patch(id);
            return open(data, { id, title, owner, is_public }, true);
        },
        [open],
    );

    const open_public = useCallback(
        async (id: number) => {
            const { data, title, owner, is_public } = await get_public_patch(id);
            return open(data, { id, title, owner, is_public }, true);
        },
        [open],
    );

    const open_version = async (patch: PatchSummary, version: number) => {
        if (!user) return false;
        const { data } = await get_version(patch.id, version);
        const { id, title, is_public } = patch;
        return open(
            data,
            { id, title, owner: user.username, is_public },
            version === patch.version,
        );
    };

    const save = async ({ mode, title, is_public }: SaveOptions) => {
        if (!user) return;
        let id: number;
        if (mode === 'update' && link) {
            id = link.id;
            await update_patch(id, { title, is_public, data: export_data });
        } else {
            const created = await create_patch({
                title,
                is_public,
                data: export_data,
                source_patch_id: link?.id ?? null,
            });
            id = created.id;
        }
        mark_saved(
            load_serial,
            { id, title, owner: user.username, is_public },
            content_fingerprint,
        );
    };

    const update_details = async (id: number, title: string, is_public: boolean) => {
        if (!user) return;
        await update_patch(id, { title, is_public });
        sync_link(id, { id, title, owner: user.username, is_public });
    };

    const remove = async (id: number) => {
        await delete_patch(id);
        sync_link(id, null);
    };

    return {
        link,
        is_own_link: link !== null && link.owner === user?.username,
        open_mine,
        open_public,
        open_version,
        save,
        update_details,
        remove,
    };
}
