import { useCallback, useEffect, useState } from 'react';
import { list_public_patches } from '../../api/patches';
import { useRemoteData } from '../../api/use_remote_data';
import { useFormatDate, useT } from '../../i18n/lang_context';
import { CreditLine } from './credit_line';
import { ShareButton } from './share_button';
import type { RemotePatchesController } from './use_remote_patches';

const SEARCH_DELAY_MS = 300;

interface GalleryTabProps {
    remote: RemotePatchesController;
    run_open: (action: () => Promise<boolean>) => void;
}

export function GalleryTab({ remote, run_open }: GalleryTabProps) {
    const t = useT();
    const format_date = useFormatDate();
    const [search, set_search] = useState('');
    const [query, set_query] = useState({ search: '', page: 1 });

    useEffect(() => {
        const next = search.trim();
        const id = setTimeout(
            () => set_query((q) => (q.search === next ? q : { search: next, page: 1 })),
            SEARCH_DELAY_MS,
        );
        return () => clearTimeout(id);
    }, [search]);

    const load = useCallback(() => list_public_patches(query.search, query.page), [query]);
    const { data, error_key, is_loading, refresh } = useRemoteData(load);

    const change_page = (delta: number) => set_query((q) => ({ ...q, page: q.page + delta }));
    const open = (id: number) => run_open(() => remote.open_public(id));

    return (
        <>
            <input
                type="search"
                maxLength={60}
                placeholder={t('gallery_search')}
                aria-label={t('gallery_search')}
                value={search}
                onChange={(e) => set_search(e.target.value)}
            />
            {is_loading && <span className="patches-panel__empty">{t('loading')}</span>}
            {error_key && (
                <span className="patches-panel__error">
                    {t(error_key)} <button onClick={refresh}>{t('retry')}</button>
                </span>
            )}
            {data?.patches.length === 0 && (
                <span className="patches-panel__empty">{t('gallery_empty')}</span>
            )}
            <ul className="patches-panel__list">
                {data?.patches.map((patch) => (
                    <li key={patch.id}>
                        <div className="patches-panel__title">
                            <span>{patch.title}</span>
                            <span className="patches-panel__meta">
                                {patch.owner} · {format_date(patch.updated_at)}
                            </span>
                        </div>
                        <CreditLine source={patch.source} origin={patch.origin} on_open={open} />
                        <div className="patches-panel__actions">
                            <button onClick={() => open(patch.id)}>{t('open_patch')}</button>
                            <ShareButton patch_id={patch.id} />
                        </div>
                    </li>
                ))}
            </ul>
            {data && (data.page > 1 || data.has_more) && (
                <div className="patches-panel__pages">
                    <button disabled={data.page <= 1} onClick={() => change_page(-1)}>
                        {t('page_previous')}
                    </button>
                    <span>{data.page}</span>
                    <button disabled={!data.has_more} onClick={() => change_page(1)}>
                        {t('page_next')}
                    </button>
                </div>
            )}
        </>
    );
}
