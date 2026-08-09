import { useState } from 'react';
import { list_patches } from '../../api/patches';
import type { PatchSummary } from '../../api/types';
import { useRemoteData } from '../../api/use_remote_data';
import { useFormatDate, useT } from '../../i18n/lang_context';
import { CreditLine } from './credit_line';
import { PatchDetailsFields } from './patch_details_fields';
import { PatchVersions } from './patch_versions';
import { ShareButton } from './share_button';
import type { RemotePatchesController } from './use_remote_patches';

interface MyPatchesTabProps {
    remote: RemotePatchesController;
    run: (action: () => Promise<void>) => Promise<void>;
    run_open: (action: () => Promise<boolean>) => void;
}

type Expanded = { id: number; section: 'versions' | 'details' };

interface DetailsFormProps {
    patch: PatchSummary;
    on_submit: (title: string, is_public: boolean) => void;
    on_cancel: () => void;
}

function DetailsForm({ patch, on_submit, on_cancel }: DetailsFormProps) {
    const t = useT();
    const [title, set_title] = useState(patch.title);
    const [is_public, set_is_public] = useState(patch.is_public);
    return (
        <form
            className="patches-panel__form"
            onSubmit={(e) => {
                e.preventDefault();
                on_submit(title.trim(), is_public);
            }}
        >
            <PatchDetailsFields
                title={title}
                is_public={is_public}
                on_title_change={set_title}
                on_public_change={set_is_public}
            />
            <div className="patches-panel__actions">
                <button type="submit" disabled={!title.trim()}>
                    {t('confirm')}
                </button>
                <button type="button" onClick={on_cancel}>
                    {t('cancel')}
                </button>
            </div>
        </form>
    );
}

export function MyPatchesTab({ remote, run, run_open }: MyPatchesTabProps) {
    const t = useT();
    const format_date = useFormatDate();
    const { data, error_key, is_loading, refresh } = useRemoteData(list_patches);
    const [expanded, set_expanded] = useState<Expanded | null>(null);

    const toggle = (id: number, section: Expanded['section']) =>
        set_expanded((current) =>
            current?.id === id && current.section === section ? null : { id, section },
        );

    const remove = (patch: PatchSummary) => {
        if (!window.confirm(`${t('delete_confirm')} "${patch.title}"`)) return;
        void run(async () => {
            await remote.remove(patch.id);
            refresh();
        });
    };

    const update_details = (id: number, title: string, is_public: boolean) =>
        void run(async () => {
            await remote.update_details(id, title, is_public);
            set_expanded(null);
            refresh();
        });

    return (
        <>
            {is_loading && <span className="patches-panel__empty">{t('loading')}</span>}
            {error_key && (
                <span className="patches-panel__error">
                    {t(error_key)} <button onClick={refresh}>{t('retry')}</button>
                </span>
            )}
            {data?.length === 0 && (
                <span className="patches-panel__empty">{t('my_patches_empty')}</span>
            )}
            <ul className="patches-panel__list">
                {data?.map((patch) => (
                    <li key={patch.id}>
                        <div className="patches-panel__title">
                            <span>{patch.title}</span>
                            <span className="patches-panel__meta">
                                {t(patch.is_public ? 'visibility_public' : 'visibility_private')} ·{' '}
                                {format_date(patch.updated_at)}
                            </span>
                        </div>
                        <CreditLine
                            source={patch.source}
                            origin={patch.origin}
                            on_open={(id) => run_open(() => remote.open_public(id))}
                        />
                        <div className="patches-panel__actions">
                            <button onClick={() => run_open(() => remote.open_mine(patch.id))}>
                                {t('open_patch')}
                            </button>
                            <button onClick={() => toggle(patch.id, 'versions')}>
                                {t('versions')}
                            </button>
                            <button onClick={() => toggle(patch.id, 'details')}>{t('edit')}</button>
                            {patch.is_public && <ShareButton patch_id={patch.id} />}
                            <button onClick={() => remove(patch)}>{t('delete')}</button>
                        </div>
                        {expanded?.id === patch.id && expanded.section === 'versions' && (
                            <PatchVersions
                                patch_id={patch.id}
                                current_version={patch.version}
                                on_restore={(version) =>
                                    run_open(() => remote.open_version(patch, version))
                                }
                            />
                        )}
                        {expanded?.id === patch.id && expanded.section === 'details' && (
                            <DetailsForm
                                patch={patch}
                                on_submit={(title, is_public) =>
                                    update_details(patch.id, title, is_public)
                                }
                                on_cancel={() => set_expanded(null)}
                            />
                        )}
                    </li>
                ))}
            </ul>
        </>
    );
}
