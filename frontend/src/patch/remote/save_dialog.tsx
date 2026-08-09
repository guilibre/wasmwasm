import { useState } from 'react';
import { remote_error_key } from '../../api/error_key';
import { useT } from '../../i18n/lang_context';
import type { StringKey } from '../../i18n/strings';
import { PatchDetailsFields } from './patch_details_fields';
import type { RemotePatchesController, SaveMode } from './use_remote_patches';
import './patches_panel.scss';

interface SaveDialogProps {
    remote: RemotePatchesController;
    on_close: () => void;
}

export function SaveDialog({ remote, on_close }: SaveDialogProps) {
    const t = useT();
    const { link, is_own_link } = remote;
    const [mode, set_mode] = useState<SaveMode>(is_own_link ? 'update' : 'create');
    const [title, set_title] = useState(link?.title ?? '');
    const [is_public, set_is_public] = useState(is_own_link && link !== null && link.is_public);
    const [error_key, set_error_key] = useState<StringKey | null>(null);
    const [is_saving, set_is_saving] = useState(false);

    const submit = async () => {
        set_error_key(null);
        set_is_saving(true);
        try {
            await remote.save({ mode, title: title.trim(), is_public });
            on_close();
        } catch (e) {
            set_error_key(remote_error_key(e));
            set_is_saving(false);
        }
    };

    return (
        <div className="patches-panel__overlay" onClick={on_close}>
            <form
                className="patches-panel patches-panel__form"
                onClick={(e) => e.stopPropagation()}
                onSubmit={(e) => {
                    e.preventDefault();
                    void submit();
                }}
            >
                <strong>{t('save_title')}</strong>
                {is_own_link && (
                    <>
                        <label>
                            <input
                                type="radio"
                                name="save_mode"
                                checked={mode === 'update'}
                                onChange={() => set_mode('update')}
                            />
                            {t('save_update')}
                        </label>
                        <label>
                            <input
                                type="radio"
                                name="save_mode"
                                checked={mode === 'create'}
                                onChange={() => set_mode('create')}
                            />
                            {t('save_create')}
                        </label>
                    </>
                )}
                <PatchDetailsFields
                    title={title}
                    is_public={is_public}
                    on_title_change={set_title}
                    on_public_change={set_is_public}
                />
                {link && !is_own_link && (
                    <span className="patches-panel__credit">
                        {t('credit_based_on')} {link.title} ({link.owner})
                    </span>
                )}
                {error_key && <span className="patches-panel__error">{t(error_key)}</span>}
                <div className="patches-panel__actions">
                    <button type="submit" disabled={is_saving || !title.trim()}>
                        {t('save')}
                    </button>
                    <button type="button" onClick={on_close}>
                        {t('cancel')}
                    </button>
                </div>
            </form>
        </div>
    );
}
