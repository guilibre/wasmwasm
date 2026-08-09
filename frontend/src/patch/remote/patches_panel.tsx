import { useState } from 'react';
import { remote_error_key } from '../../api/error_key';
import type { CurrentUser } from '../../api/types';
import { AuthModal } from '../../auth/auth_modal';
import { useT } from '../../i18n/lang_context';
import type { StringKey } from '../../i18n/strings';
import { GalleryTab } from './gallery_tab';
import { MyPatchesTab } from './my_patches_tab';
import type { RemotePatchesController } from './use_remote_patches';
import './patches_panel.scss';

interface PatchesPanelProps {
    user: CurrentUser | null;
    remote: RemotePatchesController;
    on_close: () => void;
}

export function PatchesPanel({ user, remote, on_close }: PatchesPanelProps) {
    const t = useT();
    const [tab, set_tab] = useState<'mine' | 'gallery'>(user ? 'mine' : 'gallery');
    const [show_auth, set_show_auth] = useState(false);
    const [error_key, set_error_key] = useState<StringKey | null>(null);

    const run = async (action: () => Promise<void>) => {
        set_error_key(null);
        try {
            await action();
        } catch (e) {
            set_error_key(remote_error_key(e));
        }
    };

    const run_open = (action: () => Promise<boolean>) =>
        void run(async () => {
            if (await action()) on_close();
        });

    const change_tab = (next: typeof tab) => {
        set_tab(next);
        set_error_key(null);
    };

    return (
        <>
            <div className="patches-panel__overlay" onClick={on_close}>
                <div className="patches-panel" onClick={(e) => e.stopPropagation()}>
                    <div className="patches-panel__tabs">
                        <button
                            className={tab === 'mine' ? 'active' : ''}
                            onClick={() => change_tab('mine')}
                        >
                            {t('my_patches')}
                        </button>
                        <button
                            className={tab === 'gallery' ? 'active' : ''}
                            onClick={() => change_tab('gallery')}
                        >
                            {t('gallery')}
                        </button>
                        <button
                            className="patches-panel__close"
                            title={t('close')}
                            onClick={on_close}
                        >
                            ×
                        </button>
                    </div>

                    {error_key && <span className="patches-panel__error">{t(error_key)}</span>}

                    {tab === 'gallery' && <GalleryTab remote={remote} run_open={run_open} />}
                    {tab === 'mine' && user && (
                        <MyPatchesTab key={user.id} remote={remote} run={run} run_open={run_open} />
                    )}
                    {tab === 'mine' && !user && (
                        <div className="patches-panel__login">
                            <span>{t('my_patches_login')}</span>
                            <button onClick={() => set_show_auth(true)}>{t('auth_login')}</button>
                        </div>
                    )}
                </div>
            </div>
            {show_auth && (
                <AuthModal
                    on_close={() => set_show_auth(false)}
                    on_success={() => set_show_auth(false)}
                />
            )}
        </>
    );
}
