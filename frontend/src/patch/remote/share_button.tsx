import { useState } from 'react';
import { useT } from '../../i18n/lang_context';
import { share_url } from './share_link';

export function ShareButton({ patch_id }: { patch_id: number }) {
    const t = useT();
    const [is_copied, set_is_copied] = useState(false);

    const copy = async () => {
        const url = share_url(patch_id);
        try {
            await navigator.clipboard.writeText(url);
            set_is_copied(true);
            setTimeout(() => set_is_copied(false), 1500);
        } catch {
            window.prompt(t('copy_link'), url);
        }
    };

    return (
        <button onClick={() => void copy()}>{t(is_copied ? 'link_copied' : 'copy_link')}</button>
    );
}
