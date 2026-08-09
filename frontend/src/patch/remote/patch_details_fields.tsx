import { useT } from '../../i18n/lang_context';

interface PatchDetailsFieldsProps {
    title: string;
    is_public: boolean;
    on_title_change: (title: string) => void;
    on_public_change: (is_public: boolean) => void;
}

export function PatchDetailsFields({
    title,
    is_public,
    on_title_change,
    on_public_change,
}: PatchDetailsFieldsProps) {
    const t = useT();
    return (
        <>
            <input
                type="text"
                autoFocus
                maxLength={120}
                placeholder={t('patch_title')}
                aria-label={t('patch_title')}
                value={title}
                onChange={(e) => on_title_change(e.target.value)}
            />
            <label>
                <input
                    type="checkbox"
                    checked={is_public}
                    onChange={(e) => on_public_change(e.target.checked)}
                />
                {t('visibility_public_hint')}
            </label>
        </>
    );
}
