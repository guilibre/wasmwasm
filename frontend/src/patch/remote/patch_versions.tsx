import { useCallback } from 'react';
import { list_versions } from '../../api/patches';
import { useRemoteData } from '../../api/use_remote_data';
import { useFormatDate, useT } from '../../i18n/lang_context';

interface PatchVersionsProps {
    patch_id: number;
    current_version: number;
    on_restore: (version: number) => void;
}

export function PatchVersions({ patch_id, current_version, on_restore }: PatchVersionsProps) {
    const t = useT();
    const format_date = useFormatDate();
    const load = useCallback(() => list_versions(patch_id), [patch_id]);
    const { data, error_key, is_loading } = useRemoteData(load);

    return (
        <ul className="patches-panel__versions">
            {is_loading && <li>{t('loading')}</li>}
            {error_key && <li className="patches-panel__error">{t(error_key)}</li>}
            {data?.map(({ version, created_at }) => (
                <li key={version}>
                    <span>
                        v{version} · {format_date(created_at)}
                        {version === current_version && ` · ${t('version_current')}`}
                    </span>
                    <button onClick={() => on_restore(version)}>{t('open_patch')}</button>
                </li>
            ))}
        </ul>
    );
}
