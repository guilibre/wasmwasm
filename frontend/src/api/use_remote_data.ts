import { useCallback, useEffect, useState } from 'react';
import type { StringKey } from '../i18n/strings';
import { remote_error_key } from './error_key';

interface RemoteResult<T> {
    data: T | null;
    error_key: StringKey | null;
}

export function useRemoteData<T>(load: () => Promise<T>) {
    const [result, set_result] = useState<RemoteResult<T> | null>(null);
    const [serial, set_serial] = useState(0);

    useEffect(() => {
        let is_current = true;
        load().then(
            (data) => {
                if (is_current) set_result({ data, error_key: null });
            },
            (e) => {
                if (is_current) set_result({ data: null, error_key: remote_error_key(e) });
            },
        );
        return () => {
            is_current = false;
        };
    }, [load, serial]);

    const refresh = useCallback(() => set_serial((s) => s + 1), []);

    return {
        data: result?.data ?? null,
        error_key: result?.error_key ?? null,
        is_loading: result === null,
        refresh,
    };
}
