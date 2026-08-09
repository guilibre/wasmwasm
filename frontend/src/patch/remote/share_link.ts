import { useEffect, useRef } from 'react';
import { ApiError } from '../../api/client';

const SHARE_HASH = /^#\/p\/(\d+)$/;

export function share_url(id: number): string {
    return `${window.location.origin}${window.location.pathname}#/p/${id}`;
}

function clear_hash() {
    window.history.replaceState(null, '', window.location.pathname + window.location.search);
}

export function useShareLink(
    open: (id: number) => Promise<boolean>,
    on_error: (e: unknown) => void,
) {
    const handlers_ref = useRef({ open, on_error });
    useEffect(() => {
        handlers_ref.current = { open, on_error };
    });

    const pending_ref = useRef<number | null>(null);

    useEffect(() => {
        const open_from_hash = async () => {
            const match = SHARE_HASH.exec(window.location.hash);
            if (!match) return;
            const id = Number(match[1]);
            if (pending_ref.current === id) return;
            pending_ref.current = id;
            try {
                await handlers_ref.current.open(id);
                clear_hash();
            } catch (e) {
                if (e instanceof ApiError) clear_hash();
                handlers_ref.current.on_error(e);
            } finally {
                pending_ref.current = null;
            }
        };
        const on_hash_change = () => void open_from_hash();
        on_hash_change();
        window.addEventListener('hashchange', on_hash_change);
        return () => window.removeEventListener('hashchange', on_hash_change);
    }, []);
}
