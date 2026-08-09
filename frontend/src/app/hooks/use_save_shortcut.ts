import { useEffect } from 'react';

export function useSaveShortcut(save: () => void) {
    useEffect(() => {
        const on_key = (e: KeyboardEvent) => {
            if (!e.ctrlKey && !e.metaKey) return;
            if (e.shiftKey || e.altKey || e.key.toLowerCase() !== 's') return;
            e.preventDefault();
            save();
        };
        window.addEventListener('keydown', on_key);
        return () => window.removeEventListener('keydown', on_key);
    }, [save]);
}
