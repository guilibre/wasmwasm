import type { CurrentUser } from './types';

export interface Session {
    token: string;
    user: CurrentUser;
}

const STORAGE_KEY = 'wasmwasm_session';

function parse_session(raw: string | null): Session | null {
    if (!raw) return null;
    try {
        const value = JSON.parse(raw) as Partial<Session> | null;
        if (typeof value?.token !== 'string' || typeof value.user?.username !== 'string') {
            return null;
        }
        return { token: value.token, user: value.user };
    } catch {
        return null;
    }
}

function read_stored_session(): Session | null {
    try {
        return parse_session(localStorage.getItem(STORAGE_KEY));
    } catch {
        return null;
    }
}

let current: Session | null = read_stored_session();
const listeners = new Set<() => void>();

function publish(session: Session | null) {
    current = session;
    listeners.forEach((listener) => listener());
}

window.addEventListener('storage', (e) => {
    if (e.key === STORAGE_KEY || e.key === null) publish(parse_session(e.newValue));
});

export function get_session(): Session | null {
    return current;
}

export function set_session(session: Session | null) {
    try {
        if (session) localStorage.setItem(STORAGE_KEY, JSON.stringify(session));
        else localStorage.removeItem(STORAGE_KEY);
    } catch (e) {
        console.error(e);
    }
    publish(session);
}

export function subscribe_session(listener: () => void): () => void {
    listeners.add(listener);
    return () => listeners.delete(listener);
}
