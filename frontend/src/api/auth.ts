import { api_request } from './client';
import { get_session, set_session, type Session } from './session';
import type { CurrentUser } from './types';

export async function register(username: string, password: string): Promise<void> {
    set_session(
        await api_request<Session>('/register', {
            method: 'POST',
            body: { username, password },
        }),
    );
}

export async function login(username: string, password: string): Promise<void> {
    set_session(
        await api_request<Session>('/login', {
            method: 'POST',
            body: { username, password },
        }),
    );
}

export function logout() {
    set_session(null);
}

export async function verify_session(): Promise<void> {
    if (!get_session()) return;
    try {
        await api_request<CurrentUser>('/me');
    } catch (e) {
        console.warn(e);
    }
}
