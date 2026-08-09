import { get_session, set_session } from './session';

const API_URL = import.meta.env.VITE_API_URL ?? 'http://localhost:8080';

export class ApiError extends Error {
    status: number;

    constructor(status: number, message: string) {
        super(message);
        this.status = status;
    }
}

export async function api_request<T>(
    path: string,
    options: { method?: string; body?: unknown } = {},
): Promise<T> {
    const token = get_session()?.token;
    const headers: Record<string, string> = {};
    if (token) headers['Authorization'] = `Bearer ${token}`;
    if (options.body !== undefined) headers['Content-Type'] = 'application/json';

    const res = await fetch(`${API_URL}${path}`, {
        method: options.method ?? 'GET',
        headers,
        body: options.body !== undefined ? JSON.stringify(options.body) : undefined,
    });

    if (!res.ok) {
        if (res.status === 401 && token && get_session()?.token === token) set_session(null);
        const message = await res.text().catch(() => res.statusText);
        throw new ApiError(res.status, message || res.statusText);
    }

    const text = await res.text();
    return text ? (JSON.parse(text) as T) : (undefined as T);
}
