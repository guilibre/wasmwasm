import type { StringKey } from '../i18n/strings';
import { ApiError } from './client';

export class InvalidPatchDataError extends Error {}

const STATUS_KEYS: Partial<Record<number, StringKey>> = {
    400: 'remote_error_invalid',
    401: 'remote_error_session',
    403: 'remote_error_not_found',
    404: 'remote_error_not_found',
    409: 'auth_error_taken',
    413: 'remote_error_too_large',
    429: 'remote_error_too_many',
};

export function remote_error_key(e: unknown): StringKey {
    if (e instanceof InvalidPatchDataError) return 'invalid_patch_file';
    if (e instanceof ApiError) return STATUS_KEYS[e.status] ?? 'remote_error_server';
    console.error(e);
    return 'remote_error_connection';
}
