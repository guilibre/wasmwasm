import { useSyncExternalStore } from 'react';
import { get_session, subscribe_session } from '../api/session';
import type { CurrentUser } from '../api/types';

export function useCurrentUser(): CurrentUser | null {
    return useSyncExternalStore(subscribe_session, get_session)?.user ?? null;
}
