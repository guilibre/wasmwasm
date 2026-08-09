import { useState } from 'react';
import { login, register } from '../api/auth';
import { ApiError } from '../api/client';
import { remote_error_key } from '../api/error_key';
import { useT } from '../i18n/lang_context';
import type { StringKey } from '../i18n/strings';
import './auth_modal.scss';

interface AuthModalProps {
    on_close: () => void;
    on_success?: () => void;
}

type AuthMode = 'login' | 'register';

function auth_error_key(e: unknown, mode: AuthMode): StringKey {
    if (e instanceof ApiError && e.status === 401) return 'auth_error_credentials';
    if (e instanceof ApiError && e.status === 400 && mode === 'register') {
        return 'auth_error_rules';
    }
    return remote_error_key(e);
}

export function AuthModal({ on_close, on_success }: AuthModalProps) {
    const t = useT();
    const [mode, set_mode] = useState<AuthMode>('login');
    const [username, set_username] = useState('');
    const [password, set_password] = useState('');
    const [password_confirmation, set_password_confirmation] = useState('');
    const [error_key, set_error_key] = useState<StringKey | null>(null);
    const [is_submitting, set_is_submitting] = useState(false);

    const change_mode = (next: AuthMode) => {
        set_mode(next);
        set_password_confirmation('');
        set_error_key(null);
    };

    const submit = async () => {
        if (mode === 'register' && password !== password_confirmation) {
            set_error_key('auth_error_password_mismatch');
            return;
        }
        set_error_key(null);
        set_is_submitting(true);
        try {
            await (mode === 'login' ? login : register)(username, password);
            on_success?.();
        } catch (e) {
            set_error_key(auth_error_key(e, mode));
        } finally {
            set_is_submitting(false);
        }
    };

    return (
        <div className="auth-modal__overlay" onClick={on_close}>
            <div className="auth-modal" onClick={(e) => e.stopPropagation()}>
                <div className="auth-modal__tabs">
                    <button
                        className={mode === 'login' ? 'active' : ''}
                        onClick={() => change_mode('login')}
                    >
                        {t('auth_login')}
                    </button>
                    <button
                        className={mode === 'register' ? 'active' : ''}
                        onClick={() => change_mode('register')}
                    >
                        {t('auth_register')}
                    </button>
                    <button className="auth-modal__close" title={t('close')} onClick={on_close}>
                        ×
                    </button>
                </div>
                <form
                    onSubmit={(e) => {
                        e.preventDefault();
                        void submit();
                    }}
                >
                    <label>
                        {t('auth_username')}
                        <input
                            autoFocus
                            required
                            maxLength={50}
                            autoComplete="username"
                            value={username}
                            onChange={(e) => set_username(e.target.value)}
                        />
                    </label>
                    <label>
                        {t('auth_password')}
                        <input
                            type="password"
                            required
                            minLength={mode === 'register' ? 8 : undefined}
                            autoComplete={mode === 'login' ? 'current-password' : 'new-password'}
                            value={password}
                            onChange={(e) => set_password(e.target.value)}
                        />
                    </label>
                    {mode === 'register' && (
                        <label>
                            {t('auth_password_confirmation')}
                            <input
                                type="password"
                                required
                                autoComplete="new-password"
                                value={password_confirmation}
                                onChange={(e) => set_password_confirmation(e.target.value)}
                            />
                        </label>
                    )}
                    {error_key && <span className="auth-modal__error">{t(error_key)}</span>}
                    <button type="submit" disabled={is_submitting}>
                        {t(mode === 'login' ? 'auth_login' : 'auth_create_account')}
                    </button>
                </form>
            </div>
        </div>
    );
}
