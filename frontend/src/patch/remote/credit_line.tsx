import type { PatchCredit, PatchLineage } from '../../api/types';
import { useT } from '../../i18n/lang_context';

interface CreditProps {
    label: string;
    credit: PatchCredit;
    on_open: (id: number) => void;
}

function Credit({ label, credit, on_open }: CreditProps) {
    const { id, title, owner } = credit;
    return (
        <span>
            {label}{' '}
            {id === null ? (
                title
            ) : (
                <button className="patches-panel__credit-link" onClick={() => on_open(id)}>
                    {title}
                </button>
            )}{' '}
            ({owner})
        </span>
    );
}

interface CreditLineProps extends PatchLineage {
    on_open: (id: number) => void;
}

export function CreditLine({ source, origin, on_open }: CreditLineProps) {
    const t = useT();
    if (!source) return null;
    return (
        <div className="patches-panel__credit">
            <Credit label={t('credit_based_on')} credit={source} on_open={on_open} />
            {origin && <Credit label={t('credit_original')} credit={origin} on_open={on_open} />}
        </div>
    );
}
