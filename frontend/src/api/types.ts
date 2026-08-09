import type { PatchExportData } from '../patch/store/patch_types';

export type { PatchExportData };

export interface PatchCredit {
    id: number | null;
    title: string;
    owner: string;
}

export interface PatchLineage {
    source: PatchCredit | null;
    origin: PatchCredit | null;
}

export interface PatchSummary extends PatchLineage {
    id: number;
    title: string;
    is_public: boolean;
    version: number;
    updated_at: string;
}

export interface PublicPatchSummary extends PatchLineage {
    id: number;
    title: string;
    owner: string;
    updated_at: string;
}

export interface PublicPatchPage {
    patches: PublicPatchSummary[];
    page: number;
    has_more: boolean;
}

export interface PatchDetail {
    id: number;
    title: string;
    owner: string;
    is_public: boolean;
    data: unknown;
}

export interface PatchVersion {
    version: number;
    created_at: string;
}

export interface CurrentUser {
    id: number;
    username: string;
}
