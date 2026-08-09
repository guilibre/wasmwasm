import { ApiError, api_request } from './client';
import type {
    PatchDetail,
    PatchExportData,
    PatchSummary,
    PatchVersion,
    PublicPatchPage,
} from './types';

const MAX_PATCH_BYTES = 1024 * 1024;

function encode_data(data: PatchExportData): string {
    const encoded = JSON.stringify(data);
    if (new TextEncoder().encode(encoded).length > MAX_PATCH_BYTES) {
        throw new ApiError(413, 'patch too large');
    }
    return encoded;
}

export async function list_patches(): Promise<PatchSummary[]> {
    const res = await api_request<{ patches: PatchSummary[] }>('/patches');
    return res.patches;
}

export function get_patch(id: number): Promise<PatchDetail> {
    return api_request<PatchDetail>(`/patches/${id}`);
}

export async function create_patch(payload: {
    title: string;
    is_public: boolean;
    data: PatchExportData;
    source_patch_id: number | null;
}): Promise<{ id: number; title: string; is_public: boolean; version: number }> {
    return api_request(`/patches`, {
        method: 'POST',
        body: { ...payload, data: encode_data(payload.data) },
    });
}

export async function update_patch(
    id: number,
    payload: { title?: string; is_public?: boolean; data?: PatchExportData },
): Promise<{ id: number; version?: number }> {
    const { data, ...metadata } = payload;
    return api_request(`/patches/${id}`, {
        method: 'PUT',
        body: data ? { ...metadata, data: encode_data(data) } : metadata,
    });
}

export function delete_patch(id: number): Promise<void> {
    return api_request<void>(`/patches/${id}`, { method: 'DELETE' });
}

export async function list_versions(id: number): Promise<PatchVersion[]> {
    const res = await api_request<{ versions: PatchVersion[] }>(`/patches/${id}/versions`);
    return res.versions;
}

export function get_version(
    id: number,
    version: number,
): Promise<{ version: number; data: unknown }> {
    return api_request(`/patches/${id}/versions/${version}`);
}

export function list_public_patches(search: string, page: number): Promise<PublicPatchPage> {
    const params = new URLSearchParams({ page: String(page) });
    if (search) params.set('q', search);
    return api_request<PublicPatchPage>(`/public/patches?${params}`);
}

export function get_public_patch(id: number): Promise<PatchDetail> {
    return api_request<PatchDetail>(`/public/patches/${id}`);
}
