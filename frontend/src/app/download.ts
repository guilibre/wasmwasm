const REVOKE_DELAY_MS = 60_000;

interface SaveFilePickerOptions {
    suggestedName: string;
    types: { description: string; accept: Record<string, string[]> }[];
}

type SaveFilePicker = (options: SaveFilePickerOptions) => Promise<FileSystemFileHandle>;

declare global {
    interface Window {
        showSaveFilePicker?: SaveFilePicker;
    }
}

function download_blob(blob: Blob, filename: string) {
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url;
    a.download = filename;
    a.click();
    setTimeout(() => URL.revokeObjectURL(url), REVOKE_DELAY_MS);
}

function ask_filename(filename: string, extension: string, question: string): string | null {
    const answer = window.prompt(question, filename.slice(0, -extension.length));
    if (answer === null) return null;
    const name = answer.trim();
    if (!name) return filename;
    return name.toLowerCase().endsWith(extension) ? name : `${name}${extension}`;
}

export async function save_blob(
    blob: Blob,
    filename: string,
    name_question: string,
): Promise<'saved' | 'cancelled'> {
    const extension = filename.slice(filename.lastIndexOf('.'));
    if (window.showSaveFilePicker) {
        try {
            const handle = await window.showSaveFilePicker({
                suggestedName: filename,
                types: [
                    {
                        description: extension.slice(1).toUpperCase(),
                        accept: { [blob.type]: [extension] },
                    },
                ],
            });
            await blob.stream().pipeTo(await handle.createWritable());
            return 'saved';
        } catch (e) {
            if (e instanceof DOMException && e.name === 'AbortError') return 'cancelled';
            console.error('saving to the chosen file failed', e);
        }
    }
    const chosen_name = ask_filename(filename, extension, name_question);
    if (chosen_name === null) return 'cancelled';
    download_blob(blob, chosen_name);
    return 'saved';
}

export async function save_recording(
    blob: Blob,
    filename: string,
    name_question: string,
    discard_question: string,
) {
    while ((await save_blob(blob, filename, name_question)) === 'cancelled') {
        if (window.confirm(discard_question)) return;
    }
}

export function recording_filename(title?: string): string {
    const name = (title ?? '').replace(/[^\p{L}\p{N} _-]/gu, '').trim() || 'wasmwasm';
    const now = new Date();
    const pad = (n: number) => String(n).padStart(2, '0');
    const date = [now.getFullYear(), pad(now.getMonth() + 1), pad(now.getDate())].join('-');
    const time = [pad(now.getHours()), pad(now.getMinutes()), pad(now.getSeconds())].join('-');
    return `${name} ${date} ${time}.wav`;
}
