const CHANNELS = 2;
const BYTES_PER_SAMPLE = 2;
const WAV_HEADER_BYTES = 44;
const FINISH_TIMEOUT_MS = 1000;

export interface Recording {
    finish: () => Promise<Blob | null>;
}

function wav_header(data_bytes: number, sample_rate: number): ArrayBuffer {
    const buffer = new ArrayBuffer(WAV_HEADER_BYTES);
    const view = new DataView(buffer);
    const write_ascii = (offset: number, text: string) => {
        for (let i = 0; i < text.length; i++) view.setUint8(offset + i, text.charCodeAt(i));
    };
    const block_align = CHANNELS * BYTES_PER_SAMPLE;

    write_ascii(0, 'RIFF');
    view.setUint32(4, WAV_HEADER_BYTES - 8 + data_bytes, true);
    write_ascii(8, 'WAVE');
    write_ascii(12, 'fmt ');
    view.setUint32(16, 16, true);
    view.setUint16(20, 1, true);
    view.setUint16(22, CHANNELS, true);
    view.setUint32(24, sample_rate, true);
    view.setUint32(28, sample_rate * block_align, true);
    view.setUint16(32, block_align, true);
    view.setUint16(34, BYTES_PER_SAMPLE * 8, true);
    write_ascii(36, 'data');
    view.setUint32(40, data_bytes, true);
    return buffer;
}

export function start_recording(port: MessagePort, sample_rate: number): Recording {
    const chunks: Int16Array<ArrayBuffer>[] = [];
    let finishing: Promise<Blob | null> | null = null;
    let on_done = () => {};

    const on_message = (event: MessageEvent) => {
        if (event.data.type === 'recording-chunk') chunks.push(event.data.samples);
        if (event.data.type === 'recording-done') on_done();
    };
    port.addEventListener('message', on_message);
    port.postMessage({ type: 'start-recording' });

    const collect = async () => {
        await new Promise<void>((resolve) => {
            const timeout = setTimeout(resolve, FINISH_TIMEOUT_MS);
            on_done = () => {
                clearTimeout(timeout);
                resolve();
            };
            port.postMessage({ type: 'stop-recording' });
        });
        port.removeEventListener('message', on_message);

        const data_bytes = chunks.reduce((total, chunk) => total + chunk.byteLength, 0);
        if (data_bytes === 0) return null;
        return new Blob([wav_header(data_bytes, sample_rate), ...chunks], { type: 'audio/wav' });
    };

    return {
        finish: () => (finishing ??= collect()),
    };
}
