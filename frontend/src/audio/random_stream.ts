function mix(value: number): number {
    let h = value | 0;
    h = Math.imul(h ^ (h >>> 16), 0x85ebca6b);
    h = Math.imul(h ^ (h >>> 13), 0xc2b2ae35);
    return (h ^ (h >>> 16)) >>> 0;
}

export class RandomStream {
    private state: number;

    private constructor(state: number) {
        this.state = state;
    }

    static from_seed(seed: number): RandomStream {
        const high = Math.floor(seed / 2 ** 32);
        return new RandomStream(mix((seed >>> 0) ^ mix(high + 0x5bd1e995)));
    }

    static unseeded(): RandomStream {
        return RandomStream.from_seed(Math.floor(Math.random() * 2 ** 48));
    }

    next(): number {
        this.state = (this.state + 0x9e3779b9) >>> 0;
        return mix(this.state) / 2 ** 32;
    }

    split(index: number): RandomStream {
        return new RandomStream(
            mix(mix(this.state ^ 0x27d4eb2f) + Math.imul(index + 1, 0x165667b1)),
        );
    }
}
