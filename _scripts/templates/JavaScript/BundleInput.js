// PAX/tar member reader used only when --bundle-glob is specified.
class StreamReader {
    constructor() {
        this.iterator = process.stdin[Symbol.asyncIterator]();
        this.chunk = Buffer.alloc(0);
        this.offset = 0;
    }

    async read(size) {
        const parts = [];
        let remaining = size;
        while (remaining > 0) {
            if (this.offset === this.chunk.length) {
                const next = await this.iterator.next();
                if (next.done) {
                    if (remaining === size) return null;
                    throw new Error('truncated tar archive');
                }
                this.chunk = next.value;
                this.offset = 0;
                continue;
            }
            const count = Math.min(remaining, this.chunk.length - this.offset);
            parts.push(this.chunk.subarray(this.offset, this.offset + count));
            this.offset += count;
            remaining -= count;
        }
        return Buffer.concat(parts, size);
    }

    async skip(size) {
        while (size > 0) {
            const count = Math.min(size, 65536);
            if (await this.read(count) === null) throw new Error('truncated tar archive');
            size -= count;
        }
    }

    async close() {
        if (this.iterator.return) await this.iterator.return();
    }
}

function field(data, start, length) {
    const end = data.indexOf(0, start);
    return data.subarray(start, end < 0 || end > start + length ? start + length : end).toString('utf8');
}

function paxPath(data) {
    let offset = 0;
    let path = null;
    while (offset < data.length) {
        const space = data.indexOf(32, offset);
        if (space < 0) throw new Error('invalid PAX record');
        const length = Number(data.subarray(offset, space).toString('ascii'));
        if (!Number.isSafeInteger(length) || length <= 0 || offset + length > data.length)
            throw new Error('invalid PAX record length');
        const record = data.subarray(space + 1, offset + length - 1).toString('utf8');
        if (record.startsWith('path=')) path = record.substring(5);
        offset += length;
    }
    return path;
}

function globRegex(pattern) {
    if (!pattern) throw new Error('--bundle-glob requires a nonempty pattern');
    pattern = pattern.replaceAll('\\', '/');
    let expression = '^';
    for (let i = 0; i < pattern.length;) {
        if (pattern.startsWith('**/', i)) { expression += '(?:[^/]+/)*'; i += 3; }
        else if (pattern.startsWith('**', i)) { expression += '.*'; i += 2; }
        else if (pattern[i] === '*') { expression += '[^/]*'; i++; }
        else if (pattern[i] === '?') { expression += '[^/]'; i++; }
        else { expression += pattern[i].replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); i++; }
    }
    return new RegExp(expression + '$');
}

export async function readBundle(pattern, stopAfter, onMember) {
    const matcher = globRegex(pattern);
    stopAfter = stopAfter?.replaceAll('\\', '/');
    const input = new StreamReader();
    let pendingPath = null;
    while (true) {
        const header = await input.read(512);
        if (header === null) return;
        if (header.every(byte => byte === 0)) return;
        let name = field(header, 0, 100);
        const prefix = field(header, 345, 155);
        if (prefix) name = `${prefix}/${name}`;
        const size = Number.parseInt(field(header, 124, 12).trim(), 8);
        if (!Number.isSafeInteger(size) || size < 0) throw new Error('invalid tar member size');
        const type = header[156];
        if (type === 120) {
            pendingPath = paxPath(await input.read(size));
        } else if (type === 48 || type === 0) {
            name = pendingPath ?? name;
            pendingPath = null;
            name = name.replaceAll('\\', '/');
            if (matcher.test(name)) {
                const body = await input.read(size);
                onMember(name, body.toString('utf8'));
                if (name === stopAfter) {
                    await input.close();
                    return;
                }
            } else await input.skip(size);
        } else {
            if (type !== 103) pendingPath = null;
            await input.skip(size);
        }
        await input.skip((512 - (size % 512)) % 512);
    }
}
