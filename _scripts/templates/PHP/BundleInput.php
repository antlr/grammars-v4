<?php
function bundle_glob_regex(string $glob): string {
    if ($glob === '') throw new InvalidArgumentException('--bundle-glob requires a pattern');
    $glob = str_replace('\\', '/', $glob);
    $expression = '';
    for ($i = 0; $i < strlen($glob);) {
        if (substr($glob, $i, 3) === '**/') { $expression .= '(?:[^/]+/)*'; $i += 3; }
        elseif (substr($glob, $i, 2) === '**') { $expression .= '.*'; $i += 2; }
        elseif ($glob[$i] === '*') { $expression .= '[^/]*'; $i++; }
        elseif ($glob[$i] === '?') { $expression .= '[^/]'; $i++; }
        else { $expression .= preg_quote($glob[$i], '~'); $i++; }
    }
    return '~^' . $expression . '$~D';
}

function bundle_read_exact($stream, int $size): string {
    $result = '';
    while (strlen($result) < $size) {
        $chunk = fread($stream, min(65536, $size - strlen($result)));
        if ($chunk === false || $chunk === '') throw new RuntimeException('truncated tar archive');
        $result .= $chunk;
    }
    return $result;
}

function bundle_skip($stream, int $size): void {
    while ($size > 0) { $chunk = bundle_read_exact($stream, min(65536, $size)); $size -= strlen($chunk); }
}

function read_bundle(string $glob, ?string $stop_after, callable $parse): void {
    $matcher = bundle_glob_regex($glob);
    if ($stop_after !== null) $stop_after = str_replace('\\', '/', $stop_after);
    $stream = fopen('php://stdin', 'rb');
    $pendingPath = null;
    while (true) {
        $first = fread($stream, 1);
        if ($first === '' || $first === false) break;
        $header = $first . bundle_read_exact($stream, 511);
        if ($header === str_repeat("\0", 512)) break;
        $name = rtrim(substr($header, 0, 100), "\0");
        $prefix = rtrim(substr($header, 345, 155), "\0");
        if ($prefix !== '') $name = $prefix . '/' . $name;
        $size = octdec(trim(substr($header, 124, 12), " \0"));
        $type = $header[156];
        if ($type === 'x') {
            $data = bundle_read_exact($stream, $size);
            $pendingPath = null;
            $offset = 0;
            while ($offset < strlen($data)) {
                $space = strpos($data, ' ', $offset);
                if ($space === false) throw new RuntimeException('invalid PAX record');
                $length = intval(substr($data, $offset, $space - $offset));
                if ($length <= 0 || $offset + $length > strlen($data)) throw new RuntimeException('invalid PAX record length');
                $record = substr($data, $space + 1, $offset + $length - $space - 2);
                if (str_starts_with($record, 'path=')) $pendingPath = substr($record, 5);
                $offset += $length;
            }
        } elseif ($type === "0" || $type === "\0") {
            if ($pendingPath !== null) $name = $pendingPath;
            $pendingPath = null;
            $name = str_replace('\\', '/', $name);
            if (preg_match($matcher, $name)) {
                $parse($name, bundle_read_exact($stream, $size));
                if ($name === $stop_after) return;
            } else bundle_skip($stream, $size);
        } else {
            if ($type !== 'g') $pendingPath = null;
            bundle_skip($stream, $size);
        }
        bundle_skip($stream, (512 - ($size % 512)) % 512);
    }
}
