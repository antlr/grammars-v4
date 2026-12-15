import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.function.BiConsumer;
import java.util.regex.Pattern;

/** Reads regular members of a PAX/tar stream without extracting files. */
final class BundleInput {
    private BundleInput() { }

    static void read(String glob, String stopAfter, BiConsumer<String, String> parse) throws IOException {
        if (glob == null || glob.isEmpty()) throw new IllegalArgumentException("--bundle-glob requires a pattern");
        Pattern matcher = Pattern.compile(globRegex(glob.replace('\\', '/')));
        stopAfter = stopAfter == null ? null : stopAfter.replace('\\', '/');
        InputStream input = System.in;
        byte[] skipBuffer = new byte[8192];
        String pendingPath = null;
        while (true) {
            byte[] header = input.readNBytes(512);
            if (header.length == 0) return;
            if (header.length != 512) throw new IOException("truncated tar header");
            boolean zero = true;
            for (byte b : header) if (b != 0) { zero = false; break; }
            if (zero) return;
            String name = field(header, 0, 100);
            String prefix = field(header, 345, 155);
            if (!prefix.isEmpty()) name = prefix + "/" + name;
            long size = Long.parseLong(field(header, 124, 12).trim(), 8);
            byte kind = header[156];
            if (kind == 'x') {
                pendingPath = paxPath(readBody(input, size));
            } else if (kind == 'g') {
                skipBody(input, size, skipBuffer);
            } else if (kind == '0' || kind == 0) {
                if (pendingPath != null) name = pendingPath;
                pendingPath = null;
                name = name.replace('\\', '/');
                if (matcher.matcher(name).matches()) {
                    parse.accept(name, new String(readBody(input, size), StandardCharsets.UTF_8));
                    if (name.equals(stopAfter)) return;
                } else skipBody(input, size, skipBuffer);
            } else {
                pendingPath = null;
                skipBody(input, size, skipBuffer);
            }
            long padding = (512 - (size % 512)) % 512;
            skipBody(input, padding, skipBuffer);
        }
    }

    private static byte[] readBody(InputStream input, long size) throws IOException {
        if (size > Integer.MAX_VALUE) throw new IOException("tar member too large");
        byte[] data = input.readNBytes((int) size);
        if (data.length != size) throw new IOException("truncated tar member");
        return data;
    }

    private static void skipBody(InputStream input, long size, byte[] buffer) throws IOException {
        while (size > 0) {
            int count = input.read(buffer, 0, (int) Math.min(size, buffer.length));
            if (count < 0) throw new IOException("truncated tar archive");
            size -= count;
        }
    }

    private static String field(byte[] data, int start, int length) {
        int end = start;
        while (end < start + length && data[end] != 0) end++;
        return new String(data, start, end - start, StandardCharsets.UTF_8);
    }

    private static String paxPath(byte[] data) throws IOException {
        int offset = 0;
        String path = null;
        while (offset < data.length) {
            int space = offset;
            while (space < data.length && data[space] != ' ') space++;
            if (space == data.length) throw new IOException("invalid PAX record");
            int length = Integer.parseInt(new String(data, offset, space - offset, StandardCharsets.US_ASCII));
            if (length <= 0 || offset + length > data.length) throw new IOException("invalid PAX record length");
            String record = new String(data, space + 1, offset + length - space - 2, StandardCharsets.UTF_8);
            if (record.startsWith("path=")) path = record.substring(5);
            offset += length;
        }
        return path;
    }

    private static String globRegex(String glob) {
        StringBuilder result = new StringBuilder("^");
        for (int i = 0; i < glob.length();) {
            if (glob.startsWith("**/", i)) { result.append("(?:[^/]+/)*"); i += 3; }
            else if (glob.startsWith("**", i)) { result.append(".*"); i += 2; }
            else if (glob.charAt(i) == '*') { result.append("[^/]*"); i++; }
            else if (glob.charAt(i) == '?') { result.append("[^/]"); i++; }
            else { result.append(Pattern.quote(glob.substring(i, ++i))); }
        }
        return result.append('$').toString();
    }
}
