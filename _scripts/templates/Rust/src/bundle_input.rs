use std::collections::HashMap;
use std::io::{self, Read};

fn invalid(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

fn field(data: &[u8], start: usize, len: usize) -> io::Result<String> {
    let slice = &data[start..start + len];
    let end = slice.iter().position(|&c| c == 0).unwrap_or(len);
    String::from_utf8(slice[..end].to_vec()).map_err(|_| invalid("invalid tar text"))
}

fn read_body(input: &mut impl Read, size: usize) -> io::Result<Vec<u8>> {
    let mut body = vec![0; size];
    input.read_exact(&mut body)?;
    Ok(body)
}

fn skip(input: &mut impl Read, mut size: usize) -> io::Result<()> {
    let mut buffer = [0; 65536];
    while size != 0 {
        let count = size.min(buffer.len());
        input.read_exact(&mut buffer[..count])?;
        size -= count;
    }
    Ok(())
}

fn pax_path(data: &[u8]) -> io::Result<Option<String>> {
    let mut offset = 0;
    let mut path = None;
    while offset < data.len() {
        let space = data[offset..].iter().position(|&b| b == b' ')
            .ok_or_else(|| invalid("invalid PAX record"))? + offset;
        let length: usize = std::str::from_utf8(&data[offset..space])
            .map_err(|_| invalid("invalid PAX record length"))?
            .parse().map_err(|_| invalid("invalid PAX record length"))?;
        if length == 0 || offset + length > data.len() || space + 1 >= offset + length {
            return Err(invalid("invalid PAX record length"));
        }
        let record = std::str::from_utf8(&data[space + 1..offset + length - 1])
            .map_err(|_| invalid("invalid PAX record"))?;
        if let Some(value) = record.strip_prefix("path=") { path = Some(value.to_owned()); }
        offset += length;
    }
    Ok(path)
}

fn glob_matches(pattern: &str, name: &str) -> bool {
    fn visit(p: &[u8], n: &[u8], i: usize, j: usize,
             memo: &mut HashMap<(usize, usize), bool>) -> bool {
        if let Some(&result) = memo.get(&(i, j)) { return result; }
        let result = if i == p.len() { j == n.len() }
            else if p[i..].starts_with(b"**/") {
                visit(p, n, i + 3, j, memo) ||
                    n[j..].iter().position(|&c| c == b'/')
                        .is_some_and(|offset| visit(p, n, i, j + offset + 1, memo))
            } else if p[i..].starts_with(b"**") {
                visit(p, n, i + 2, j, memo) ||
                    (j < n.len() && visit(p, n, i, j + 1, memo))
            } else if p[i] == b'*' {
                visit(p, n, i + 1, j, memo) ||
                    (j < n.len() && n[j] != b'/' && visit(p, n, i, j + 1, memo))
            } else if p[i] == b'?' {
                j < n.len() && n[j] != b'/' && visit(p, n, i + 1, j + 1, memo)
            } else {
                j < n.len() && p[i] == n[j] && visit(p, n, i + 1, j + 1, memo)
            };
        memo.insert((i, j), result);
        result
    }
    visit(pattern.as_bytes(), name.as_bytes(), 0, 0, &mut HashMap::new())
}

pub fn read_bundle(pattern: &str, stop_after: Option<&str>, mut parse: impl FnMut(&str, &str)) -> io::Result<()> {
    if pattern.is_empty() {
        return Err(io::Error::new(io::ErrorKind::InvalidInput, "--bundle-glob requires a pattern"));
    }
    let pattern = pattern.replace('\\', "/");
    let stop_after = stop_after.map(|name| name.replace('\\', "/"));
    let stdin = io::stdin();
    let mut input = stdin.lock();
    let mut pending_path = None;
    loop {
        let mut header = [0u8; 512];
        if input.read(&mut header[..1])? == 0 { return Ok(()); }
        input.read_exact(&mut header[1..])?;
        if header.iter().all(|&c| c == 0) { return Ok(()); }
        let mut name = field(&header, 0, 100)?;
        let prefix = field(&header, 345, 155)?;
        if !prefix.is_empty() { name = format!("{prefix}/{name}"); }
        let size = usize::from_str_radix(field(&header, 124, 12)?.trim(), 8)
            .map_err(|_| invalid("invalid tar member size"))?;
        match header[156] {
            b'x' => { pending_path = pax_path(&read_body(&mut input, size)?)?; }
            b'0' | 0 => {
                if let Some(path) = pending_path.take() { name = path; }
                name = name.replace('\\', "/");
                if glob_matches(&pattern, &name) {
                    let body = String::from_utf8(read_body(&mut input, size)?)
                        .map_err(|_| invalid("tar member is not UTF-8"))?;
                    parse(&name, &body);
                    if stop_after.as_deref() == Some(name.as_str()) { return Ok(()); }
                } else { skip(&mut input, size)?; }
            }
            b'g' => { skip(&mut input, size)?; }
            _ => { pending_path = None; skip(&mut input, size)?; }
        }
        skip(&mut input, (512 - size % 512) % 512)?;
    }
}
