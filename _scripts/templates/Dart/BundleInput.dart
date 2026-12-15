import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:math';

class _BundleReader {
  final StreamIterator<List<int>> _chunks = StreamIterator(stdin);
  List<int> _current = [];
  int _offset = 0;

  Future<List<int>> read(int size) async {
    final result = <int>[];
    while (result.length < size) {
      if (_offset == _current.length) {
        if (!await _chunks.moveNext()) {
          if (result.isEmpty) return result;
          throw FormatException('truncated tar archive');
        }
        _current = _chunks.current;
        _offset = 0;
        continue;
      }
      final count = min(size - result.length, _current.length - _offset);
      result.addAll(_current.getRange(_offset, _offset + count));
      _offset += count;
    }
    return result;
  }

  Future<void> skip(int size) async {
    while (size > 0) {
      final part = await read(min(size, 65536));
      if (part.isEmpty) throw FormatException('truncated tar archive');
      size -= part.length;
    }
  }

  Future<void> close() => _chunks.cancel();
}

String _field(List<int> data, int start, int length) {
  var end = start;
  while (end < start + length && data[end] != 0) end++;
  return utf8.decode(data.sublist(start, end));
}

RegExp _glob(String pattern) {
  if (pattern.isEmpty) throw ArgumentError('--bundle-glob requires a pattern');
  pattern = pattern.replaceAll('\\', '/');
  final result = StringBuffer('^');
  for (var i = 0; i < pattern.length;) {
    if (pattern.startsWith('**/', i)) { result.write('(?:[^/]+/)*'); i += 3; }
    else if (pattern.startsWith('**', i)) { result.write('.*'); i += 2; }
    else if (pattern[i] == '*') { result.write('[^/]*'); i++; }
    else if (pattern[i] == '?') { result.write('[^/]'); i++; }
    else { result.write(RegExp.escape(pattern[i])); i++; }
  }
  result.write(r'$');
  return RegExp(result.toString());
}

Future<void> readBundle(String pattern, String? stopAfter, Future<void> Function(String, String) parse) async {
  final matcher = _glob(pattern);
  stopAfter = stopAfter?.replaceAll('\\', '/');
  final input = _BundleReader();
  String? pendingPath;
  try {
  while (true) {
    final header = await input.read(512);
    if (header.isEmpty) return;
    if (header.length != 512) throw FormatException('truncated tar header');
    if (header.every((byte) => byte == 0)) return;
    var name = _field(header, 0, 100);
    final prefix = _field(header, 345, 155);
    if (prefix.isNotEmpty) name = '$prefix/$name';
    final size = int.parse(_field(header, 124, 12).trim(), radix: 8);
    final type = header[156];
    if (type == 120) { // PAX local extended header
      final data = await input.read(size);
      pendingPath = null;
      var offset = 0;
      while (offset < data.length) {
        final space = data.indexOf(32, offset);
        if (space < 0) throw FormatException('invalid PAX record');
        final length = int.parse(ascii.decode(data.sublist(offset, space)));
        if (length <= 0 || offset + length > data.length) throw FormatException('invalid PAX record length');
        final record = utf8.decode(data.sublist(space + 1, offset + length - 1));
        if (record.startsWith('path=')) pendingPath = record.substring(5);
        offset += length;
      }
    } else if (type == 48 || type == 0) {
      name = pendingPath ?? name;
      pendingPath = null;
      name = name.replaceAll('\\', '/');
      if (matcher.hasMatch(name)) {
        await parse(name, utf8.decode(await input.read(size)));
        if (name == stopAfter) return;
      } else {
        await input.skip(size);
      }
    } else {
      if (type != 103) pendingPath = null;
      await input.skip(size);
    }
    await input.skip((512 - (size % 512)) % 512);
  }
  } finally {
    await input.close();
  }
}
