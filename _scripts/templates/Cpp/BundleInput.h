#pragma once
#include <algorithm>
#include <functional>
#include <istream>
#include <regex>
#include <stdexcept>
#include <string>

inline std::string BundleRead(std::istream& input, size_t size) {
    std::string result(size, '\0');
    input.read(result.data(), static_cast<std::streamsize>(size));
    if (static_cast<size_t>(input.gcount()) != size) throw std::runtime_error("truncated tar archive");
    return result;
}

inline void BundleSkip(std::istream& input, size_t size) {
    while (size) {
        size_t chunk = std::min(size, static_cast<size_t>(65536));
        BundleRead(input, chunk);
        size -= chunk;
    }
}

inline std::string BundleField(const std::string& data, size_t start, size_t size) {
    auto end = data.find('\0', start);
    if (end == std::string::npos || end > start + size) end = start + size;
    return data.substr(start, end - start);
}

inline std::regex BundleGlob(const std::string& pattern) {
    if (pattern.empty()) throw std::invalid_argument("--bundle-glob requires a pattern");
    std::string expression = "^";
    for (size_t i = 0; i < pattern.size();) {
        if (pattern.compare(i, 3, "**/") == 0) { expression += "(?:[^/]+/)*"; i += 3; }
        else if (pattern.compare(i, 2, "**") == 0) { expression += ".*"; i += 2; }
        else if (pattern[i] == '*') { expression += "[^/]*"; i++; }
        else if (pattern[i] == '?') { expression += "[^/]"; i++; }
        else {
            if (std::string(".^$|()[]{}+?*\\").find(pattern[i]) != std::string::npos) expression += '\\';
            expression += pattern[i++];
        }
    }
    return std::regex(expression + "$", std::regex::ECMAScript);
}

inline void ReadBundle(std::istream& input, std::string pattern, std::string stopAfter,
                       const std::function<void(const std::string&, const std::string&)>& parse) {
    std::replace(pattern.begin(), pattern.end(), '\\', '/');
    std::replace(stopAfter.begin(), stopAfter.end(), '\\', '/');
    auto matcher = BundleGlob(pattern);
    std::string pendingPath;
    while (true) {
        std::string header(512, '\0');
        input.read(header.data(), 512);
        if (input.gcount() == 0) return;
        if (input.gcount() != 512) throw std::runtime_error("truncated tar header");
        if (header == std::string(512, '\0')) return;
        std::string name = BundleField(header, 0, 100);
        auto prefix = BundleField(header, 345, 155);
        if (!prefix.empty()) name = prefix + "/" + name;
        auto size = std::stoull(BundleField(header, 124, 12), nullptr, 8);
        char type = header[156];
        if (type == 'x') {
            std::string data = BundleRead(input, size);
            pendingPath.clear();
            for (size_t offset = 0; offset < data.size();) {
                auto space = data.find(' ', offset);
                if (space == std::string::npos) throw std::runtime_error("invalid PAX record");
                auto length = std::stoul(data.substr(offset, space - offset));
                if (!length || offset + length > data.size()) throw std::runtime_error("invalid PAX record length");
                auto record = data.substr(space + 1, offset + length - space - 2);
                if (record.compare(0, 5, "path=") == 0) pendingPath = record.substr(5);
                offset += length;
            }
        } else if (type == '0' || type == '\0') {
            if (!pendingPath.empty()) name = pendingPath;
            pendingPath.clear();
            std::replace(name.begin(), name.end(), '\\', '/');
            if (std::regex_match(name, matcher)) {
                parse(name, BundleRead(input, size));
                if (name == stopAfter) return;
            } else BundleSkip(input, size);
        } else {
            if (type != 'g') pendingPath.clear();
            BundleSkip(input, size);
        }
        BundleSkip(input, (512 - (size % 512)) % 512);
    }
}
