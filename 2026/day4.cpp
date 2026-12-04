#include "lib.hpp"
#include "main.hpp"
#include <iostream>
#include <sstream>

auto merge_into(char c, size_t index, std::string& pattern) -> bool {
  if (c == '?')
    return true;
  if (pattern.at(index) == c)
    return true;
  if (pattern.at(index) == '?') {
    pattern.at(index) = c;
    return true;
  }
  return false;
}

auto solve(const std::string& line) {
  for (size_t period = 1; period < line.size(); period++) {
    std::string pattern(period, '?');
    bool ok = true;
    for (size_t i = 0; i < line.size(); i++) {
      if (!merge_into(line[i], i % period, pattern)) {
        ok = false;
        break;
      }
    }

    if (ok) {
      return period;
      break;
    }
  }
  return line.size();
}

void part1() {
  auto lines = read_lines();
  size_t total = 0;
  for (auto& line : lines) {
    total += solve(line);
  }
  std::cout << total << '\n';
}

void part2() {
  std::stringstream ss{};
  read_lines([&] (const std::string& s) { ss << s; });
  std::cout << solve(ss.str()) << "\n";
}
