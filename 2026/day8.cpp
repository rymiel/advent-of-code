#include "main.hpp"
#include <iostream>
#include <utility>
#include <algorithm>

struct Instructions {
  std::string seed;
  size_t start;
  size_t length;
};

auto parse() {
  Instructions instr{};
  std::cin.ignore(20, ':');
  std::cin >> instr.seed;
  std::cin.ignore(20, ':');
  std::cin >> instr.start;
  std::cin.ignore(20, ':');
  std::cin >> instr.length;
  return instr;
}

auto source(size_t start, size_t target) {
  size_t p = start;
  size_t i = 0;
  while (p + i < target) {
    p += i + 1;
    i++;
  }
  return std::make_pair(i, p);
}

void part1() {
  auto instr = parse();
  std::string pass{};
  pass.append(instr.seed);
  int i = 0;
  while (pass.size() < instr.start + instr.length) {
    std::string buffer{};
    buffer.append(pass, i, i+1);
    std::reverse(buffer.begin(), buffer.end());
    pass.append(buffer);
    i++;
  }
  std::cout << pass.substr(instr.start - 1, instr.length) << "\n";
}

void part2() {
  auto instr = parse();
  instr.start += 100000000000000;
  auto seed = instr.seed.size();
  auto target = instr.start - 1;
  auto [source_offset, target_offset] = source(seed, target);
  auto new_target = source_offset + source_offset + 1;

  std::string pass{};
  pass.append(instr.seed);
  int i = 0;
  while (pass.size() < new_target) {
    std::string buffer{};
    buffer.append(pass, i, i+1);
    std::reverse(buffer.begin(), buffer.end());
    pass.append(buffer);
    i++;
  }
  std::string result = pass.substr(source_offset + source_offset - (target - target_offset) - instr.length + 1, instr.length);
  std::reverse(result.begin(), result.end());
  std::cout << result << "\n";
}
