#include "lib.hpp"
#include "main.hpp"
#include <iostream>
#include <vector>
#include <unordered_map>

auto parse() {
  std::string program;
  std::cin >> program;

  std::vector<int> indices;
  for (char c : program) {
    switch (c) {
      case 'r': indices.push_back(0); break;
      case 'o': indices.push_back(1); break;
      case 'y': indices.push_back(2); break;
      case 'g': indices.push_back(3); break;
      case 'b': indices.push_back(4); break;
      case 'v': indices.push_back(5); break;
    }
  }

  return indices;
}

void part1() {
  auto indices = parse();
  uint64_t total = 0;
  int current = 0;
  for (auto i : indices) {
    auto diff = mod(i - current, 6);
    if (diff == 0) diff = 6;
    total += diff;
    current = i;
  }
  std::cout << total << "\n";
}

void part2() {
  auto indices = parse();
  std::unordered_map<int, int> count{};
  for (int n : indices) {
    count[n]++;
  }

  uint64_t total = 0;
  int current = 0;
  while (true) {
    bool found = false;
    for (int i = 0; i < 6; i++) {
      auto candidate = mod(current - i, 6);
      if (count[candidate] > 0) {
        count[candidate]--;
        total += (6 - i);
        current = candidate;
        found = true;
        break;
      }
    }
    if (!found) break;
  }

  std::cout << total << "\n";
}
