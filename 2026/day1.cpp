#include "main.hpp"
#include <iostream>
#include <vector>
#include <unordered_map>
#include <utility>
#include <algorithm>

auto parse() {
  std::vector<int> nums;
  int n;
  while (std::cin >> n) {
    nums.push_back(n);
  }

  std::unordered_map<int, int> count{};
  for (int n : nums) {
    count[n]++;
  }

  std::vector<std::pair<int, int>> results{};
  for (auto [k, v] : count) {
    results.emplace_back(k, v);
  }

  return results;
}

void part1() {
  auto results = parse();
  std::ranges::sort(results, std::greater{}, [&] ( auto p ) { return p.second; });
  std::cout << results[0].first * results[1].first * results[2].first << "\n";
}

void part2() {
  auto results = parse();
  std::ranges::sort(results, std::less{}, [&] ( auto p ) { return p.second; });
  std::cout << results[0].first * results[1].first * results[2].first << "\n";
}
