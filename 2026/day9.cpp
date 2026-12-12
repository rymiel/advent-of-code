#include "lib.hpp"
#include "main.hpp"
#include "map2d.hpp"
#include <cmath>
#include <cstdint>
#include <iostream>
#include <map>
#include <set>
#include <utility>
#include <vector>

using Map = Map2D<char>;

std::map<Point, char> corners = {
    {{1, 1}, 'F'}, {{-1, 1}, '7'}, {{1, -1}, 'L'}, {{-1, -1}, 'J'}, {{1, 0}, '-'}, {{0, 1}, '|'},
};
std::map<Point, std::set<char>> connectable = {
    {{1, 0}, {'-', '7', 'J'}},
    {{0, 1}, {'|', 'L', 'J'}},
    {{-1, 0}, {'-', 'F', 'L'}},
    {{0, -1}, {'|', 'F', '7'}},
};

bool try_fill(Map& map) {
  std::vector<std::pair<Point, char>> fillable{};

  for (auto p : map.points()) {
    if (map[p] != '.')
      continue;
    int unblocked = 0;
    int forced = 0;
    Point u_offset{};
    Point f_offset{};
    for (auto n : Point::cardinals) {
      auto v = map.get_or(p + n, '#');
      if (v == '.' || connectable.at(n).contains(v)) {
        unblocked++;
        u_offset = u_offset + n;
        if (u_offset == Point{})
          u_offset = Point{std::abs(n.x), std::abs(n.y)};
      }
      if (connectable.at(n).contains(v)) {
        forced++;
        f_offset = f_offset + n;
        if (f_offset == Point{})
          f_offset = Point{std::abs(n.x), std::abs(n.y)};
      }
    }

    if (unblocked == 2)
      fillable.push_back({p, corners.at(u_offset)});
    else if (forced == 2)
      fillable.push_back({p, corners.at(f_offset)});
  }

  for (auto [p, i] : fillable)
    map[p] = i;

  return !fillable.empty();
}

auto parse() {
  auto lines = read_lines();
  return Map::from_lines(lines);
}

auto base_cost(char c) -> uint64_t {
  switch (c) {
  case '|': return 2;
  case '-': return 3;
  case 'F': return 5;
  case '7': return 7;
  case 'L': return 11;
  case 'J': return 13;
  default: return 0;
  }
}

auto cost(const Map& map) {
  uint64_t sum = 0;
  for (auto p : map.points())
    sum += base_cost(map[p]) * (1 + p.y + p.x * 1000);
  return sum;
}

void part1() {
  auto map = parse();
  while (try_fill(map))
    ;
  std::cout << cost(map) << "\n";
}

void part2() {}
