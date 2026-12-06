#include "lib.hpp"
#include "main.hpp"
#include "map2d.hpp"
#include <algorithm>
#include <cmath>
#include <iostream>
#include <map>
#include <set>
#include <sstream>
#include <utility>
#include <vector>

using Graph = std::map<int, std::set<int>>;
using Map = Map2D<int>;
using Used = std::vector<uint8_t>;
constexpr int N = 2027;

bool try_fill(const Graph& graph, Map& map, Used& used) {
  std::vector<std::pair<Point, int>> fillable{};

  for (auto p : map.points()) {
    if (map[p] != 0)
      continue;
    std::vector<int> neighbours{};
    for (auto n : Point::cardinals) {
      auto v = map.get_or(p + n, 0);
      if (v != 0)
        neighbours.push_back(v);
    }
    if (neighbours.empty())
      continue;

    int matching = 0;

    for (auto& [k, v] : graph) {
      if (used[k] != 0)
        continue;

      if (std::ranges::all_of(neighbours, [&](int n) { return v.contains(n); })) {
        if (matching == 0) {
          matching = k;
        } else {
          matching = 0;
          break;
        }
      }
    }

    if (matching != 0)
      fillable.push_back({p, matching});
  }

  for (auto [p, i] : fillable) {
    map[p] = i;
    used[i] = 1;
  }

  return !fillable.empty();
}

auto parse() {
  Graph graph{};
  auto lines = read_lines();
  for (auto& line : lines) {
    std::stringstream ss{line};
    int a, b;
    ss >> a;
    ss.ignore(1, '-');
    while (ss >> b) {
      graph[a].insert(b);
      graph[b].insert(a);
      ss.ignore(1, ',');
    }
  }

  int edge = std::sqrt(graph.size());
  Map map(edge, edge);

  auto corner = std::ranges::find_if(graph, [](const auto& x) { return x.second.size() == 2; });
  map[0, 0] = corner->first;
  auto corner_neighbour = corner->second.begin();
  map[1, 0] = *(corner_neighbour++);
  map[0, 1] = *(corner_neighbour++);

  Used used(N);
  for (auto p : map.points())
    if (map[p] != 0)
      used[map[p]] = 1;

  while (try_fill(graph, map, used))
    ;

  return map;
}

void part1() {
  auto map = parse();
  std::cout << map[map.width / 2, map.width / 2] << "\n";
}

Map rotate(const Map& map) {
  auto edge = map.width;
  Map out{edge, edge};
  for (auto p : map.points())
    out[edge - p.y - 1, p.x] = map[p];
  return out;
}

Map reflect(const Map& map) {
  auto edge = map.width;
  Map out{edge, edge};
  for (auto p : map.points())
    out[edge - p.x - 1, p.y] = map[p];
  return out;
}

void part2() {
  auto map = parse();

  auto want = std::array{
      Point{47, 30},
      Point{29, 59},
      Point{56, 35},
  };

  for (int rotations = 0; rotations < 4; rotations++) {
    for (auto flip : std::array{false, true}) {
      Map transformed = map;
      for (int i = 0; i < rotations; i++)
        transformed = rotate(transformed);
      if (flip)
        transformed = reflect(transformed);

      auto find = [&transformed](int value) -> Point {
        return *std::ranges::find(transformed.points(), value, [&](Point p) { return transformed[p]; });
      };

      Point offset{};
      for (int x = 1; x <= 3; x++) {
        auto diff = want[x - 1] - find(x);
        if (offset == Point{} || offset == diff) {
          offset = diff;
        } else {
          offset = Point{};
          break;
        }
      }

      if (offset != Point{}) {
        std::cout << find(2026) + offset << "\n";
        std::exit(0);
      }
    }
  }
}
