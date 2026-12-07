#include "lib.hpp"
#include "main.hpp"
#include "map2d.hpp"
#include <iostream>
#include <sstream>
#include <string>
#include <unordered_set>
#include <vector>

#include "z3++.h"

using Map = std::unordered_map<std::string, Point>;

enum struct Kind { At, From, Between };

struct Operation {
  Kind kind;
  std::string name;
  Point point;
  std::string a;
  std::string b;
};

auto parse() {
  auto lines = read_lines();
  std::vector<Operation> ops;
  for (auto& line : lines) {
    Kind kind;
    std::stringstream ss{line};
    std::string name, a, b, _;
    int x{}, y{};
    ss >> name;
    ss >> _; // is
    if (line.contains("is at")) {
      kind = Kind::At;
      ss >> _; // at
      ss >> x;
      ss.ignore(1, ',');
      ss >> y;
    } else if (line.contains("from")) {
      kind = Kind::From;
      ss >> x;
      ss.ignore(1, ',');
      ss >> y;
      ss >> _; // from
      ss >> a;
    } else {
      kind = Kind::Between;
      ss >> _; // between
      ss >> a;
      ss >> _; // and
      ss >> b;
      if (b > a)
        std::swap(a, b);
    }

    ops.push_back(Operation{kind, name, Point{x, y}, a, b});
  }

  return ops;
}

bool try_fill(const std::vector<Operation>& ops, Map& map) {
  std::vector<Map::value_type> fillable{};
  for (auto& op : ops) {
    if (map.contains(op.name))
      continue;
    switch (op.kind) {
    case Kind::At: fillable.emplace_back(op.name, op.point); break;
    case Kind::From:
      if (map.contains(op.a))
        fillable.emplace_back(op.name, map.at(op.a) + op.point);
      break;
    case Kind::Between:
      if (map.contains(op.a) && map.contains(op.b)) {
        Point a = map.at(op.a);
        Point b = map.at(op.b);
        Point between = Point{(a.x + b.x) / 2, (a.y + b.y) / 2};
        fillable.emplace_back(op.name, between);
      }
      break;
    }
  }

  for (auto& v : fillable)
    map.insert(v);

  return !fillable.empty();
}

void part1() {
  auto ops = parse();
  Map map{};
  while (try_fill(ops, map))
    ;

  std::cout << map["SHOVEL"] << "\n";
}

void part2() {
  auto ops = parse();

  std::unordered_set<std::string> points{};
  for (const auto& op : ops) {
    points.insert(op.name);
    if (op.a != std::string{})
      points.insert(op.a);
    if (op.b != std::string{})
      points.insert(op.b);
  }

  z3::context ctx;
  z3::solver s(ctx);
  std::unordered_map<std::string, std::pair<z3::expr, z3::expr>> vars{};
  for (const auto& point : points) {
    auto x = point + std::string{'x'};
    auto y = point + std::string{'y'};
    auto x_expr = ctx.real_const(x.c_str());
    auto y_expr = ctx.real_const(y.c_str());
    vars.try_emplace(point, std::move(x_expr), std::move(y_expr));
  }

  for (const auto& op : ops) {
    auto& [x, y] = vars.at(op.name);

    switch (op.kind) {
    case Kind::At: {
      s.add(x == op.point.x);
      s.add(y == op.point.y);
      break;
    }
    case Kind::From: {
      auto& [ax, ay] = vars.at(op.a);
      s.add(x == (ax + op.point.x));
      s.add(y == (ay + op.point.y));
      break;
    }
    case Kind::Between: {
      auto& [ax, ay] = vars.at(op.a);
      auto& [bx, by] = vars.at(op.b);
      s.add(x == ((ax + bx) / 2));
      s.add(y == ((ay + by) / 2));
    }
    }
  }

  std::cout << s.check() << "\n";
  auto& [x, y] = vars.at("X");
  std::cout << s.get_model().eval(x).as_int64() << "," << s.get_model().eval(y).as_int64() << "\n";
}
