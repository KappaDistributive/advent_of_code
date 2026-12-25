#include <algorithm>
#include <cassert>
#include <cstdint>
#include <filesystem>
#include <queue>
#include <regex> // NOLINT
#include <tuple>

#include "../utils/geometry.hpp"
#include "../utils/input.hpp"

#ifdef DEBUG
#define DBGVAR(os, var)                                                        \
  (os) << "DBG: " << __FILE__ << "(" << __LINE__ << ") " << #var << " = ["     \
       << (var) << "]" << std::endl
#else
#define DBGVAR(os, var)                                                        \
  do {                                                                         \
  } while (0)
#endif

using std::size_t;

static const std::regex bot_regex{
    "pos=<(-?\\d+),(-?\\d+),(-?\\d+)>, r=(-?\\d+)"};

using Position = utils::geometry::Point<int, 3>;

struct NanoBot {
  Position position;
  size_t radius;

  explicit NanoBot(const std::string &description) {
    std::smatch matches;
    std::regex_match(description, matches, bot_regex);
    assert(matches.size() == 5);

    this->position = Position{std::array<int, 3>{
        std::stoi(matches[1].str()),
        std::stoi(matches[2].str()),
        std::stoi(matches[3].str()),
    }};
    this->radius = std::stoi(matches[4].str());
  }

  bool is_in_range(NanoBot other) const noexcept {
    return static_cast<size_t>(this->position.manhatten_distance(
               other.position)) <= this->radius;
  }
};

std::ostream &operator<<(std::ostream &os, NanoBot bot) {
  os << bot.position << ", r=" << bot.radius;
  return os;
}

std::vector<NanoBot> parse_input(const std::vector<std::string> &input) {
  std::vector<NanoBot> bots;
  for (auto line : input) {
    bots.push_back(NanoBot(line));
  }

  return bots;
}

auto part_one(const std::vector<std::string> &input) {
  auto bots = parse_input(input);
  std::sort(bots.begin(), bots.end(),
            [](NanoBot lhs, NanoBot rhs) { return lhs.radius > rhs.radius; });
  assert(bots[0].radius > bots[1].radius);

  size_t bots_in_range{0};
  for (auto bot : bots) {
    bots_in_range += bots[0].is_in_range(bot);
  }

  return bots_in_range;
}

// Axis-aligned cube [min, min + size) with size a power of two.
struct Box {
  std::array<int64_t, 3> min;
  int64_t size;

  // Manhattan distance from a point to the closest point in the box.
  int64_t distance_to(const std::array<int64_t, 3> &point) const noexcept {
    int64_t distance{0};
    for (size_t axis = 0; axis < 3; ++axis) {
      const int64_t low = this->min[axis];
      const int64_t high = this->min[axis] + this->size - 1;
      if (point[axis] < low) {
        distance += low - point[axis];
      } else if (point[axis] > high) {
        distance += point[axis] - high;
      }
    }
    return distance;
  }

  size_t bots_in_reach(const std::vector<NanoBot> &bots) const noexcept {
    size_t count{0};
    for (const auto &bot : bots) {
      const std::array<int64_t, 3> position{bot.position[0], bot.position[1],
                                            bot.position[2]};
      count += this->distance_to(position) <= static_cast<int64_t>(bot.radius);
    }
    return count;
  }
};

// Branch and bound over an octree: the number of bots reaching a box is an
// upper bound for every point inside it and its distance to the origin is a
// lower bound, so the first unit box popped is optimal.
auto part_two(const std::vector<std::string> &input) {
  const auto bots = parse_input(input);

  int64_t extent{0};
  for (const auto &bot : bots) {
    for (size_t axis = 0; axis < 3; ++axis) {
      extent =
          std::max(extent, std::abs(static_cast<int64_t>(bot.position[axis])) +
                               static_cast<int64_t>(bot.radius));
    }
  }
  int64_t size{1};
  while (size < 2 * extent + 1) {
    size *= 2;
  }

  const std::array<int64_t, 3> origin{0, 0, 0};
  // (bots in reach, -distance to origin, -size); max-heap pops best first.
  using Entry = std::tuple<size_t, int64_t, int64_t, Box>;
  auto compare = [](const Entry &lhs, const Entry &rhs) {
    return std::tie(std::get<0>(lhs), std::get<1>(lhs), std::get<2>(lhs)) <
           std::tie(std::get<0>(rhs), std::get<1>(rhs), std::get<2>(rhs));
  };
  std::priority_queue<Entry, std::vector<Entry>, decltype(compare)> queue(
      compare);

  auto push = [&](const Box &box) {
    queue.emplace(box.bots_in_reach(bots), -box.distance_to(origin), -box.size,
                  box);
  };
  push(Box{{-size / 2, -size / 2, -size / 2}, size});

  while (!queue.empty()) {
    const auto [count, negative_distance, negative_size, box] = queue.top();
    queue.pop();
    if (box.size == 1) {
      return -negative_distance;
    }
    const int64_t half = box.size / 2;
    for (int octant = 0; octant < 8; ++octant) {
      push(Box{{box.min[0] + ((octant & 1) ? half : 0),
                box.min[1] + ((octant & 2) ? half : 0),
                box.min[2] + ((octant & 4) ? half : 0)},
               half});
    }
  }

  return int64_t{-1};
}

int main() {
  // std::filesystem::path input_path{"../../data/2018/input_23_mock.txt"};
  std::filesystem::path input_path{"../../data/2018/input_23.txt"};
  utils::Reader reader(input_path);
  auto input = reader.get_lines();

  auto answer_one = part_one(input);
  std::cout << "The answer to part one is: " << answer_one << std::endl;
  auto answer_two = part_two(input);
  std::cout << "The answer to part two is: " << answer_two << std::endl;

  return 0;
}
