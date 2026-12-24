#pragma once

#include "ast/rational.hpp"
#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <vector>

struct GraphNode;

struct Shape {
    enum class Kind : uint8_t {
        Event,
        Instant,
        Loop,
        Sequence,
        Parallel,
        If,
        Repeat,
        Skip,
        Reverse,
        Transform,
        Listen,
        Tempo
    } kind = Kind::Event;
    size_t node_id = 0;
    size_t count = 0;
    Rational tempo;
    std::vector<std::shared_ptr<const Shape>> children;
    bool has_loop = false;
    bool has_skip = false;
    size_t line = 0;
    size_t column = 0;
};

using ShapePtr = std::shared_ptr<const Shape>;

[[nodiscard]] auto make_shape(Shape shape) -> ShapePtr;

[[nodiscard]] auto measure_duration(const Shape &shape,
                                    const std::vector<GraphNode> &nodes,
                                    const std::optional<Rational> &tempo)
    -> Rational;

[[nodiscard]] auto ends_in_parallel(const Shape &shape, bool backward = false)
    -> bool;
