#include "duration.hpp"

#include "ast/ast.hpp"
#include "fold.hpp"
#include "resolver.hpp"

#include <algorithm>
#include <ranges>
#include <set>
#include <span>
#include <stdexcept>
#include <string>
#include <utility>

namespace {

[[noreturn]] void fail(const Shape &shape, const std::string &reason) {
    throw ResolveException("duration is not known in advance: " + reason,
                           shape.line, shape.column);
}

class Measurer {
    std::span<const GraphNode> nodes;
    std::vector<const Shape *> frames;

    [[nodiscard]] auto measure_event(const Shape &shape) const -> Rational {
        const auto &node = nodes[shape.node_id];
        auto params = node.params;
        std::set<std::string> unknown;
        bool listened = false;

        const auto is_unknown = [&](const Expr &expr) -> bool {
            std::set<std::string> idents;
            collect_idents(expr, idents);
            if (listened && !idents.empty()) return true;
            return std::ranges::any_of(idents, [&](const auto &name) -> bool {
                return unknown.contains(name);
            });
        };

        for (const auto *frame : std::views::reverse(frames)) {
            if (frame->kind == Shape::Kind::Listen) {
                listened = true;
                unknown.insert("dur");
                continue;
            }
            for (const auto &entry : nodes[frame->node_id].transforms) {
                if (is_unknown(*entry.expr)) {
                    unknown.insert(entry.param_name);
                    continue;
                }
                if (node.is_rest && reads_missing_param(*entry.expr, params))
                    continue;
                const auto result = fold_expr_with_params(*entry.expr, params);
                if (!result) {
                    unknown.insert(entry.param_name);
                    continue;
                }
                if (std::holds_alternative<SkipExpr>(*result)) continue;
                unknown.erase(entry.param_name);
                if (std::holds_alternative<NullExpr>(*result))
                    params.erase(entry.param_name);
                else
                    params[entry.param_name] = std::get<ExprValue>(*result);
            }
        }

        if (unknown.contains("dur"))
            fail(shape, "the 'dur' of this event depends on chance, on "
                        "'listen' or on a parameter it does not have");
        const auto it = params.find("dur");
        return it == params.end() ? Rational(0) : to_rational(it->second);
    }

    [[nodiscard]] auto measure_parallel(const Shape &shape,
                                        const std::optional<Rational> &tempo,
                                        bool backward, size_t &skip)
        -> Rational {
        Rational longest;
        auto skip_after = skip;
        for (const auto &child : shape.children) {
            auto child_skip = skip;
            const auto duration = visit(*child, tempo, backward, child_skip);
            if (duration < longest) continue;
            longest = duration;
            skip_after = child_skip;
        }
        skip = skip_after;
        return longest;
    }

    [[nodiscard]] auto measure_repeat(const Shape &shape,
                                      const std::optional<Rational> &tempo,
                                      bool backward, size_t &skip)
        -> Rational {
        Rational total;
        for (size_t i = 0; i < shape.count; ++i) {
            const auto skip_before = skip;
            const auto once =
                visit(*shape.children[0], tempo, backward, skip);
            total = total + once;
            if (skip != skip_before) continue;
            return total +
                   (Rational(static_cast<int64_t>(shape.count - i - 1)) * once);
        }
        return total;
    }

  public:
    explicit Measurer(const std::vector<GraphNode> &graph_nodes)
        : nodes(graph_nodes) {}

    auto visit(const Shape &shape, const std::optional<Rational> &tempo,
               bool backward, size_t &skip) -> Rational {
        switch (shape.kind) {
        case Shape::Kind::Event:
            if (skip > 0) {
                --skip;
                return Rational(0);
            }
            return measure_event(shape);
        case Shape::Kind::Instant:
            return Rational(0);
        case Shape::Kind::Loop:
            fail(shape, "this reference loops back to the composition around "
                        "it");
        case Shape::Kind::Sequence: {
            Rational total;
            const auto count = shape.children.size();
            for (size_t i = 0; i < count; ++i)
                total = total +
                        visit(*shape.children[backward ? count - 1 - i : i],
                              tempo, backward, skip);
            return total;
        }
        case Shape::Kind::Parallel:
            return measure_parallel(shape, tempo, backward, skip);
        case Shape::Kind::If: {
            auto else_skip = skip;
            const auto a = visit(*shape.children[0], tempo, backward, skip);
            const auto b =
                visit(*shape.children[1], tempo, backward, else_skip);
            if (!(a == b) || skip != else_skip)
                fail(shape, "the branches of this 'if' have different "
                            "durations");
            return a;
        }
        case Shape::Kind::Repeat:
            return measure_repeat(shape, tempo, backward, skip);
        case Shape::Kind::Skip:
            skip += shape.count;
            return visit(*shape.children[0], tempo, backward, skip);
        case Shape::Kind::Reverse:
            return visit(*shape.children[0], tempo, !backward, skip);
        case Shape::Kind::Transform:
        case Shape::Kind::Listen: {
            frames.push_back(&shape);
            const auto duration =
                visit(*shape.children[0], tempo, backward, skip);
            frames.pop_back();
            return duration;
        }
        case Shape::Kind::Tempo: {
            const auto duration =
                visit(*shape.children[0], shape.tempo, backward, skip);
            if (!tempo)
                fail(shape, "this 'tempo' can only be compared with the rest "
                            "of the score if the score sets its own, e.g. "
                            "'tempo 120;'");
            return duration * *tempo / shape.tempo;
        }
        }
        std::unreachable();
    }
};

} // namespace

auto make_shape(Shape shape) -> ShapePtr {
    shape.has_loop = shape.kind == Shape::Kind::Loop;
    shape.has_skip = shape.kind == Shape::Kind::Skip;
    for (const auto &child : shape.children) {
        shape.has_loop = shape.has_loop || child->has_loop;
        shape.has_skip = shape.has_skip || child->has_skip;
    }
    return std::make_shared<const Shape>(std::move(shape));
}

auto measure_duration(const Shape &shape, const std::vector<GraphNode> &nodes,
                      const std::optional<Rational> &tempo) -> Rational {
    try {
        size_t skip = 0;
        return Measurer(nodes).visit(shape, tempo, false, skip);
    } catch (const std::overflow_error &) {
        fail(shape, "the fractions involved are too large");
    }
}

auto ends_in_parallel(const Shape &shape, bool backward) -> bool {
    switch (shape.kind) {
    case Shape::Kind::Event:
    case Shape::Kind::Instant:
    case Shape::Kind::Loop:
        return false;
    case Shape::Kind::Parallel:
        return true;
    case Shape::Kind::Sequence: {
        const auto count = shape.children.size();
        for (size_t i = 0; i < count; ++i) {
            const auto &child = *shape.children[backward ? i : count - 1 - i];
            if (child.kind != Shape::Kind::Instant)
                return ends_in_parallel(child, backward);
        }
        return false;
    }
    case Shape::Kind::Reverse:
        return ends_in_parallel(*shape.children[0], !backward);
    default:
        return std::ranges::any_of(
            shape.children, [&](const auto &child) -> bool {
                return ends_in_parallel(*child, backward);
            });
    }
}
