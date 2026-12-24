#include "optimize.hpp"

#include "fold.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <functional>
#include <optional>
#include <set>
#include <string>
#include <unordered_map>
#include <variant>
#include <vector>

namespace {

auto for_each_edge(ExpandedGraph &graph, const auto &visit_edge) -> void {
    for (auto &node : graph.nodes) {
        for (auto &succ : node.next) visit_edge(succ);
        if (node.kind == NodeKind::Reverse) {
            visit_edge(node.reverse_body_entry_id);
            visit_edge(node.reverse_body_exit_id);
        }
        if (node.kind == NodeKind::Repeat) {
            visit_edge(node.repeat_body_entry_id);
            visit_edge(node.repeat_body_exit_id);
        }
        if (node.kind == NodeKind::Merge) {
            visit_edge(node.merge_then_exit_id);
            visit_edge(node.merge_else_exit_id);
        }
    }
    for (auto &machine : graph.entries)
        for (auto &id : machine) visit_edge(id);
}

auto has_reverse(const ExpandedGraph &graph) -> bool {
    return std::ranges::any_of(graph.nodes, [](const auto &node) -> bool {
        return node.kind == NodeKind::Reverse;
    });
}

auto is_transparent(const ExpandedGraph &graph, const GraphNode &node,
                    bool keep_merges) -> bool {
    if (node.next.size() != 1) return false;
    if (keep_merges && graph.nodes[node.next[0]].kind == NodeKind::Merge)
        return false;
    if (node.kind == NodeKind::Merge) return !keep_merges;
    if (node.kind == NodeKind::Passthrough) return true;
    if (node.kind == NodeKind::Fork) return true;
    if (node.kind == NodeKind::Join && node.join_arity == 1) return true;
    if (node.kind == NodeKind::TransformPush && node.transforms.empty() &&
        !node.listen_channel && !node.tempo && !node.is_scope)
        return true;
    return false;
}

auto bypass_transparent_nodes(ExpandedGraph &graph) -> bool {
    const auto keep_merges = has_reverse(graph);
    std::vector<size_t> final_target(graph.nodes.size());
    for (size_t id = 0; id < graph.nodes.size(); ++id) final_target[id] = id;

    for (size_t id = 0; id < graph.nodes.size(); ++id) {
        if (!is_transparent(graph, graph.nodes[id], keep_merges)) continue;
        std::vector<size_t> visited;
        size_t cur = id;
        while (is_transparent(graph, graph.nodes[cur], keep_merges)) {
            if (std::ranges::find(visited, cur) != visited.end()) break;
            visited.push_back(cur);
            cur = graph.nodes[cur].next[0];
        }
        for (auto v : visited) final_target[v] = cur;
    }

    bool changed = false;
    for_each_edge(graph, [&](size_t &edge) -> void {
        if (final_target[edge] != edge) {
            edge = final_target[edge];
            changed = true;
        }
    });
    return changed;
}

auto merge_empty_transform_frames(ExpandedGraph &graph) -> bool {
    const auto keep_merges = has_reverse(graph);
    bool changed = false;
    for_each_edge(graph, [&](size_t &edge) -> void {
        while (graph.nodes[edge].kind == NodeKind::TransformPush &&
               graph.nodes[edge].next.size() == 1) {
            const auto pop_id = graph.nodes[edge].next[0];
            if (graph.nodes[pop_id].kind != NodeKind::TransformPop) break;
            if (graph.nodes[pop_id].next.size() != 1) break;
            if (keep_merges &&
                graph.nodes[graph.nodes[pop_id].next[0]].kind ==
                    NodeKind::Merge)
                break;
            edge = graph.nodes[pop_id].next[0];
            changed = true;
        }
    });
    return changed;
}

struct TransformScope {
    std::vector<size_t> states;
    std::vector<size_t> pops;
    bool has_cycle = false;
};

struct TransformNames {
    std::set<std::string> written;
    std::set<std::string> read;
};

auto names_of(const GraphNode &push) -> TransformNames {
    TransformNames names;
    for (const auto &entry : push.transforms) {
        names.written.insert(entry.param_name);
        collect_idents(*entry.expr, names.read);
    }
    return names;
}

auto depends_on_order(const GraphNode &inner, const TransformNames &outer)
    -> bool {
    if (inner.listen_channel) return true;
    const auto names = names_of(inner);
    const auto intersects = [](const std::set<std::string> &a,
                               const std::set<std::string> &b) -> bool {
        return std::ranges::any_of(
            a, [&](const auto &name) -> bool { return b.contains(name); });
    };
    return intersects(names.written, outer.written) ||
           intersects(names.written, outer.read) ||
           intersects(names.read, outer.written);
}

auto reached_from_outside(const ExpandedGraph &graph, size_t push_id,
                          const std::vector<size_t> &states) -> bool {
    std::vector<bool> reached(graph.nodes.size(), false);
    std::vector<size_t> pending;
    const auto add = [&](size_t id) -> void {
        if (id == push_id || reached[id]) return;
        reached[id] = true;
        pending.push_back(id);
    };
    for (const auto &machine : graph.entries)
        for (auto id : machine) add(id);
    while (!pending.empty()) {
        const auto &node = graph.nodes[pending.back()];
        pending.pop_back();
        for (auto succ : node.next) add(succ);
        if (node.kind == NodeKind::Reverse) add(node.reverse_body_entry_id);
        if (node.kind == NodeKind::Repeat) add(node.repeat_body_entry_id);
    }
    return std::ranges::any_of(states,
                               [&](size_t id) -> bool { return reached[id]; });
}

auto find_scope(const ExpandedGraph &graph, size_t push_id,
                const TransformNames &names)
    -> std::optional<TransformScope> {
    std::optional<size_t> own_pop_id;
    if (const auto it = graph.transform_pop_of_push.find(push_id);
        it != graph.transform_pop_of_push.end())
        own_pop_id = it->second;

    TransformScope scope;
    enum class Color : uint8_t { White, Grey, Black };
    std::vector<Color> color(graph.nodes.size(), Color::White);
    color[push_id] = Color::Grey;
    bool aborted = false;

    std::function<void(size_t)> visit = [&](size_t id) -> void {
        if (aborted) return;
        const auto &node = graph.nodes[id];
        if (node.kind == NodeKind::TransformPop) {
            if (own_pop_id && id == *own_pop_id) {
                scope.pops.push_back(id);
                return;
            }
        } else if (node.kind == NodeKind::TransformPush) {
            if (depends_on_order(node, names)) {
                aborted = true;
                return;
            }
        } else if (node.kind == NodeKind::State) {
            scope.states.push_back(id);
        }
        auto visit_succ = [&](size_t succ) -> void {
            if (aborted) return;
            if (color[succ] == Color::Grey) {
                scope.has_cycle = true;
                return;
            }
            if (color[succ] == Color::Black) return;
            color[succ] = Color::Grey;
            visit(succ);
            color[succ] = Color::Black;
        };
        if (node.kind == NodeKind::Reverse)
            visit_succ(node.reverse_body_entry_id);
        if (node.kind == NodeKind::Repeat)
            visit_succ(node.repeat_body_entry_id);
        for (auto succ : node.next) visit_succ(succ);
    };

    for (auto succ : graph.nodes[push_id].next) {
        if (color[succ] == Color::Grey) {
            scope.has_cycle = true;
            continue;
        }
        if (color[succ] == Color::Black) continue;
        color[succ] = Color::Grey;
        visit(succ);
        color[succ] = Color::Black;
    }
    color[push_id] = Color::Black;

    if (aborted) return std::nullopt;
    return scope;
}

auto fold_entry(const TransformEntry &entry, const GraphNode &state,
                const ParamMap &params) -> FoldResult {
    if (state.is_rest && reads_missing_param(*entry.expr, params))
        return FoldValue{SkipExpr{}};
    return fold_expr_with_params(*entry.expr, params);
}

auto apply_result(const std::string &name, const FoldValue &result,
                  ParamMap &params) -> void {
    if (std::holds_alternative<ExprValue>(result))
        params[name] = std::get<ExprValue>(result);
    else if (std::holds_alternative<NullExpr>(result))
        params.erase(name);
}

auto can_fold_every_entry(const ExpandedGraph &graph, const GraphNode &push,
                          const TransformScope &scope) -> bool {
    if (scope.has_cycle) return false;
    return std::ranges::all_of(scope.states, [&](size_t state_id) -> bool {
        const auto &state = graph.nodes[state_id];
        auto params = state.params;
        return std::ranges::all_of(
            push.transforms, [&](const auto &entry) -> bool {
                const auto result = fold_entry(entry, state, params);
                if (result) apply_result(entry.param_name, *result, params);
                return result.has_value();
            });
    });
}

auto fold_transforms_into_state(ExpandedGraph &graph) -> bool {
    bool changed = false;
    for (size_t push_id = 0; push_id < graph.nodes.size(); ++push_id) {
        auto &push_node = graph.nodes[push_id];
        if (push_node.kind != NodeKind::TransformPush) continue;
        if (push_node.transforms.empty()) continue;

        const auto names = names_of(push_node);
        const auto scope = find_scope(graph, push_id, names);
        if (!scope) continue;
        if ((scope->has_cycle ||
             !graph.transform_pop_of_push.contains(push_id)) &&
            reached_from_outside(graph, push_id, scope->states))
            continue;
        const auto reads_own_writes = std::ranges::any_of(
            names.read, [&](const auto &name) -> bool {
                return names.written.contains(name) &&
                       names.written.size() > 1;
            });
        if (reads_own_writes &&
            !can_fold_every_entry(graph, push_node, *scope))
            continue;

        std::vector<TransformEntry> remaining;
        for (const auto &entry : push_node.transforms) {
            if (const auto result = fold_constant_expr(*entry.expr)) {
                for (auto state_id : scope->states)
                    apply_result(entry.param_name, *result,
                                 graph.nodes[state_id].params);
                changed = true;
                continue;
            }

            if (scope->has_cycle) {
                remaining.push_back(entry);
                continue;
            }

            std::vector<std::pair<size_t, FoldValue>> per_state_values;
            per_state_values.reserve(scope->states.size());
            auto foldable_per_state = true;
            for (auto state_id : scope->states) {
                const auto &state = graph.nodes[state_id];
                const auto result = fold_entry(entry, state, state.params);
                if (!result) {
                    foldable_per_state = false;
                    break;
                }
                per_state_values.emplace_back(state_id, *result);
            }
            if (!foldable_per_state) {
                remaining.push_back(entry);
                continue;
            }
            for (const auto &[state_id, result] : per_state_values)
                apply_result(entry.param_name, result,
                             graph.nodes[state_id].params);
            changed = true;
        }

        push_node.transforms = std::move(remaining);
        if (push_node.transforms.empty())
            for (auto pop_id : scope->pops)
                graph.nodes[pop_id].kind = NodeKind::Passthrough;
    }
    return changed;
}

struct NodeSignature {
    NodeKind kind;
    std::map<std::string, ExprValue> params;
    bool is_rest;
    size_t join_arity;
    std::vector<std::pair<std::string, ExprValue>> transforms;

    auto operator==(const NodeSignature &) const -> bool = default;
};

auto make_signature(const GraphNode &node) -> NodeSignature {
    NodeSignature sig{
        .kind = node.kind,
        .params = node.params,
        .is_rest = node.is_rest,
        .join_arity = node.join_arity,
        .transforms = {},
    };
    for (const auto &t : node.transforms) {
        if (t.expr != nullptr && t.expr->kind == Expr::Kind::Number)
            sig.transforms.emplace_back(t.param_name, t.expr->number_rational);
        else if (t.expr != nullptr && t.expr->kind == Expr::Kind::String)
            sig.transforms.emplace_back(t.param_name, t.expr->string_value);
        else
            sig.transforms.emplace_back(t.param_name, std::nan(""));
    }
    return sig;
}

auto is_unique(const GraphNode &node) -> bool {
    return node.kind != NodeKind::State && node.kind != NodeKind::Fork &&
           node.kind != NodeKind::Passthrough;
}

auto structural_cse(ExpandedGraph &graph) -> bool {
    const auto n = graph.nodes.size();
    if (n == 0) return false;
    if (has_reverse(graph)) return false;

    std::vector<size_t> part(n, 0);
    {
        std::unordered_map<size_t, size_t> sig_to_part;
        std::vector<NodeSignature> sigs;
        sigs.reserve(n);
        for (const auto &node : graph.nodes)
            sigs.push_back(make_signature(node));
        for (size_t id = 0; id < n; ++id) {
            auto placed = false;
            for (const auto &[existing_id, existing_part] : sig_to_part) {
                if (is_unique(graph.nodes[id])) break;
                if (sigs[existing_id] == sigs[id]) {
                    part[id] = existing_part;
                    placed = true;
                    break;
                }
            }
            if (!placed) {
                const auto new_part = sig_to_part.size();
                sig_to_part[id] = new_part;
                part[id] = new_part;
            }
        }
    }

    for (size_t round = 0; round < n + 1; ++round) {
        std::vector<std::vector<size_t>> refined_key(n);
        for (size_t id = 0; id < n; ++id) {
            refined_key[id].push_back(part[id]);
            for (auto succ : graph.nodes[id].next)
                refined_key[id].push_back(part[succ]);
        }
        std::unordered_map<std::string, size_t> key_to_part;
        std::vector<size_t> new_part(n);
        auto changed = false;
        for (size_t id = 0; id < n; ++id) {
            std::string key;
            for (auto v : refined_key[id]) key += std::to_string(v) + ",";
            auto [it, inserted] =
                key_to_part.try_emplace(key, key_to_part.size());
            new_part[id] = it->second;
            if (new_part[id] != part[id]) changed = true;
        }
        part = std::move(new_part);
        if (!changed) break;
    }

    for (size_t id = 0; id < n; ++id)
        if (is_unique(graph.nodes[id])) part[id] = n + id;

    std::unordered_map<size_t, size_t> representative;
    for (size_t id = 0; id < n; ++id) representative.try_emplace(part[id], id);

    auto merged = false;
    std::vector<size_t> remap(n);
    for (size_t id = 0; id < n; ++id) {
        remap[id] = representative[part[id]];
        if (remap[id] != id) merged = true;
    }
    if (!merged) return false;

    for_each_edge(graph, [&](size_t &edge) -> void { edge = remap[edge]; });

    std::unordered_map<size_t, size_t> new_pop_of_push;
    for (const auto &[push_id, pop_id] : graph.transform_pop_of_push)
        new_pop_of_push[remap[push_id]] = remap[pop_id];
    graph.transform_pop_of_push = std::move(new_pop_of_push);

    return true;
}

auto renumber_topological(ExpandedGraph &graph) -> void {
    std::vector<size_t> order;
    std::vector<bool> visited(graph.nodes.size(), false);
    std::vector<size_t> queue;
    for (const auto &machine : graph.entries)
        for (auto id : machine)
            if (!visited[id]) {
                visited[id] = true;
                queue.push_back(id);
            }
    for (size_t head = 0; head < queue.size(); ++head) {
        const auto id = queue[head];
        order.push_back(id);
        for (auto succ : graph.nodes[id].next)
            if (!visited[succ]) {
                visited[succ] = true;
                queue.push_back(succ);
            }
        if (graph.nodes[id].kind == NodeKind::Reverse &&
            !visited[graph.nodes[id].reverse_body_entry_id]) {
            visited[graph.nodes[id].reverse_body_entry_id] = true;
            queue.push_back(graph.nodes[id].reverse_body_entry_id);
        }
        if (graph.nodes[id].kind == NodeKind::Repeat &&
            !visited[graph.nodes[id].repeat_body_entry_id]) {
            visited[graph.nodes[id].repeat_body_entry_id] = true;
            queue.push_back(graph.nodes[id].repeat_body_entry_id);
        }
    }
    for (size_t id = 0; id < graph.nodes.size(); ++id)
        if (!visited[id]) order.push_back(id);

    std::unordered_map<size_t, size_t> new_id;
    for (size_t i = 0; i < order.size(); ++i) new_id[order[i]] = i;

    std::vector<GraphNode> reordered(graph.nodes.size());
    for (size_t i = 0; i < order.size(); ++i) {
        reordered[i] = std::move(graph.nodes[order[i]]);
        reordered[i].id = i;
    }
    for (auto &node : reordered) {
        for (auto &succ : node.next) succ = new_id[succ];
        if (node.kind == NodeKind::Reverse) {
            node.reverse_body_entry_id = new_id[node.reverse_body_entry_id];
            node.reverse_body_exit_id = new_id[node.reverse_body_exit_id];
        }
        if (node.kind == NodeKind::Repeat) {
            node.repeat_body_entry_id = new_id[node.repeat_body_entry_id];
            node.repeat_body_exit_id = new_id[node.repeat_body_exit_id];
        }
        if (node.kind == NodeKind::Merge) {
            node.merge_then_exit_id = new_id[node.merge_then_exit_id];
            node.merge_else_exit_id = new_id[node.merge_else_exit_id];
        }
    }
    for (auto &machine : graph.entries)
        for (auto &id : machine) id = new_id[id];

    std::unordered_map<size_t, size_t> new_pop_of_push;
    for (const auto &[push_id, pop_id] : graph.transform_pop_of_push)
        new_pop_of_push[new_id[push_id]] = new_id[pop_id];
    graph.transform_pop_of_push = std::move(new_pop_of_push);

    graph.nodes = std::move(reordered);
}

} // namespace

auto optimize_graph(ExpandedGraph &graph) -> void {
    prune_unreachable(graph);

    constexpr size_t kMaxRounds = 32;
    for (size_t round = 0; round < kMaxRounds; ++round) {
        auto changed = false;
        changed |= bypass_transparent_nodes(graph);
        changed |= merge_empty_transform_frames(graph);
        changed |= fold_transforms_into_state(graph);
        if (changed) prune_unreachable(graph);
        const auto cse_changed = structural_cse(graph);
        if (cse_changed) prune_unreachable(graph);
        if (!changed && !cse_changed) break;
    }

    renumber_topological(graph);
}
