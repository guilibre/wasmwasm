#include "resolver.hpp"

#include "ast/ast.hpp"
#include "ast/binop_eval.hpp"
#include "duration.hpp"
#include "fold.hpp"
#include "optimize.hpp"
#include "substitute.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <map>
#include <memory>
#include <numeric>
#include <optional>
#include <set>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>

namespace {

constexpr size_t kMaxNodes = 100000;

using MemberSet = std::shared_ptr<std::unordered_set<size_t>>;
using NameSet = std::unordered_set<std::string>;

auto make_members(std::initializer_list<size_t> ids = {}) -> MemberSet {
    return std::make_shared<std::unordered_set<size_t>>(ids);
}

auto merge_members(const MemberSet &into, const MemberSet &from) -> void {
    if (into == from) return;
    into->insert(from->begin(), from->end());
}

struct Piece {
    size_t entry_id = 0;
    size_t exit_id = 0;
    MemberSet members = nullptr;
    ShapePtr shape = nullptr;
    bool exit_unreachable = false;
    NameSet const_names;
};

struct Frame {
    std::string name;
    std::string key;
    std::optional<size_t> parent;
    std::optional<size_t> passthrough_id;
};

struct ExpansionContext {
    SymbolTable symbols;
    SymbolTable shadow;
    std::unordered_map<std::string, size_t> scale_index;
    std::vector<GraphNode> nodes;
    std::unordered_map<size_t, size_t> transform_pop_of_push;
    std::vector<std::unique_ptr<Expr>> owned_exprs;
    std::vector<std::unique_ptr<CompExpr>> owned_comps;
    size_t next_legato_id = 0;
    std::vector<Diagnostic> warnings;

    std::vector<Frame> frames;
    std::optional<size_t> current_frame;
    std::vector<std::vector<std::string>> open_const_names;
    std::vector<std::optional<Rational>> tempos;

    auto alloc(NodeKind kind) -> size_t {
        if (nodes.size() >= kMaxNodes)
            throw ResolveException("graph exceeded maximum node count", 0, 0);
        const auto id = nodes.size();
        GraphNode node;
        node.id = id;
        node.kind = kind;
        nodes.push_back(std::move(node));
        return id;
    }

    void reset_scopes(const std::optional<Rational> &tempo) {
        frames.clear();
        current_frame.reset();
        open_const_names.clear();
        tempos.assign(1, tempo);
    }
};

auto edit_distance(const std::string &a, const std::string &b) -> size_t {
    std::vector<size_t> row(b.size() + 1);
    std::ranges::iota(row, size_t{0});
    for (size_t i = 1; i <= a.size(); ++i) {
        auto diagonal = row[0];
        row[0] = i;
        for (size_t j = 1; j <= b.size(); ++j) {
            const auto above = row[j];
            const auto replace = diagonal + (a[i - 1] == b[j - 1] ? 0 : 1);
            row[j] = std::min({above + 1, row[j - 1] + 1, replace});
            diagonal = above;
        }
    }
    return row[b.size()];
}

auto suggest(const std::string &name, const std::set<std::string> &candidates)
    -> std::string {
    constexpr size_t kMinLength = 3;
    if (name.size() < kMinLength) return "";
    auto best_distance = std::max<size_t>(1, name.size() / 3) + 1;
    std::string best;
    for (const auto &candidate : candidates) {
        if (candidate.size() < kMinLength) continue;
        const auto distance = edit_distance(name, candidate);
        if (distance == 0 || distance >= best_distance) continue;
        best_distance = distance;
        best = candidate;
    }
    return best.empty() ? "" : ", did you mean '" + best + "'?";
}

auto undefined_variable(const std::string &name, const SymbolTable &symbols)
    -> std::string {
    std::set<std::string> names;
    for (const auto &[symbol, decl] : symbols) names.insert(symbol);
    return "undefined variable '" + name + "'" + suggest(name, names);
}

auto undefined_scale(const std::string &name,
                     const std::unordered_map<std::string, size_t> &scales)
    -> std::string {
    std::set<std::string> names;
    for (const auto &[scale, index] : scales) names.insert(scale);
    return "undefined scale '" + name + "'" + suggest(name, names);
}

auto signature_of(const VarDecl &decl) -> std::string {
    std::string out = decl.name;
    if (decl.params.empty()) return out;
    for (size_t i = 0; i < decl.params.size(); ++i)
        out += (i == 0 ? "(" : "; ") + decl.params[i];
    return out + ")";
}

auto arity_problem(const VarDecl &decl, size_t arg_count) -> std::string {
    if (decl.params.size() == arg_count) return "";
    if (decl.params.empty())
        return "'" + decl.name +
               "' takes no arguments; leave a space before '(' to play them "
               "in sequence";
    return "'" + decl.name + "' takes " + std::to_string(decl.params.size()) +
           (decl.params.size() == 1 ? " argument" : " arguments") + ": " +
           signature_of(decl);
}

auto check_const_collision(ExpansionContext &ctx, const std::string &name,
                           size_t line, size_t column) -> void {
    for (const auto &frame : ctx.open_const_names)
        for (const auto &existing : frame)
            if (existing == name)
                throw ResolveException(
                    "'" + name +
                        "' is already declared const in an enclosing scope",
                    line, column);
}

auto fold_block_params(const std::vector<Param> &params, ExpansionContext &ctx)
    -> std::map<std::string, ExprValue> {
    std::map<std::string, ExprValue> result;
    for (const auto &param : params) {
        if (param.is_const)
            check_const_collision(ctx, param.name, param.value->line,
                                  param.value->column);
        if (param.name == "scale") {
            if (param.value->kind == Expr::Kind::Number) {
                result[param.name] = param.value->number;
            } else if (param.value->kind != Expr::Kind::Ident) {
                throw ResolveException("'scale' field requires a scale name",
                                       param.value->line, param.value->column);
            } else {
                const auto it = ctx.scale_index.find(param.value->ident_name);
                if (it == ctx.scale_index.end())
                    throw ResolveException(
                        undefined_scale(param.value->ident_name,
                                        ctx.scale_index),
                        param.value->line, param.value->column);
                result[param.name] = static_cast<double>(it->second);
            }
            continue;
        }
        result[param.name] = fold_expr_value(*param.value);
    }
    return result;
}

auto expand_comp_expr(const CompExpr &comp, ExpansionContext &ctx) -> Piece;
auto expand_term(const Term &term, ExpansionContext &ctx) -> Piece;

auto shape_at(Shape::Kind kind, size_t line, size_t column,
              std::vector<ShapePtr> children = {}) -> Shape {
    Shape shape;
    shape.kind = kind;
    shape.children = std::move(children);
    shape.line = line;
    shape.column = column;
    return shape;
}

auto expand_block(const Block &block, NodeKind kind, size_t line, size_t column,
                  ExpansionContext &ctx) -> Piece {
    auto params = fold_block_params(block.params, ctx);
    const auto id = ctx.alloc(kind);
    ctx.nodes[id].params = std::move(params);
    ctx.nodes[id].is_rest = block.is_rest;

    auto shape = shape_at(kind == NodeKind::State ? Shape::Kind::Event
                                                  : Shape::Kind::Instant,
                          line, column);
    shape.node_id = id;
    Piece piece{
        .entry_id = id,
        .exit_id = id,
        .members = make_members({id}),
        .shape = make_shape(std::move(shape)),
        .const_names = {},
    };
    for (const auto &param : block.params)
        if (param.is_const) piece.const_names.insert(param.name);
    return piece;
}

auto wrap_in_push(ExpansionContext &ctx, size_t push_id, Piece inner,
                  ShapePtr shape) -> Piece {
    ctx.nodes[push_id].next.push_back(inner.entry_id);
    Piece piece{
        .entry_id = push_id,
        .exit_id = inner.exit_id,
        .members = make_members({push_id}),
        .shape = std::move(shape),
        .exit_unreachable = inner.exit_unreachable,
        .const_names = std::move(inner.const_names),
    };
    merge_members(piece.members, inner.members);
    if (inner.exit_unreachable) return piece;

    const auto pop_id = ctx.alloc(NodeKind::TransformPop);
    ctx.nodes[inner.exit_id].next.push_back(pop_id);
    ctx.transform_pop_of_push[push_id] = pop_id;
    piece.exit_id = pop_id;
    piece.members->insert(pop_id);
    return piece;
}

auto expand_body(const std::string &name, std::string key, const CompExpr &comp,
                 size_t line, size_t column, ExpansionContext &ctx) -> Piece {
    const auto caller = ctx.current_frame;
    const auto index = ctx.frames.size();
    ctx.frames.push_back(Frame{.name = name,
                               .key = std::move(key),
                               .parent = caller,
                               .passthrough_id = std::nullopt});
    ctx.current_frame = index;
    auto body = expand_comp_expr(comp, ctx);
    const auto passthrough_id = ctx.frames[index].passthrough_id;
    ctx.frames.pop_back();
    ctx.current_frame = caller;

    if (!passthrough_id) return body;
    if (body.entry_id == *passthrough_id)
        throw ResolveException("'" + name +
                                   "' starts by referring to itself, so it "
                                   "never plays anything",
                               line, column);

    ctx.nodes[*passthrough_id].next.push_back(body.entry_id);
    body.entry_id = *passthrough_id;
    body.members->insert(*passthrough_id);
    if (body.exit_unreachable) return body;

    const auto push_id = ctx.alloc(NodeKind::TransformPush);
    ctx.nodes[push_id].is_scope = true;
    auto shape = body.shape;
    return wrap_in_push(ctx, push_id, std::move(body), std::move(shape));
}

auto find_loop(const std::string &name, const std::string &key, size_t line,
               size_t column, ExpansionContext &ctx) -> std::optional<Piece> {
    for (auto index = ctx.current_frame; index;
         index = ctx.frames[*index].parent) {
        auto &frame = ctx.frames[*index];
        if (frame.name != name) continue;
        if (frame.key != key)
            throw ResolveException(
                "'" + name +
                    "' can only call itself with the arguments it received",
                line, column);
        if (!frame.passthrough_id)
            frame.passthrough_id = ctx.alloc(NodeKind::Passthrough);
        const auto id = *frame.passthrough_id;
        return Piece{
            .entry_id = id,
            .exit_id = id,
            .members = make_members({id}),
            .shape = make_shape(shape_at(Shape::Kind::Loop, line, column)),
            .exit_unreachable = true,
            .const_names = {},
        };
    }
    return std::nullopt;
}

auto find_symbol(const std::string &name, size_t line, size_t column,
                 const ExpansionContext &ctx) -> const VarDecl & {
    const auto it = ctx.symbols.find(name);
    if (it == ctx.symbols.end())
        throw ResolveException(undefined_variable(name, ctx.symbols), line,
                               column);
    if (it->second->kind == VarDecl::Kind::ScaleDef)
        throw ResolveException("'" + name + "' is a scale and cannot be played",
                               line, column);
    return *it->second;
}

auto expand_var_ref(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto &name = term.var_name;
    const auto &decl = find_symbol(name, term.line, term.column, ctx);
    if (const auto problem = arity_problem(decl, 0); !problem.empty())
        throw ResolveException(problem, term.line, term.column);
    if (auto loop = find_loop(name, name, term.line, term.column, ctx))
        return std::move(*loop);
    if (decl.kind == VarDecl::Kind::BlockDef)
        return expand_block(decl.block, NodeKind::State, term.line, term.column,
                            ctx);
    return expand_body(name, name, decl.comp, term.line, term.column, ctx);
}

auto bind_argument(const VarDecl &decl, size_t index, const Argument &arg,
                   ExpansionContext &ctx) -> Binding {
    const auto &param = decl.params[index];
    const auto usage = find_param_usage(decl, param, ctx.symbols);
    const auto described = "parameter '" + param + "' of '" + decl.name + "'";
    if (usage.as_value && usage.as_composition)
        throw ResolveException(
            described + " is used both as a value and as a composition",
            decl.line, decl.column);

    Binding binding;
    const auto wants_value =
        usage.as_value || (!usage.as_composition && !arg.comp);
    if (!wants_value) {
        if (!arg.comp)
            throw ResolveException(described + " takes a composition", arg.line,
                                   arg.column);
        Term term;
        term.kind = Term::Kind::Arg;
        term.lhs_expr = std::make_unique<CompExpr>(clone_comp(*arg.comp, {}));
        term.caller_frame = ctx.current_frame;
        term.line = arg.line;
        term.column = arg.column;
        binding.comp = std::make_unique<CompExpr>();
        binding.comp->terms.push_back(std::move(term));
        return binding;
    }

    if (!arg.value)
        throw ResolveException(described + " takes a value, not a composition",
                               arg.line, arg.column);
    if (arg.value->kind == Expr::Kind::Ident) {
        const auto scale = ctx.scale_index.find(arg.value->ident_name);
        if (scale == ctx.scale_index.end())
            throw ResolveException(described +
                                       " takes a constant value, but '" +
                                       arg.value->ident_name + "' is not one",
                                   arg.line, arg.column);
        binding.value = make_value_expr(static_cast<double>(scale->second));
    } else {
        binding.value = make_value_expr(fold_expr_value(*arg.value));
    }
    return binding;
}

auto expand_call(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto &name = term.var_name;
    const auto &decl = find_symbol(name, term.line, term.column, ctx);
    if (const auto problem = arity_problem(decl, term.args.size());
        !problem.empty())
        throw ResolveException(problem, term.line, term.column);

    Bindings bindings;
    auto key = name + "(";
    for (size_t i = 0; i < term.args.size(); ++i) {
        auto binding = bind_argument(decl, i, term.args[i], ctx);
        if (binding.comp) {
            const auto *comp = binding.comp.get();
            while (comp->terms.size() == 1 &&
                   comp->terms.front().kind == Term::Kind::Arg)
                comp = comp->terms.front().lhs_expr.get();
            key += comp_to_text(*comp) + ";";
        } else {
            key += expr_to_text(*binding.value) + ";";
        }
        bindings.emplace(decl.params[i], std::move(binding));
    }
    key += ")";

    if (auto loop = find_loop(name, key, term.line, term.column, ctx))
        return std::move(*loop);
    ctx.owned_comps.push_back(
        std::make_unique<CompExpr>(clone_comp(decl.comp, bindings)));
    const auto &body = *ctx.owned_comps.back();
    return expand_body(name, std::move(key), body, term.line, term.column, ctx);
}

auto expand_argument(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto callee = ctx.current_frame;
    ctx.current_frame = term.caller_frame;
    auto piece = expand_comp_expr(*term.lhs_expr, ctx);
    ctx.current_frame = callee;
    return piece;
}

auto guard_against_const(const std::string &param_name, const Expr &new_value,
                         ExpansionContext &ctx) -> const Expr * {
    auto guarded = std::make_unique<Expr>();
    guarded->kind = Expr::Kind::Ternary;
    guarded->ternary_cond = std::make_unique<Expr>();
    guarded->ternary_cond->kind = Expr::Kind::Ident;
    guarded->ternary_cond->ident_name = param_name;
    guarded->ternary_then = std::make_unique<Expr>();
    guarded->ternary_then->kind = Expr::Kind::Skip;
    guarded->ternary_else = clone_expr(new_value);
    ctx.owned_exprs.push_back(std::move(guarded));
    return ctx.owned_exprs.back().get();
}

using AtomicParams = std::map<std::string, ExprValue>;

auto resolve_atomic(const std::string &name, size_t line, size_t column,
                    ExpansionContext &ctx,
                    std::unordered_set<std::string> &visiting) -> AtomicParams;

[[noreturn]] void fail_not_atomic(size_t line, size_t column) {
    throw ResolveException(
        "'@' operator requires atomic (block) variables on both sides", line,
        column);
}

auto resolve_atomic_decl(const VarDecl &decl, size_t line, size_t column,
                         ExpansionContext &ctx,
                         std::unordered_set<std::string> &visiting)
    -> AtomicParams {
    if (decl.kind == VarDecl::Kind::BlockDef)
        return fold_block_params(decl.block.params, ctx);
    if (decl.kind != VarDecl::Kind::CompDef || !decl.params.empty() ||
        decl.comp.terms.size() != 1)
        fail_not_atomic(line, column);

    const auto &term = decl.comp.terms[0];
    if (term.kind == Term::Kind::VarRef)
        return resolve_atomic(term.var_name, line, column, ctx, visiting);
    if (term.kind != Term::Kind::AtomicJoin || term.lhs_expr->terms.size() != 1)
        fail_not_atomic(line, column);

    const auto &lhs = term.lhs_expr->terms[0];
    AtomicParams params;
    if (lhs.kind == Term::Kind::VarRef)
        params =
            resolve_atomic(lhs.var_name, term.line, term.column, ctx, visiting);
    else if (lhs.kind == Term::Kind::BlockLit)
        params = fold_block_params(lhs.block_lit.params, ctx);
    else
        fail_not_atomic(line, column);

    AtomicParams rhs;
    if (term.rhs_is_block) {
        rhs = fold_block_params(term.rhs_block.params, ctx);
    } else {
        std::unordered_set<std::string> visiting_rhs;
        rhs = resolve_atomic(term.rhs_name, term.line, term.column, ctx,
                             visiting_rhs);
    }
    for (auto &[key, value] : rhs) params[key] = value;
    return params;
}

auto resolve_atomic(const std::string &name, size_t line, size_t column,
                    ExpansionContext &ctx,
                    std::unordered_set<std::string> &visiting) -> AtomicParams {
    if (visiting.contains(name)) {
        const auto shadow_it = ctx.shadow.find(name);
        if (shadow_it != ctx.shadow.end())
            return resolve_atomic_decl(*shadow_it->second, line, column, ctx,
                                       visiting);
        throw ResolveException("circular reference in '" + name + "'", line,
                               column);
    }
    const auto &decl = find_symbol(name, line, column, ctx);
    visiting.insert(name);
    auto result = resolve_atomic_decl(decl, line, column, ctx, visiting);
    visiting.erase(name);
    return result;
}

auto expand_atomic_join(const Term &term, ExpansionContext &ctx) -> Piece {
    std::vector<std::string> const_names;
    if (term.rhs_is_block) {
        for (const auto &param : term.rhs_block.params)
            if (param.is_const) {
                check_const_collision(ctx, param.name, param.value->line,
                                      param.value->column);
                const_names.push_back(param.name);
            }
    }
    ctx.open_const_names.push_back(const_names);
    auto lhs = expand_comp_expr(*term.lhs_expr, ctx);
    ctx.open_const_names.pop_back();

    if (!const_names.empty()) {
        std::map<std::string, ExprValue> const_values;
        for (const auto &param : term.rhs_block.params)
            if (param.is_const)
                const_values[param.name] = fold_expr_value(*param.value);
        for (const auto member_id : *lhs.members) {
            auto &node = ctx.nodes[member_id];
            if (node.kind != NodeKind::State &&
                node.kind != NodeKind::SignalEmit)
                continue;
            for (const auto &[key, value] : const_values)
                if (!node.params.contains(key)) node.params[key] = value;
        }
        lhs.const_names.insert(const_names.begin(), const_names.end());
    }

    const auto push_id = ctx.alloc(NodeKind::TransformPush);
    const auto add_transform = [&](const std::string &name,
                                   const Expr &value) -> void {
        const auto *expr = lhs.const_names.contains(name)
                               ? guard_against_const(name, value, ctx)
                               : &value;
        ctx.nodes[push_id].transforms.push_back(
            TransformEntry{.param_name = name, .expr = expr});
    };

    if (term.rhs_is_block) {
        for (const auto &param : term.rhs_block.params) {
            if (param.is_const) continue;
            if (param.name == "scale" &&
                param.value->kind == Expr::Kind::Ident) {
                const auto it = ctx.scale_index.find(param.value->ident_name);
                if (it == ctx.scale_index.end())
                    throw ResolveException(
                        undefined_scale(param.value->ident_name,
                                        ctx.scale_index),
                        param.value->line, param.value->column);
                ctx.owned_exprs.push_back(
                    make_value_expr(static_cast<double>(it->second)));
                ctx.nodes[push_id].transforms.push_back(
                    TransformEntry{.param_name = param.name,
                                   .expr = ctx.owned_exprs.back().get()});
                continue;
            }
            add_transform(param.name, *param.value);
        }
    } else {
        std::unordered_set<std::string> visiting;
        const auto params = resolve_atomic(term.rhs_name, term.line,
                                           term.column, ctx, visiting);
        for (const auto &[name, value] : params) {
            ctx.owned_exprs.push_back(make_value_expr(value));
            add_transform(name, *ctx.owned_exprs.back());
        }
    }

    auto shape =
        shape_at(Shape::Kind::Transform, term.line, term.column, {lhs.shape});
    shape.node_id = push_id;
    return wrap_in_push(ctx, push_id, std::move(lhs),
                        make_shape(std::move(shape)));
}

auto expand_if(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto branch_id = ctx.alloc(NodeKind::Branch);
    ctx.nodes[branch_id].branch_cond = term.pipe_expr.get();
    const auto a = expand_comp_expr(*term.branches[0], ctx);
    const auto b = expand_comp_expr(*term.branches[1], ctx);
    const auto merge_id = ctx.alloc(NodeKind::Merge);

    Piece piece{
        .entry_id = branch_id,
        .exit_id = merge_id,
        .members = make_members({branch_id, merge_id}),
        .shape = make_shape(shape_at(Shape::Kind::If, term.line, term.column,
                                     {a.shape, b.shape})),
        .exit_unreachable = a.exit_unreachable && b.exit_unreachable,
        .const_names = {},
    };
    for (const auto *branch : {&a, &b}) {
        ctx.nodes[branch_id].next.push_back(branch->entry_id);
        if (!branch->exit_unreachable)
            ctx.nodes[branch->exit_id].next.push_back(merge_id);
        merge_members(piece.members, branch->members);
        piece.const_names.insert(branch->const_names.begin(),
                                 branch->const_names.end());
    }
    ctx.nodes[merge_id].branch_cond = term.pipe_expr.get();
    ctx.nodes[merge_id].merge_then_exit_id =
        a.exit_unreachable ? merge_id : a.exit_id;
    ctx.nodes[merge_id].merge_else_exit_id =
        b.exit_unreachable ? merge_id : b.exit_id;
    return piece;
}

auto expand_fork(const Term &term, ExpansionContext &ctx) -> Piece {
    if (term.branches.size() == 1)
        return expand_comp_expr(*term.branches[0], ctx);

    std::vector<Piece> branches;
    branches.reserve(term.branches.size());
    for (const auto &branch : term.branches)
        branches.push_back(expand_comp_expr(*branch, ctx));

    const auto fork_id = ctx.alloc(NodeKind::Fork);
    const auto join_id = ctx.alloc(NodeKind::Join);
    Piece piece{
        .entry_id = fork_id,
        .exit_id = join_id,
        .members = make_members({fork_id, join_id}),
        .const_names = {},
    };
    auto shape = shape_at(Shape::Kind::Parallel, term.line, term.column);
    size_t finite_branches = 0;
    for (const auto &branch : branches) {
        ctx.nodes[fork_id].next.push_back(branch.entry_id);
        if (!branch.exit_unreachable) {
            ctx.nodes[branch.exit_id].next.push_back(join_id);
            ++finite_branches;
        }
        merge_members(piece.members, branch.members);
        shape.children.push_back(branch.shape);
        piece.const_names.insert(branch.const_names.begin(),
                                 branch.const_names.end());
    }
    ctx.nodes[join_id].join_arity = finite_branches;
    piece.exit_unreachable = finite_branches == 0;
    piece.shape = make_shape(std::move(shape));
    return piece;
}

auto fold_positive(const Expr &expr, const std::string &what) -> Rational {
    const auto value = fold_expr_value(expr);
    if (std::holds_alternative<std::string>(value) || !(to_double(value) > 0))
        throw ResolveException(what + " must be a number greater than 0",
                               expr.line, expr.column);
    try {
        return to_rational(value);
    } catch (const std::overflow_error &) {
        throw ResolveException(what + " is too large", expr.line, expr.column);
    }
}

auto expand_fit(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto target = fold_positive(*term.pipe_expr, "'fit' duration");
    auto body = expand_comp_expr(*term.lhs_expr, ctx);
    if (body.const_names.contains("dur"))
        throw ResolveException("'fit' cannot change a 'dur' declared const",
                               term.line, term.column);
    const auto duration =
        measure_duration(*body.shape, ctx.nodes, ctx.tempos.back());
    if (!(Rational(0) < duration))
        throw ResolveException("'fit' needs a composition that lasts longer "
                               "than 0 beats",
                               term.line, term.column);

    auto scaled = std::make_unique<Expr>();
    scaled->kind = Expr::Kind::Binary;
    scaled->op = BinOp::Mul;
    scaled->lhs = std::make_unique<Expr>();
    scaled->lhs->kind = Expr::Kind::Ident;
    scaled->lhs->ident_name = "dur";
    try {
        scaled->rhs = make_value_expr(target / duration);
    } catch (const std::overflow_error &) {
        throw ResolveException("the fractions involved in 'fit' are too large",
                               term.line, term.column);
    }
    auto guarded = std::make_unique<Expr>();
    guarded->kind = Expr::Kind::Ternary;
    guarded->ternary_cond = clone_expr(*scaled->lhs);
    guarded->ternary_then = std::move(scaled);
    guarded->ternary_else = std::make_unique<Expr>();
    guarded->ternary_else->kind = Expr::Kind::Null;
    ctx.owned_exprs.push_back(std::move(guarded));

    const auto push_id = ctx.alloc(NodeKind::TransformPush);
    ctx.nodes[push_id].transforms.push_back(TransformEntry{
        .param_name = "dur", .expr = ctx.owned_exprs.back().get()});
    auto shape =
        shape_at(Shape::Kind::Transform, term.line, term.column, {body.shape});
    shape.node_id = push_id;
    return wrap_in_push(ctx, push_id, std::move(body),
                        make_shape(std::move(shape)));
}

auto expand_tempo(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto tempo = fold_positive(*term.pipe_expr, "'tempo'");
    ctx.tempos.emplace_back(tempo);
    auto body = expand_comp_expr(*term.lhs_expr, ctx);
    ctx.tempos.pop_back();

    const auto push_id = ctx.alloc(NodeKind::TransformPush);
    ctx.nodes[push_id].tempo = tempo;
    auto shape =
        shape_at(Shape::Kind::Tempo, term.line, term.column, {body.shape});
    shape.tempo = tempo;
    return wrap_in_push(ctx, push_id, std::move(body),
                        make_shape(std::move(shape)));
}

auto expand_listen(const Term &term, ExpansionContext &ctx) -> Piece {
    auto body = expand_comp_expr(*term.lhs_expr, ctx);
    const auto push_id = ctx.alloc(NodeKind::TransformPush);
    ctx.nodes[push_id].listen_channel = term.rhs_name;
    auto shape =
        shape_at(Shape::Kind::Listen, term.line, term.column, {body.shape});
    return wrap_in_push(ctx, push_id, std::move(body),
                        make_shape(std::move(shape)));
}

auto fold_count(const Expr &expr, size_t minimum, const std::string &message)
    -> size_t {
    constexpr double kMaxCount = 1e9;
    const auto value = fold_expr(expr);
    if (!(value >= static_cast<double>(minimum)))
        throw ResolveException(message, expr.line, expr.column);
    if (value > kMaxCount)
        throw ResolveException("this count is too large", expr.line,
                               expr.column);
    return static_cast<size_t>(std::floor(value));
}

auto expand_repeat(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto count =
        fold_count(*term.pipe_expr, 1, "'repeat' count must be at least 1");
    auto body = expand_comp_expr(*term.lhs_expr, ctx);
    if (count == 1) return body;
    if (body.exit_unreachable)
        throw ResolveException("'repeat' cannot wrap a composition that "
                               "already repeats infinitely",
                               term.line, term.column);

    const auto id = ctx.alloc(NodeKind::Repeat);
    ctx.nodes[id].repeat_body_entry_id = body.entry_id;
    ctx.nodes[id].repeat_body_exit_id = body.exit_id;
    ctx.nodes[id].repeat_count = count;
    auto shape =
        shape_at(Shape::Kind::Repeat, term.line, term.column, {body.shape});
    shape.count = count;
    body.members->insert(id);
    body.entry_id = id;
    body.exit_id = id;
    body.shape = make_shape(std::move(shape));
    return body;
}

auto expand_reverse(const Term &term, ExpansionContext &ctx) -> Piece {
    auto body = expand_comp_expr(*term.lhs_expr, ctx);
    if (body.shape->has_loop)
        throw ResolveException("'reverse' cannot wrap a composition that "
                               "refers back to itself",
                               term.line, term.column);
    if (body.shape->has_skip)
        throw ResolveException("'reverse' cannot wrap a 'skip'; write "
                               "'|> reverse |> skip n' to skip the last notes",
                               term.line, term.column);

    const auto id = ctx.alloc(NodeKind::Reverse);
    ctx.nodes[id].reverse_body_entry_id = body.entry_id;
    ctx.nodes[id].reverse_body_exit_id = body.exit_id;
    body.members->insert(id);
    body.entry_id = id;
    body.exit_id = id;
    body.shape = make_shape(
        shape_at(Shape::Kind::Reverse, term.line, term.column, {body.shape}));
    return body;
}

auto expand_skip(const Term &term, ExpansionContext &ctx) -> Piece {
    const auto count =
        fold_count(*term.pipe_expr, 0, "'skip' count cannot be negative");
    auto body = expand_comp_expr(*term.lhs_expr, ctx);
    const auto id = ctx.alloc(NodeKind::Skip);
    ctx.nodes[id].skip_count = count;
    ctx.nodes[id].next.push_back(body.entry_id);
    auto shape =
        shape_at(Shape::Kind::Skip, term.line, term.column, {body.shape});
    shape.count = count;
    body.members->insert(id);
    body.entry_id = id;
    body.shape = make_shape(std::move(shape));
    return body;
}

auto expand_pipe(const Term &term, ExpansionContext &ctx) -> Piece {
    switch (term.pipe_op) {
    case Term::PipeOp::Reverse:
        return expand_reverse(term, ctx);
    case Term::PipeOp::Repeat:
        return expand_repeat(term, ctx);
    case Term::PipeOp::Listen:
        return expand_listen(term, ctx);
    case Term::PipeOp::Skip:
        return expand_skip(term, ctx);
    case Term::PipeOp::Fit:
        return expand_fit(term, ctx);
    case Term::PipeOp::Tempo:
        return expand_tempo(term, ctx);
    }
    throw ResolveException("unknown pipe operator", term.line, term.column);
}

auto expand_term(const Term &term, ExpansionContext &ctx) -> Piece {
    switch (term.kind) {
    case Term::Kind::VarRef:
        return expand_var_ref(term, ctx);
    case Term::Kind::BlockLit:
        return expand_block(term.block_lit, NodeKind::State, term.line,
                            term.column, ctx);
    case Term::Kind::Emit: {
        auto piece = expand_block(term.block_lit, NodeKind::SignalEmit,
                                  term.line, term.column, ctx);
        ctx.nodes[piece.entry_id].signal_id = term.rhs_name;
        return piece;
    }
    case Term::Kind::AtomicJoin:
        return expand_atomic_join(term, ctx);
    case Term::Kind::If:
        return expand_if(term, ctx);
    case Term::Kind::Pipe:
        return expand_pipe(term, ctx);
    case Term::Kind::Call:
        return expand_call(term, ctx);
    case Term::Kind::Arg:
        return expand_argument(term, ctx);
    case Term::Kind::Fork:
        return expand_fork(term, ctx);
    }
    throw ResolveException("unknown term", term.line, term.column);
}

auto expand_comp_expr(const CompExpr &comp, ExpansionContext &ctx) -> Piece {
    if (comp.terms.empty()) throw ResolveException("empty sequence", 0, 0);

    auto sequence = expand_term(comp.terms.front(), ctx);
    if (comp.terms.size() == 1) return sequence;

    auto shape = shape_at(Shape::Kind::Sequence, comp.terms.front().line,
                          comp.terms.front().column, {sequence.shape});
    auto previous_shape = sequence.shape;
    bool warned = false;
    for (size_t i = 1; i < comp.terms.size(); ++i) {
        const auto &term = comp.terms[i];
        const auto next = expand_term(term, ctx);
        merge_members(sequence.members, next.members);
        sequence.const_names.insert(next.const_names.begin(),
                                    next.const_names.end());
        shape.children.push_back(next.shape);
        const auto left_shape = std::exchange(previous_shape, next.shape);
        if (sequence.exit_unreachable) {
            if (!warned)
                ctx.warnings.push_back(Diagnostic{
                    .message = "this never plays: what comes before it "
                               "repeats forever",
                    .line = term.line,
                    .col = term.column,
                    .is_warning = true});
            warned = true;
            continue;
        }

        auto next_id = next.entry_id;
        if (const auto &left = comp.terms[i - 1]; left.legato_after) {
            if (ends_in_parallel(*left_shape))
                throw ResolveException(
                    "'~' cannot connect a term that ends in parallel (||)",
                    left.line, left.column);
            next_id = ctx.alloc(NodeKind::Legato);
            ctx.nodes[next_id].legato_id = ctx.next_legato_id++;
            ctx.nodes[next_id].next.push_back(next.entry_id);
            sequence.members->insert(next_id);
        }
        ctx.nodes[sequence.exit_id].next.push_back(next_id);
        sequence.exit_id = next.exit_id;
        sequence.exit_unreachable = next.exit_unreachable;
    }
    sequence.shape = make_shape(std::move(shape));
    return sequence;
}

auto make_predefined_decls(size_t chromatic_scale_index)
    -> std::vector<VarDecl> {
    constexpr std::array<std::pair<char, int>, 7> major_degrees = {{
        {'A', 0},
        {'B', 2},
        {'C', 3},
        {'D', 5},
        {'E', 7},
        {'F', 8},
        {'G', 10},
    }};
    constexpr std::array<std::pair<const char *, int>, 3> accidentals = {{
        {"", 0},
        {"s", 1},
        {"b", -1},
    }};
    const auto add = [](VarDecl &decl, const char *name, double value) -> void {
        Param param;
        param.name = name;
        param.value = std::make_unique<Expr>();
        param.value->kind = Expr::Kind::Number;
        param.value->number = value;
        param.value->number_rational =
            Rational::from_decimal_literal(std::to_string(value));
        decl.block.params.push_back(std::move(param));
    };
    std::vector<VarDecl> decls;
    decls.reserve((major_degrees.size() * accidentals.size()) + 1);
    for (const auto &[letter, degree] : major_degrees) {
        for (const auto &[suffix, offset] : accidentals) {
            const auto semitone = degree + offset;
            const auto chromatic_degree = ((semitone % 12) + 12) % 12;

            VarDecl decl;
            decl.name = std::string(1, letter) + suffix;
            decl.kind = VarDecl::Kind::BlockDef;
            add(decl, "freq", 440.0 * std::pow(2.0, semitone / 12.0));
            add(decl, "dur", 1);
            add(decl, "degree", chromatic_degree);
            add(decl, "octave", 0);
            add(decl, "scale", static_cast<double>(chromatic_scale_index));
            decls.push_back(std::move(decl));
        }
    }
    VarDecl rest;
    rest.name = "r";
    rest.kind = VarDecl::Kind::BlockDef;
    rest.block.is_rest = true;
    add(rest, "dur", 1);
    decls.push_back(std::move(rest));
    return decls;
}

auto make_predefined_scales()
    -> std::vector<std::pair<std::string, std::vector<double>>> {
    const std::vector<std::pair<std::string, std::vector<int>>> specs = {
        {"chromatic", {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11}},
        {"major", {0, 2, 4, 5, 7, 9, 11}},
        {"minor", {0, 2, 3, 5, 7, 8, 10}},
        {"harmonic_minor", {0, 2, 3, 5, 7, 8, 11}},
        {"melodic_minor", {0, 2, 3, 5, 7, 9, 11}},
    };
    std::vector<std::pair<std::string, std::vector<double>>> result;
    result.reserve(specs.size());
    for (const auto &[name, steps] : specs) {
        std::vector<double> values;
        values.reserve(steps.size());
        for (const auto step : steps)
            values.push_back(std::pow(2.0, step / 12.0));
        result.emplace_back(name, std::move(values));
    }
    return result;
}

auto decl_is_atomic(const VarDecl &decl, const SymbolTable &symbols,
                    std::unordered_set<std::string> &visiting) -> bool {
    if (decl.kind == VarDecl::Kind::BlockDef) return true;
    if (decl.kind != VarDecl::Kind::CompDef || !decl.params.empty())
        return false;
    if (decl.comp.terms.size() != 1) return false;
    const auto &term = decl.comp.terms[0];
    if (term.kind == Term::Kind::AtomicJoin) {
        if (term.lhs_expr->terms.size() != 1) return false;
        const auto kind = term.lhs_expr->terms[0].kind;
        return kind == Term::Kind::VarRef || kind == Term::Kind::BlockLit;
    }
    if (term.kind != Term::Kind::VarRef) return false;
    if (visiting.contains(term.var_name)) return false;
    const auto it = symbols.find(term.var_name);
    if (it == symbols.end()) return false;
    visiting.insert(term.var_name);
    const auto result = decl_is_atomic(*it->second, symbols, visiting);
    visiting.erase(term.var_name);
    return result;
}

using ErrorSink = std::vector<Diagnostic>;

auto attempt(ErrorSink *errors, const auto &action) -> bool {
    const auto report = [&](const std::string &message, size_t line,
                            size_t col) -> void {
        if (errors == nullptr) throw ResolveException(message, line, col);
        errors->push_back(
            Diagnostic{.message = message, .line = line, .col = col});
    };
    try {
        action();
        return true;
    } catch (const ResolveException &e) {
        report(e.what(), e.line, e.col);
    } catch (const FoldException &e) { report(e.what(), e.line, e.col); }
    return false;
}

struct Environment {
    std::vector<VarDecl> predefined;
    std::unordered_set<std::string> predefined_names;
    ExpansionContext ctx;
    std::vector<std::pair<std::string, std::vector<double>>> scales;
    std::optional<Rational> tempo;

    Environment(const Program &program, ErrorSink *errors) {
        for (auto &[name, values] : make_predefined_scales()) {
            ctx.scale_index[name] = scales.size();
            scales.emplace_back(name, std::move(values));
        }
        predefined = make_predefined_decls(ctx.scale_index["chromatic"]);
        for (const auto &decl : predefined) {
            predefined_names.insert(decl.name);
            ctx.symbols[decl.name] = &decl;
        }
        std::unordered_set<std::string> user_declared;
        for (const auto &decl : program.decls)
            attempt(errors, [&]() -> void { declare(decl, user_declared); });
        for (const auto &decl : program.decls)
            if (decl.kind == VarDecl::Kind::ScaleDef)
                attempt(errors, [&]() -> void { declare_scale(decl); });
        if (program.tempo)
            attempt(errors, [&]() -> void {
                tempo = fold_positive(*program.tempo, "'tempo'");
            });
        ctx.reset_scopes(tempo);
    }

    Environment(const Environment &) = delete;
    auto operator=(const Environment &) -> Environment & = delete;
    Environment(Environment &&) = delete;
    auto operator=(Environment &&) -> Environment & = delete;
    ~Environment() = default;

  private:
    void declare(const VarDecl &decl,
                 std::unordered_set<std::string> &user_declared) {
        if (!user_declared.insert(decl.name).second)
            throw ResolveException("duplicate variable '" + decl.name + "'",
                                   decl.line, decl.column);
        if (predefined_names.contains(decl.name)) {
            std::unordered_set<std::string> visiting;
            if (!decl_is_atomic(decl, ctx.symbols, visiting))
                throw ResolveException(
                    "atomic variable '" + decl.name +
                        "' must be redefined with an atomic value",
                    decl.line, decl.column);
            ctx.shadow[decl.name] = ctx.symbols[decl.name];
        }
        ctx.symbols[decl.name] = &decl;
    }

    void declare_scale(const VarDecl &decl) {
        std::vector<double> values;
        values.reserve(decl.scale.size());
        for (const auto &elem : decl.scale) values.push_back(fold_expr(*elem));
        std::ranges::sort(values);
        values.erase(std::ranges::unique(values).begin(), values.end());
        const auto existing_it = ctx.scale_index.find(decl.name);
        if (existing_it != ctx.scale_index.end()) {
            scales[existing_it->second] = {decl.name, std::move(values)};
            return;
        }
        ctx.scale_index[decl.name] = scales.size();
        scales.emplace_back(decl.name, std::move(values));
    }
};

class NameChecker {
    const ExpansionContext *ctx;
    ErrorSink *errors;
    const VarDecl *enclosing = nullptr;
    std::set<std::string> used;

    void report(std::string message, size_t line, size_t column) {
        errors->push_back(Diagnostic{
            .message = std::move(message), .line = line, .col = column});
    }

    [[nodiscard]] auto is_param(const std::string &name) const -> bool {
        return enclosing != nullptr &&
               std::ranges::find(enclosing->params, name) !=
                   enclosing->params.end();
    }

    void visit_name(const std::string &name, size_t arg_count, size_t line,
                    size_t column) {
        if (is_param(name)) {
            if (arg_count > 0)
                report("parameter '" + name + "' cannot be called", line,
                       column);
            return;
        }
        used.insert(name);
        const auto it = ctx->symbols.find(name);
        if (it == ctx->symbols.end())
            report(undefined_variable(name, ctx->symbols), line, column);
        else if (const auto problem = arity_problem(*it->second, arg_count);
                 !problem.empty())
            report(problem, line, column);
    }

    void visit_block(const Block &block) {
        for (const auto &field : block.params) {
            if (field.name != "scale" || field.value->kind != Expr::Kind::Ident)
                continue;
            const auto &name = field.value->ident_name;
            if (is_param(name)) continue;
            used.insert(name);
            if (!ctx->scale_index.contains(name))
                report(undefined_scale(name, ctx->scale_index),
                       field.value->line, field.value->column);
        }
    }

    void visit_call(const Term &term) {
        visit_name(term.var_name, term.args.size(), term.line, term.column);
        const auto it = ctx->symbols.find(term.var_name);
        for (size_t i = 0; i < term.args.size(); ++i) {
            const auto &arg = term.args[i];
            if (!arg.comp) continue;
            if (arg.value) {
                used.insert(arg.value->ident_name);
                const auto wants_value =
                    it != ctx->symbols.end() && i < it->second->params.size() &&
                    find_param_usage(*it->second, it->second->params[i],
                                     ctx->symbols)
                        .as_value;
                if (wants_value) continue;
            }
            visit_comp(*arg.comp);
        }
    }

  public:
    NameChecker(const ExpansionContext &context, ErrorSink &sink)
        : ctx(&context), errors(&sink) {}

    void visit_comp(const CompExpr &comp) {
        for (const auto &term : comp.terms) {
            if (term.kind == Term::Kind::Call)
                visit_call(term);
            else if (term.kind == Term::Kind::VarRef)
                visit_name(term.var_name, 0, term.line, term.column);
            else if (term.kind == Term::Kind::AtomicJoin && !term.rhs_is_block)
                visit_name(term.rhs_name, 0, term.line, term.column);
            visit_block(term.block_lit);
            visit_block(term.rhs_block);
            if (term.lhs_expr) visit_comp(*term.lhs_expr);
            for (const auto &branch : term.branches) visit_comp(*branch);
        }
    }

    void visit_decl(const VarDecl &decl) {
        enclosing = &decl;
        visit_block(decl.block);
        visit_comp(decl.comp);
        enclosing = nullptr;
    }

    [[nodiscard]] auto take_used() -> std::set<std::string> {
        return std::exchange(used, {});
    }
};

auto find_used_names(
    const std::set<std::string> &roots,
    const std::map<std::string, std::set<std::string>> &uses_of)
    -> std::set<std::string> {
    std::set<std::string> reached;
    std::vector<std::string> pending(roots.begin(), roots.end());
    while (!pending.empty()) {
        const auto name = std::move(pending.back());
        pending.pop_back();
        if (!reached.insert(name).second) continue;
        if (const auto it = uses_of.find(name); it != uses_of.end())
            pending.insert(pending.end(), it->second.begin(), it->second.end());
    }
    return reached;
}

auto remove_repeated(std::vector<Diagnostic> &diagnostics) -> void {
    std::set<std::pair<size_t, size_t>> seen;
    std::erase_if(diagnostics, [&](const Diagnostic &d) -> bool {
        return !seen.emplace(d.line, d.col).second;
    });
}

auto format_beats(const Rational &beats) -> std::string {
    auto text = std::to_string(beats.num);
    if (!beats.is_integer()) text += "/" + std::to_string(beats.den);
    return text + (beats == Rational(1) ? " beat" : " beats");
}

} // namespace

auto prune_unreachable(ExpandedGraph &graph) -> void {
    std::vector<bool> reachable(graph.nodes.size(), false);
    std::vector<size_t> stack;
    for (const auto &machine : graph.entries)
        for (auto id : machine) stack.push_back(id);
    while (!stack.empty()) {
        const auto id = stack.back();
        stack.pop_back();
        if (reachable[id]) continue;
        reachable[id] = true;
        for (auto succ : graph.nodes[id].next)
            if (!reachable[succ]) stack.push_back(succ);
        if (graph.nodes[id].kind == NodeKind::Reverse &&
            !reachable[graph.nodes[id].reverse_body_entry_id])
            stack.push_back(graph.nodes[id].reverse_body_entry_id);
        if (graph.nodes[id].kind == NodeKind::Repeat &&
            !reachable[graph.nodes[id].repeat_body_entry_id])
            stack.push_back(graph.nodes[id].repeat_body_entry_id);
    }

    std::unordered_map<size_t, size_t> new_id;
    std::vector<GraphNode> kept;
    for (size_t id = 0; id < graph.nodes.size(); ++id) {
        if (!reachable[id]) continue;
        new_id[id] = kept.size();
        kept.push_back(std::move(graph.nodes[id]));
    }
    for (auto &node : kept) {
        node.id = new_id[node.id];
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
    for (const auto &[push_id, pop_id] : graph.transform_pop_of_push) {
        if (!reachable[push_id] || !reachable[pop_id]) continue;
        new_pop_of_push[new_id[push_id]] = new_id[pop_id];
    }
    graph.transform_pop_of_push = std::move(new_pop_of_push);

    graph.nodes = std::move(kept);
}

auto expand_program(const Program &program) -> ExpandedGraph {
    Environment env(program, nullptr);
    auto &ctx = env.ctx;

    ExpandedGraph graph;
    attempt(nullptr, [&]() -> void {
        for (const auto &play : program.plays)
            for (const auto &machine : play.machines)
                graph.entries.push_back(
                    {expand_comp_expr(machine, ctx).entry_id});
    });
    graph.scales = std::move(env.scales);
    graph.tempo = env.tempo;
    graph.seed = program.seed;
    graph.nodes = std::move(ctx.nodes);
    graph.owned_exprs = std::move(ctx.owned_exprs);
    graph.owned_comps = std::move(ctx.owned_comps);
    graph.transform_pop_of_push = std::move(ctx.transform_pop_of_push);
    optimize_graph(graph);
    return graph;
}

auto check_program(const Program &program) -> std::vector<Diagnostic> {
    std::vector<Diagnostic> errors;
    Environment env(program, &errors);

    NameChecker names(env.ctx, errors);
    std::map<std::string, std::set<std::string>> uses_of;
    for (const auto &decl : program.decls) {
        names.visit_decl(decl);
        uses_of[decl.name] = names.take_used();
    }
    for (const auto &play : program.plays)
        for (const auto &machine : play.machines) names.visit_comp(machine);
    const auto used = find_used_names(names.take_used(), uses_of);

    if (errors.empty()) {
        const auto expand = [&](const CompExpr &comp) -> void {
            if (!attempt(&errors, [&]() -> void {
                    (void)expand_comp_expr(comp, env.ctx);
                }))
                env.ctx.reset_scopes(env.tempo);
        };
        for (const auto &play : program.plays)
            for (const auto &machine : play.machines) expand(machine);
        for (const auto &decl : program.decls) {
            if (used.contains(decl.name) || !decl.params.empty() ||
                decl.kind == VarDecl::Kind::ScaleDef)
                continue;
            CompExpr reference;
            Term term;
            term.kind = Term::Kind::VarRef;
            term.var_name = decl.name;
            term.line = decl.line;
            term.column = decl.column;
            reference.terms.push_back(std::move(term));
            expand(reference);
        }
    }
    remove_repeated(errors);
    if (!errors.empty()) return errors;

    auto warnings = std::move(env.ctx.warnings);
    if (!program.plays.empty())
        for (const auto &decl : program.decls)
            if (!used.contains(decl.name) &&
                decl.kind != VarDecl::Kind::ScaleDef)
                warnings.push_back(
                    Diagnostic{.message = "'" + decl.name + "' is never played",
                               .line = decl.line,
                               .col = decl.column,
                               .is_warning = true});
    remove_repeated(warnings);
    return warnings;
}

auto describe_declaration(const Program &program, const std::string &name)
    -> std::optional<std::string> {
    std::vector<Diagnostic> ignored;
    Environment env(program, &ignored);
    if (env.ctx.scale_index.contains(name) && !env.ctx.symbols.contains(name))
        return name + ": predefined scale";
    const auto it = env.ctx.symbols.find(name);
    if (it == env.ctx.symbols.end()) return std::nullopt;
    const auto &decl = *it->second;
    if (decl.kind == VarDecl::Kind::ScaleDef) return name + ": scale";
    if (decl.block.is_rest) return name + ": rest, 1 beat";

    if (!decl.params.empty()) {
        auto text = name + "(";
        for (size_t i = 0; i < decl.params.size(); ++i) {
            const auto usage =
                find_param_usage(decl, decl.params[i], env.ctx.symbols);
            if (i != 0) text += "; ";
            text += decl.params[i] + ": " +
                    (usage.as_value         ? "value"
                     : usage.as_composition ? "composition"
                                            : "unused");
        }
        return text + ")";
    }

    Term term;
    term.kind = Term::Kind::VarRef;
    term.var_name = name;
    term.line = decl.line;
    term.column = decl.column;
    try {
        const auto piece = expand_term(term, env.ctx);
        return name + ": " +
               format_beats(
                   measure_duration(*piece.shape, env.ctx.nodes, env.tempo));
    } catch (const std::runtime_error &e) { return name + ": " + e.what(); }
}
