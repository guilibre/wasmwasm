#include "substitute.hpp"

#include "resolver.hpp"

#include <set>
#include <utility>

namespace {

auto is_lone_name(const Argument &arg) -> bool {
    return arg.value != nullptr && arg.comp != nullptr;
}

class UsageFinder {
    const SymbolTable *symbols;
    std::set<std::pair<std::string, std::string>> visited;
    ParamUsage usage;

    void visit_expr(const Expr &expr, const std::string &param) {
        if (expr.kind == Expr::Kind::Ident && !expr.synthetic &&
            expr.ident_name == param)
            usage.as_value = true;
        for (const auto *child :
             {expr.lhs.get(), expr.rhs.get(), expr.ternary_cond.get(),
              expr.ternary_then.get(), expr.ternary_else.get()})
            if (child != nullptr) visit_expr(*child, param);
        for (const auto &elem : expr.elements) visit_expr(*elem, param);
    }

    void visit_block(const Block &block, const std::string &param) {
        for (const auto &field : block.params) visit_expr(*field.value, param);
    }

    void visit_call(const Term &term, const std::string &param) {
        const auto it = symbols->find(term.var_name);
        for (size_t i = 0; i < term.args.size(); ++i) {
            const auto &arg = term.args[i];
            if (is_lone_name(arg)) {
                if (arg.value->ident_name == param && it != symbols->end() &&
                    i < it->second->params.size())
                    visit_decl(*it->second, it->second->params[i]);
            } else if (arg.value) {
                visit_expr(*arg.value, param);
            } else {
                visit_comp(*arg.comp, param);
            }
        }
    }

    void visit_comp(const CompExpr &comp, const std::string &param) {
        for (const auto &term : comp.terms) {
            if (term.kind == Term::Kind::Call) {
                visit_call(term, param);
                continue;
            }
            if ((term.kind == Term::Kind::VarRef && term.var_name == param) ||
                (term.kind == Term::Kind::AtomicJoin && !term.rhs_is_block &&
                 term.rhs_name == param))
                usage.as_composition = true;
            visit_block(term.block_lit, param);
            visit_block(term.rhs_block, param);
            if (term.pipe_expr) visit_expr(*term.pipe_expr, param);
            if (term.lhs_expr) visit_comp(*term.lhs_expr, param);
            for (const auto &branch : term.branches) visit_comp(*branch, param);
        }
    }

  public:
    explicit UsageFinder(const SymbolTable &table) : symbols(&table) {}

    void visit_decl(const VarDecl &decl, const std::string &param) {
        if (!visited.emplace(decl.name, param).second) return;
        visit_comp(decl.comp, param);
    }

    [[nodiscard]] auto result() const -> ParamUsage { return usage; }
};

auto substitute_expr(const Expr &expr, const Bindings &bindings)
    -> std::unique_ptr<Expr> {
    if (expr.kind == Expr::Kind::Ident && !expr.synthetic) {
        const auto it = bindings.find(expr.ident_name);
        if (it != bindings.end() && it->second.value) {
            auto value = clone_expr(*it->second.value);
            value->line = expr.line;
            value->column = expr.column;
            return value;
        }
    }
    auto clone = clone_expr(expr);
    if (expr.lhs) clone->lhs = substitute_expr(*expr.lhs, bindings);
    if (expr.rhs) clone->rhs = substitute_expr(*expr.rhs, bindings);
    if (expr.ternary_cond)
        clone->ternary_cond = substitute_expr(*expr.ternary_cond, bindings);
    if (expr.ternary_then)
        clone->ternary_then = substitute_expr(*expr.ternary_then, bindings);
    if (expr.ternary_else)
        clone->ternary_else = substitute_expr(*expr.ternary_else, bindings);
    for (size_t i = 0; i < expr.elements.size(); ++i)
        clone->elements[i] = substitute_expr(*expr.elements[i], bindings);
    return clone;
}

auto substitute_block(const Block &block, const Bindings &bindings) -> Block {
    Block clone;
    clone.is_rest = block.is_rest;
    clone.line = block.line;
    clone.column = block.column;
    for (const auto &field : block.params) {
        Param param;
        param.name = field.name;
        param.value = substitute_expr(*field.value, bindings);
        param.is_const = field.is_const;
        clone.params.push_back(std::move(param));
    }
    return clone;
}

auto substitute_arg(const Argument &arg, const Bindings &bindings)
    -> Argument {
    Argument clone;
    clone.line = arg.line;
    clone.column = arg.column;
    const auto *const bound =
        is_lone_name(arg) && bindings.contains(arg.value->ident_name)
            ? &bindings.at(arg.value->ident_name)
            : nullptr;
    if (arg.value && (bound == nullptr || bound->value))
        clone.value = substitute_expr(*arg.value, bindings);
    if (arg.comp && (bound == nullptr || bound->comp))
        clone.comp =
            std::make_unique<CompExpr>(clone_comp(*arg.comp, bindings));
    return clone;
}

void bind_join_rhs(Term &join, const CompExpr &comp) {
    const auto *current = &comp;
    while (current->terms.size() == 1) {
        const auto &term = current->terms.front();
        if (term.kind == Term::Kind::VarRef) {
            join.rhs_name = term.var_name;
            return;
        }
        if (term.kind == Term::Kind::BlockLit) {
            join.rhs_is_block = true;
            join.rhs_name.clear();
            join.rhs_block = substitute_block(term.block_lit, {});
            return;
        }
        if (term.kind != Term::Kind::Arg) break;
        current = term.lhs_expr.get();
    }
    throw ResolveException("the argument used after '@' as '" + join.rhs_name +
                               "' must be a single note or block",
                           join.line, join.column);
}

auto substitute_term(const Term &term, const Bindings &bindings) -> Term {
    Term clone;
    clone.kind = term.kind;
    clone.var_name = term.var_name;
    clone.rhs_name = term.rhs_name;
    clone.rhs_is_block = term.rhs_is_block;
    clone.pipe_op = term.pipe_op;
    clone.legato_after = term.legato_after;
    clone.caller_frame = term.caller_frame;
    clone.line = term.line;
    clone.column = term.column;

    if (term.kind == Term::Kind::VarRef) {
        const auto it = bindings.find(term.var_name);
        if (it != bindings.end() && it->second.comp) {
            auto bound = substitute_term(it->second.comp->terms.front(), {});
            bound.legato_after = term.legato_after;
            return bound;
        }
        return clone;
    }

    clone.rhs_block = substitute_block(term.rhs_block, bindings);
    clone.block_lit = substitute_block(term.block_lit, bindings);
    if (term.pipe_expr)
        clone.pipe_expr = substitute_expr(*term.pipe_expr, bindings);
    if (term.lhs_expr)
        clone.lhs_expr =
            std::make_unique<CompExpr>(clone_comp(*term.lhs_expr, bindings));
    for (const auto &branch : term.branches)
        clone.branches.push_back(
            std::make_unique<CompExpr>(clone_comp(*branch, bindings)));
    for (const auto &arg : term.args)
        clone.args.push_back(substitute_arg(arg, bindings));

    if (term.kind == Term::Kind::AtomicJoin && !term.rhs_is_block) {
        const auto it = bindings.find(term.rhs_name);
        if (it != bindings.end() && it->second.comp)
            bind_join_rhs(clone, *it->second.comp);
    }
    return clone;
}

} // namespace

auto find_param_usage(const VarDecl &decl, const std::string &param,
                      const SymbolTable &symbols) -> ParamUsage {
    UsageFinder finder(symbols);
    finder.visit_decl(decl, param);
    return finder.result();
}

auto clone_comp(const CompExpr &comp, const Bindings &bindings) -> CompExpr {
    CompExpr clone;
    clone.terms.reserve(comp.terms.size());
    for (const auto &term : comp.terms)
        clone.terms.push_back(substitute_term(term, bindings));
    return clone;
}
