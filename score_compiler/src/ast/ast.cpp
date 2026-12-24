#include "ast.hpp"

namespace {

void print_expr(const Expr &expr, std::string &out) {
    if (expr.kind == Expr::Kind::Number) {
        out += std::to_string(expr.number_rational.num);
        if (!expr.number_rational.is_integer())
            out += "/" + std::to_string(expr.number_rational.den);
        return;
    }
    if (expr.kind == Expr::Kind::String) {
        out += "\"" + expr.string_value + "\"";
        return;
    }
    if (expr.kind == Expr::Kind::Null) {
        out += "null";
        return;
    }
    if (expr.kind == Expr::Kind::Skip) {
        out += "skip";
        return;
    }
    if (expr.kind == Expr::Kind::Ident) {
        out += expr.ident_name;
        return;
    }
    if (expr.kind == Expr::Kind::Array) {
        out += "[";
        for (size_t i = 0; i < expr.elements.size(); ++i) {
            if (i != 0) out += ", ";
            print_expr(*expr.elements[i], out);
        }
        out += "]";
        return;
    }
    if (expr.kind == Expr::Kind::Ternary) {
        out += "(";
        print_expr(*expr.ternary_cond, out);
        out += " ? ";
        print_expr(*expr.ternary_then, out);
        out += " : ";
        print_expr(*expr.ternary_else, out);
        out += ")";
        return;
    }
    out += "(";
    print_expr(*expr.lhs, out);
    switch (expr.op) {
    case BinOp::Add:
        out += " + ";
        break;
    case BinOp::Sub:
        out += " - ";
        break;
    case BinOp::Mul:
        out += " * ";
        break;
    case BinOp::Div:
        out += " / ";
        break;
    case BinOp::Mod:
        out += " % ";
        break;
    case BinOp::Pow:
        out += " ^ ";
        break;
    case BinOp::Eq:
        out += " == ";
        break;
    case BinOp::NotEq:
        out += " != ";
        break;
    case BinOp::Lt:
        out += " < ";
        break;
    case BinOp::Gt:
        out += " > ";
        break;
    case BinOp::LtEq:
        out += " <= ";
        break;
    case BinOp::GtEq:
        out += " >= ";
        break;
    case BinOp::And:
        out += " & ";
        break;
    case BinOp::Or:
        out += " | ";
        break;
    }
    print_expr(*expr.rhs, out);
    out += ")";
}

void print_comp_expr(const CompExpr &comp, std::string &out);

void print_block(const Block &block, std::string &out) {
    out += "{";
    for (size_t i = 0; i < block.params.size(); ++i) {
        if (i != 0) out += "; ";
        const auto &param = block.params[i];
        if (param.is_const) out += "const ";
        out += param.name + ": ";
        print_expr(*param.value, out);
    }
    out += "}";
}

void print_pipe(const Term &term, std::string &out) {
    out += "(";
    print_comp_expr(*term.lhs_expr, out);
    switch (term.pipe_op) {
    case Term::PipeOp::Reverse:
        out += " |> reverse";
        break;
    case Term::PipeOp::Repeat:
        out += " |> repeat ";
        break;
    case Term::PipeOp::Listen:
        out += " |> listen \"" + term.rhs_name + "\"";
        break;
    case Term::PipeOp::Skip:
        out += " |> skip ";
        break;
    case Term::PipeOp::Fit:
        out += " |> fit ";
        break;
    case Term::PipeOp::Tempo:
        out += " |> tempo ";
        break;
    }
    if (term.pipe_expr) print_expr(*term.pipe_expr, out);
    out += ")";
}

void print_call(const Term &term, std::string &out) {
    out += term.var_name + "(";
    for (size_t i = 0; i < term.args.size(); ++i) {
        if (i != 0) out += "; ";
        if (term.args[i].comp)
            print_comp_expr(*term.args[i].comp, out);
        else
            print_expr(*term.args[i].value, out);
    }
    out += ")";
}

void print_term(const Term &term, std::string &out) {
    switch (term.kind) {
    case Term::Kind::VarRef:
        out += term.var_name;
        return;
    case Term::Kind::BlockLit:
        print_block(term.block_lit, out);
        return;
    case Term::Kind::AtomicJoin:
        out += "(";
        print_comp_expr(*term.lhs_expr, out);
        out += ")@";
        if (term.rhs_is_block)
            print_block(term.rhs_block, out);
        else
            out += term.rhs_name;
        return;
    case Term::Kind::If:
        out += "if ";
        print_expr(*term.pipe_expr, out);
        out += " then ";
        print_comp_expr(*term.branches[0], out);
        out += " else ";
        print_comp_expr(*term.branches[1], out);
        out += " end";
        return;
    case Term::Kind::Emit:
        out += "emit \"" + term.rhs_name + "\" ";
        print_block(term.block_lit, out);
        return;
    case Term::Kind::Pipe:
        print_pipe(term, out);
        return;
    case Term::Kind::Call:
        print_call(term, out);
        return;
    case Term::Kind::Arg:
        out += "(";
        print_comp_expr(*term.lhs_expr, out);
        out += ")";
        return;
    case Term::Kind::Fork:
        out += "(";
        for (size_t i = 0; i < term.branches.size(); ++i) {
            if (i != 0) out += " || ";
            print_comp_expr(*term.branches[i], out);
        }
        out += ")";
        return;
    }
}

void print_comp_expr(const CompExpr &comp, std::string &out) {
    for (size_t i = 0; i < comp.terms.size(); ++i) {
        if (i != 0) out += comp.terms[i - 1].legato_after ? " ~ " : " ";
        print_term(comp.terms[i], out);
    }
}

} // namespace

auto clone_expr(const Expr &expr) -> std::unique_ptr<Expr> {
    auto clone = std::make_unique<Expr>();
    clone->kind = expr.kind;
    clone->number = expr.number;
    clone->number_rational = expr.number_rational;
    clone->string_value = expr.string_value;
    clone->op = expr.op;
    clone->ident_name = expr.ident_name;
    clone->synthetic = expr.synthetic;
    clone->line = expr.line;
    clone->column = expr.column;
    if (expr.lhs) clone->lhs = clone_expr(*expr.lhs);
    if (expr.rhs) clone->rhs = clone_expr(*expr.rhs);
    if (expr.ternary_cond) clone->ternary_cond = clone_expr(*expr.ternary_cond);
    if (expr.ternary_then) clone->ternary_then = clone_expr(*expr.ternary_then);
    if (expr.ternary_else) clone->ternary_else = clone_expr(*expr.ternary_else);
    for (const auto &elem : expr.elements)
        clone->elements.push_back(clone_expr(*elem));
    return clone;
}

auto collect_idents(const Expr &expr, std::set<std::string> &out) -> void {
    if (expr.kind == Expr::Kind::Ident) out.insert(expr.ident_name);
    for (const auto *child :
         {expr.lhs.get(), expr.rhs.get(), expr.ternary_cond.get(),
          expr.ternary_then.get(), expr.ternary_else.get()})
        if (child != nullptr) collect_idents(*child, out);
    for (const auto &elem : expr.elements) collect_idents(*elem, out);
}

auto expr_to_text(const Expr &expr) -> std::string {
    std::string out;
    print_expr(expr, out);
    return out;
}

auto comp_to_text(const CompExpr &comp) -> std::string {
    std::string out;
    print_comp_expr(comp, out);
    return out;
}

auto ASTPrinter::print(const Program &program) -> std::string {
    std::string out;
    for (const auto &decl : program.decls) {
        out += decl.name;
        if (!decl.params.empty()) {
            out += "(";
            for (size_t i = 0; i < decl.params.size(); ++i) {
                if (i != 0) out += "; ";
                out += decl.params[i];
            }
            out += ")";
        }
        out += " = ";
        if (decl.kind == VarDecl::Kind::BlockDef) {
            print_block(decl.block, out);
        } else if (decl.kind == VarDecl::Kind::ScaleDef) {
            out += "[";
            for (size_t i = 0; i < decl.scale.size(); ++i) {
                if (i != 0) out += ", ";
                print_expr(*decl.scale[i], out);
            }
            out += "]";
        } else {
            print_comp_expr(decl.comp, out);
        }
        out += "\n";
    }
    for (const auto &play : program.plays) {
        out += "play ";
        for (size_t i = 0; i < play.machines.size(); ++i) {
            if (i != 0) out += " || ";
            print_comp_expr(play.machines[i], out);
        }
        out += "\n";
    }
    return out;
}
