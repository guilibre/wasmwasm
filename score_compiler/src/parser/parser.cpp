#include "parser.hpp"

#include <algorithm>
#include <array>
#include <utility>

namespace {

auto make_number(double value) -> std::unique_ptr<Expr> {
    auto expr = std::make_unique<Expr>();
    expr->kind = Expr::Kind::Number;
    expr->number = value;
    expr->number_rational =
        Rational::from_decimal_literal(std::to_string(value));
    return expr;
}

auto make_number_literal(const Token &tok) -> std::unique_ptr<Expr> {
    auto expr = std::make_unique<Expr>();
    expr->kind = Expr::Kind::Number;
    try {
        expr->number_rational = Rational::from_decimal_literal(tok.lexeme);
    } catch (const std::out_of_range &) {
        throw ParseException("number is too large: " + tok.lexeme, tok.line,
                             tok.column);
    }
    expr->number = expr->number_rational.to_double();
    expr->line = tok.line;
    expr->column = tok.column;
    return expr;
}

auto make_binary(BinOp op, std::unique_ptr<Expr> lhs, std::unique_ptr<Expr> rhs)
    -> std::unique_ptr<Expr> {
    auto expr = std::make_unique<Expr>();
    expr->kind = Expr::Kind::Binary;
    expr->op = op;
    expr->line = lhs->line;
    expr->column = lhs->column;
    expr->lhs = std::move(lhs);
    expr->rhs = std::move(rhs);
    return expr;
}

auto make_null() -> std::unique_ptr<Expr> {
    auto expr = std::make_unique<Expr>();
    expr->kind = Expr::Kind::Null;
    return expr;
}

auto make_param_ident(const std::string &name) -> std::unique_ptr<Expr> {
    auto expr = std::make_unique<Expr>();
    expr->kind = Expr::Kind::Ident;
    expr->ident_name = name;
    expr->synthetic = true;
    return expr;
}

auto wrap_as_comp_expr(Term term) -> std::unique_ptr<CompExpr> {
    auto comp = std::make_unique<CompExpr>();
    comp->terms.push_back(std::move(term));
    return comp;
}

auto make_block_join(Term lhs, const std::string &param_name,
                     std::unique_ptr<Expr> value) -> Term {
    Term join;
    join.kind = Term::Kind::AtomicJoin;
    join.line = lhs.line;
    join.column = lhs.column;
    join.rhs_is_block = true;
    Param param;
    param.name = param_name;
    param.value = std::move(value);
    join.rhs_block.params.push_back(std::move(param));
    join.lhs_expr = wrap_as_comp_expr(std::move(lhs));
    return join;
}

auto make_guarded_join(Term lhs, const std::string &param_name,
                       std::unique_ptr<Expr> value) -> Term {
    auto guarded = std::make_unique<Expr>();
    guarded->kind = Expr::Kind::Ternary;
    guarded->ternary_cond = make_param_ident(param_name);
    guarded->ternary_then = std::move(value);
    guarded->ternary_else = make_null();
    return make_block_join(std::move(lhs), param_name, std::move(guarded));
}

auto shift_octave(Term term, bool is_up) -> Term {
    term = make_guarded_join(std::move(term), "freq",
                             make_binary(BinOp::Mul, make_param_ident("freq"),
                                         make_number(is_up ? 2.0 : 0.5)));
    return make_guarded_join(std::move(term), "octave",
                             make_binary(is_up ? BinOp::Add : BinOp::Sub,
                                         make_param_ident("octave"),
                                         make_number(1.0)));
}

} // namespace

Parser::Parser(Tokenizer tokenizer) : tokenizer(tokenizer) { advance(); }

void Parser::advance() { current = this->tokenizer.next(); }

auto Parser::peek() const -> Token {
    auto lookahead = tokenizer;
    return lookahead.next();
}

auto Parser::match(TokenKind kind) -> bool {
    if (current.kind != kind) return false;
    advance();
    return true;
}

void Parser::fail(const std::string &msg) const {
    throw ParseException(current.kind == TokenKind::Invalid ? current.lexeme
                                                            : msg,
                         current.line, current.column);
}

auto Parser::expect(TokenKind kind, const std::string &what) -> Token {
    if (current.kind != kind)
        fail("expected " + what +
             (current.kind == TokenKind::Eof
                  ? ", but the score ends here"
                  : ", got '" + current.lexeme + "'"));
    const auto tok = current;
    advance();
    return tok;
}

void Parser::end_statement() {
    if (current.kind == TokenKind::Eof) return;
    if (current.kind == TokenKind::Ampersand)
        fail("'&' is only logical AND; use '||' to play in parallel");
    expect(TokenKind::Semicolon, "';'");
}

auto Parser::starts_term() const -> bool {
    return current.kind == TokenKind::Ident ||
           current.kind == TokenKind::LParen ||
           current.kind == TokenKind::LBrace ||
           current.kind == TokenKind::KwIf ||
           current.kind == TokenKind::KwChoose ||
           current.kind == TokenKind::KwEmit;
}

auto Parser::starts_setting(const std::string &name) const -> bool {
    if (current.kind != TokenKind::Ident || current.lexeme != name)
        return false;
    const auto next = peek();
    return next.kind != TokenKind::Equals &&
           (next.kind != TokenKind::LParen || !next.glued);
}

auto Parser::starts_statement() const -> bool {
    if (current.kind == TokenKind::KwPlay) return true;
    if (current.kind != TokenKind::Ident) return false;
    if (starts_setting("tempo") || starts_setting("seed")) return true;
    const auto next = peek();
    return next.kind == TokenKind::Equals ||
           (next.kind == TokenKind::LParen && next.glued);
}

void Parser::synchronize() {
    while (current.kind != TokenKind::Eof)
        if (match(TokenKind::Semicolon)) {
            if (starts_statement()) return;
        } else {
            advance();
        }
}

auto Parser::parse_primary() -> std::unique_ptr<Expr> {
    if (match(TokenKind::LParen)) {
        auto expr = parse_ternary();
        expect(TokenKind::RParen, "')'");
        return expr;
    }
    auto expr = std::make_unique<Expr>();
    expr->line = current.line;
    expr->column = current.column;
    if (current.kind == TokenKind::LBracket) {
        expr->kind = Expr::Kind::Array;
        expr->elements = parse_array_literal();
        return expr;
    }
    if (match(TokenKind::KwNull)) {
        expr->kind = Expr::Kind::Null;
        return expr;
    }
    if (current.kind == TokenKind::String) {
        expr->kind = Expr::Kind::String;
        expr->string_value = current.lexeme;
        advance();
        return expr;
    }
    if (current.kind == TokenKind::Ident) {
        const auto tok = current;
        advance();
        if (tok.lexeme == "true" || tok.lexeme == "false") {
            auto value = make_number(tok.lexeme == "true" ? 1.0 : 0.0);
            value->line = tok.line;
            value->column = tok.column;
            return value;
        }
        expr->kind = Expr::Kind::Ident;
        expr->ident_name = tok.lexeme;
        return expr;
    }
    return make_number_literal(expect(TokenKind::Number, "a value"));
}

auto Parser::parse_power() -> std::unique_ptr<Expr> {
    auto lhs = parse_primary();
    if (!match(TokenKind::Caret)) return lhs;
    auto rhs = parse_unary();
    return make_binary(BinOp::Pow, std::move(lhs), std::move(rhs));
}

auto Parser::parse_unary() -> std::unique_ptr<Expr> {
    if (current.kind != TokenKind::Minus) return parse_power();
    auto zero = make_number(0);
    zero->line = current.line;
    zero->column = current.column;
    advance();
    auto inner = parse_unary();
    return make_binary(BinOp::Sub, std::move(zero), std::move(inner));
}

auto Parser::parse_product() -> std::unique_ptr<Expr> {
    auto lhs = parse_unary();
    while (current.kind == TokenKind::Star ||
           current.kind == TokenKind::Slash ||
           current.kind == TokenKind::Percent) {
        const auto op = current.kind == TokenKind::Star    ? BinOp::Mul
                        : current.kind == TokenKind::Slash ? BinOp::Div
                                                           : BinOp::Mod;
        advance();
        auto rhs = parse_unary();
        lhs = make_binary(op, std::move(lhs), std::move(rhs));
    }
    return lhs;
}

auto Parser::parse_sum() -> std::unique_ptr<Expr> {
    auto lhs = parse_product();
    while (current.kind == TokenKind::Plus ||
           current.kind == TokenKind::Minus) {
        const auto op =
            current.kind == TokenKind::Plus ? BinOp::Add : BinOp::Sub;
        advance();
        auto rhs = parse_product();
        lhs = make_binary(op, std::move(lhs), std::move(rhs));
    }
    return lhs;
}

auto Parser::parse_comparison() -> std::unique_ptr<Expr> {
    auto lhs = parse_sum();
    static constexpr std::array<std::pair<TokenKind, BinOp>, 6> kOps = {{
        {TokenKind::EqEq, BinOp::Eq},
        {TokenKind::NotEq, BinOp::NotEq},
        {TokenKind::LessEq, BinOp::LtEq},
        {TokenKind::GreaterEq, BinOp::GtEq},
        {TokenKind::Less, BinOp::Lt},
        {TokenKind::Greater, BinOp::Gt},
    }};
    for (const auto &[kind, op] : kOps) {
        if (!match(kind)) continue;
        auto rhs = parse_sum();
        return make_binary(op, std::move(lhs), std::move(rhs));
    }
    return lhs;
}

auto Parser::parse_logic_and() -> std::unique_ptr<Expr> {
    auto lhs = parse_comparison();
    while (match(TokenKind::Ampersand)) {
        auto rhs = parse_comparison();
        lhs = make_binary(BinOp::And, std::move(lhs), std::move(rhs));
    }
    return lhs;
}

auto Parser::parse_logic_or() -> std::unique_ptr<Expr> {
    auto lhs = parse_logic_and();
    while (match(TokenKind::Or)) {
        auto rhs = parse_logic_and();
        lhs = make_binary(BinOp::Or, std::move(lhs), std::move(rhs));
    }
    return lhs;
}

auto Parser::parse_ternary() -> std::unique_ptr<Expr> {
    auto cond = parse_logic_or();
    if (!match(TokenKind::Question)) return cond;
    auto then_expr = parse_ternary();
    expect(TokenKind::Colon, "':'");
    auto else_expr = parse_ternary();

    auto expr = std::make_unique<Expr>();
    expr->kind = Expr::Kind::Ternary;
    expr->line = cond->line;
    expr->column = cond->column;
    expr->ternary_cond = std::move(cond);
    expr->ternary_then = std::move(then_expr);
    expr->ternary_else = std::move(else_expr);
    return expr;
}

auto Parser::parse_array_literal() -> std::vector<std::unique_ptr<Expr>> {
    std::vector<std::unique_ptr<Expr>> elements;
    expect(TokenKind::LBracket, "'['");
    if (current.kind != TokenKind::RBracket) {
        elements.push_back(parse_ternary());
        while (match(TokenKind::Comma)) elements.push_back(parse_ternary());
    }
    expect(TokenKind::RBracket, "']'");
    return elements;
}

auto Parser::parse_block() -> Block {
    Block block;
    block.line = current.line;
    block.column = current.column;
    expect(TokenKind::LBrace, "'{'");
    while (current.kind != TokenKind::RBrace) {
        Param param;
        param.is_const = match(TokenKind::KwConst);
        param.name = expect(TokenKind::Ident, "a field name").lexeme;
        expect(TokenKind::Colon, "':'");
        param.value = parse_ternary();
        block.params.push_back(std::move(param));
        if (current.kind == TokenKind::RBrace) break;
        if (current.kind == TokenKind::Comma)
            fail("fields are separated by ';', not ','");
        expect(TokenKind::Semicolon, "';' or '}'");
    }
    expect(TokenKind::RBrace, "'}'");
    return block;
}

auto Parser::parse_argument() -> Argument {
    Argument arg;
    arg.line = current.line;
    arg.column = current.column;

    if (current.kind == TokenKind::Number || current.kind == TokenKind::Minus ||
        current.kind == TokenKind::String ||
        current.kind == TokenKind::KwNull) {
        arg.value = parse_ternary();
        return arg;
    }

    arg.value = try_parse_value_argument();
    if (!arg.value) {
        arg.comp = std::make_unique<CompExpr>(parse_composition());
        return arg;
    }
    if (arg.value->kind == Expr::Kind::Ident) {
        Term ref;
        ref.kind = Term::Kind::VarRef;
        ref.var_name = arg.value->ident_name;
        ref.line = arg.value->line;
        ref.column = arg.value->column;
        arg.comp = wrap_as_comp_expr(std::move(ref));
    }
    return arg;
}

auto Parser::try_parse_value_argument() -> std::unique_ptr<Expr> {
    const auto saved_tokenizer = tokenizer;
    const auto saved_token = current;
    std::unique_ptr<Expr> value;
    try {
        value = parse_ternary();
    } catch (const ParseException &) { value = nullptr; }
    if (value && (current.kind == TokenKind::Semicolon ||
                  current.kind == TokenKind::RParen))
        return value;
    tokenizer = saved_tokenizer;
    current = saved_token;
    return nullptr;
}

auto Parser::parse_atom() -> Term {
    Term term;
    term.line = current.line;
    term.column = current.column;

    if (match(TokenKind::LParen)) {
        auto inner = parse_composition();
        expect(TokenKind::RParen, "')'");
        if (inner.terms.size() == 1) return std::move(inner.terms.front());
        term.kind = Term::Kind::Fork;
        term.branches.push_back(std::make_unique<CompExpr>(std::move(inner)));
        return term;
    }
    if (current.kind == TokenKind::LBrace) {
        term.kind = Term::Kind::BlockLit;
        term.block_lit = parse_block();
        return term;
    }
    if (current.kind == TokenKind::KwChoose)
        fail("'choose' was replaced by 'if <predicate> then <a> else <b> end'");
    if (match(TokenKind::KwIf)) {
        term.kind = Term::Kind::If;
        term.pipe_expr = parse_ternary();
        expect(TokenKind::KwThen, "'then'");
        term.branches.push_back(
            std::make_unique<CompExpr>(parse_composition()));
        expect(TokenKind::KwElse, "'else'");
        term.branches.push_back(
            std::make_unique<CompExpr>(parse_composition()));
        expect(TokenKind::KwEnd, "'end'");
        return term;
    }
    if (match(TokenKind::KwEmit)) {
        term.kind = Term::Kind::Emit;
        term.rhs_name = expect(TokenKind::String, "a signal name").lexeme;
        term.block_lit = parse_block();
        return term;
    }

    term.var_name = expect(TokenKind::Ident, "a note or composition").lexeme;
    if (current.kind != TokenKind::LParen || !current.glued) {
        term.kind = Term::Kind::VarRef;
        return term;
    }

    term.kind = Term::Kind::Call;
    advance();
    term.args.push_back(parse_argument());
    while (match(TokenKind::Semicolon)) term.args.push_back(parse_argument());
    if (current.kind != TokenKind::RParen)
        fail("expected ';' or ')' after an argument; arguments are separated "
             "by ';' because ',' lowers a note by an octave");
    advance();
    return term;
}

auto Parser::parse_postfix() -> Term {
    auto term = parse_atom();
    for (;;) {
        if (match(TokenKind::Tick)) {
            term = shift_octave(std::move(term), true);
        } else if (match(TokenKind::Comma)) {
            term = shift_octave(std::move(term), false);
        } else if (match(TokenKind::Bang)) {
            auto value = parse_ternary();
            term = make_block_join(std::move(term), "dur", std::move(value));
        } else if (match(TokenKind::At)) {
            Term join;
            join.kind = Term::Kind::AtomicJoin;
            join.line = term.line;
            join.column = term.column;
            join.lhs_expr = wrap_as_comp_expr(std::move(term));
            if (current.kind == TokenKind::LBrace) {
                join.rhs_is_block = true;
                join.rhs_block = parse_block();
            } else {
                join.rhs_name =
                    expect(TokenKind::Ident, "'{' or a name after '@'").lexeme;
            }
            term = std::move(join);
        } else {
            return term;
        }
    }
}

auto Parser::parse_parallel() -> Term {
    auto first = parse_postfix();
    if (current.kind != TokenKind::BarBar) return first;
    Term fork;
    fork.kind = Term::Kind::Fork;
    fork.line = first.line;
    fork.column = first.column;
    fork.branches.push_back(wrap_as_comp_expr(std::move(first)));
    while (match(TokenKind::BarBar))
        fork.branches.push_back(wrap_as_comp_expr(parse_postfix()));
    return fork;
}

auto Parser::parse_pipe(CompExpr lhs) -> Term {
    expect(TokenKind::Pipe, "'|>'");
    Term pipe;
    pipe.kind = Term::Kind::Pipe;
    pipe.line = lhs.terms.front().line;
    pipe.column = lhs.terms.front().column;
    pipe.lhs_expr = std::make_unique<CompExpr>(std::move(lhs));

    if (match(TokenKind::KwReverse)) {
        pipe.pipe_op = Term::PipeOp::Reverse;
        return pipe;
    }
    if (match(TokenKind::KwListen)) {
        pipe.pipe_op = Term::PipeOp::Listen;
        pipe.rhs_name = expect(TokenKind::String, "a signal name").lexeme;
        return pipe;
    }
    if (match(TokenKind::KwSkip))
        pipe.pipe_op = Term::PipeOp::Skip;
    else if (match(TokenKind::KwRepeat))
        pipe.pipe_op = Term::PipeOp::Repeat;
    else if (current.kind == TokenKind::Ident && current.lexeme == "fit") {
        advance();
        pipe.pipe_op = Term::PipeOp::Fit;
    } else if (current.kind == TokenKind::Ident && current.lexeme == "tempo") {
        advance();
        pipe.pipe_op = Term::PipeOp::Tempo;
    } else
        fail("expected 'reverse', 'repeat', 'skip', 'fit', 'tempo' or "
             "'listen' after '|>'");
    pipe.pipe_expr = parse_ternary();
    return pipe;
}

auto Parser::parse_composition() -> CompExpr {
    CompExpr comp;
    comp.terms.push_back(parse_parallel());
    for (;;) {
        if (match(TokenKind::Tilde)) {
            if (!starts_term()) fail("expected a note after '~'");
            comp.terms.back().legato_after = true;
        }
        if (current.kind == TokenKind::Pipe) {
            auto pipe = parse_pipe(std::move(comp));
            comp = CompExpr{};
            comp.terms.push_back(std::move(pipe));
        } else if (starts_term()) {
            comp.terms.push_back(parse_parallel());
        } else {
            if (current.kind == TokenKind::Ampersand)
                fail("'&' is only logical AND; use '||' to play in parallel");
            return comp;
        }
    }
}

auto Parser::parse_var_decl() -> VarDecl {
    VarDecl decl;
    decl.line = current.line;
    decl.column = current.column;
    if (current.kind == TokenKind::KwChoose)
        fail("'choose' is reserved; it was replaced by 'if'");
    decl.name = expect(TokenKind::Ident, "a declaration or 'play'").lexeme;

    if (match(TokenKind::LParen)) {
        do {
            const auto param = expect(TokenKind::Ident, "a parameter name");
            if (std::ranges::find(decl.params, param.lexeme) !=
                decl.params.end())
                throw ParseException("duplicate parameter '" + param.lexeme +
                                         "'",
                                     param.line, param.column);
            decl.params.push_back(param.lexeme);
        } while (match(TokenKind::Semicolon));
        if (current.kind == TokenKind::Comma)
            fail("parameters are separated by ';', not ','");
        expect(TokenKind::RParen, "')'");
    }
    expect(TokenKind::Equals, "'='");

    if (current.kind == TokenKind::LBracket) {
        if (!decl.params.empty()) fail("a scale cannot take parameters");
        decl.kind = VarDecl::Kind::ScaleDef;
        decl.scale = parse_array_literal();
        end_statement();
        return decl;
    }

    if (current.kind == TokenKind::LBrace && decl.params.empty()) {
        const auto saved_tokenizer = tokenizer;
        const auto saved_token = current;
        auto block = parse_block();
        if (current.kind == TokenKind::Semicolon ||
            current.kind == TokenKind::Eof) {
            decl.kind = VarDecl::Kind::BlockDef;
            decl.block = std::move(block);
            end_statement();
            return decl;
        }
        tokenizer = saved_tokenizer;
        current = saved_token;
    }

    decl.kind = VarDecl::Kind::CompDef;
    decl.comp = parse_composition();
    end_statement();
    return decl;
}

auto Parser::parse_play_stmt() -> PlayStmt {
    PlayStmt stmt;
    stmt.line = current.line;
    stmt.column = current.column;
    expect(TokenKind::KwPlay, "'play'");
    stmt.machines.push_back(parse_composition());
    end_statement();
    return stmt;
}

void Parser::parse_statement(Program &program) {
    if (current.kind == TokenKind::KwPlay) {
        program.plays.push_back(parse_play_stmt());
        return;
    }
    if (starts_setting("tempo")) {
        if (program.tempo) fail("the score's tempo is already set");
        advance();
        auto tempo = parse_ternary();
        end_statement();
        program.tempo = std::move(tempo);
        return;
    }
    if (starts_setting("seed")) {
        if (program.seed) fail("the score's seed is already set");
        advance();
        const auto tok = expect(TokenKind::Number, "a whole number");
        constexpr size_t kMaxDigits = 15;
        if (tok.lexeme.size() > kMaxDigits ||
            tok.lexeme.find('.') != std::string::npos)
            throw ParseException("'seed' takes a whole number of at most 15 "
                                 "digits",
                                 tok.line, tok.column);
        end_statement();
        program.seed = std::stoull(tok.lexeme);
        return;
    }
    program.decls.push_back(parse_var_decl());
}

auto Parser::parse() -> Program {
    Program program;
    while (current.kind != TokenKind::Eof) {
        try {
            parse_statement(program);
        } catch (const ParseException &e) {
            found_errors.push_back(e);
            synchronize();
        }
    }
    return program;
}
