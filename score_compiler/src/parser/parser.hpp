#pragma once

#include "ast/ast.hpp"
#include "tokenizer.hpp"
#include <stdexcept>
#include <string>
#include <vector>

class ParseException : public std::runtime_error {
  public:
    ParseException(const std::string &msg, size_t line, size_t col)
        : std::runtime_error(msg), line(line), col(col) {}

    size_t line;
    size_t col;
};

class Parser {
    Tokenizer tokenizer;
    Token current;
    std::vector<ParseException> found_errors;

    void advance();
    [[nodiscard]] auto peek() const -> Token;
    [[nodiscard]] auto match(TokenKind kind) -> bool;
    auto expect(TokenKind kind, const std::string &what) -> Token;
    [[noreturn]] void fail(const std::string &msg) const;
    void end_statement();
    [[nodiscard]] auto starts_term() const -> bool;
    [[nodiscard]] auto starts_setting(const std::string &name) const -> bool;
    [[nodiscard]] auto starts_statement() const -> bool;
    void synchronize();

    [[nodiscard]] auto parse_ternary() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_logic_or() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_logic_and() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_comparison() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_sum() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_product() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_unary() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_power() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_primary() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_array_literal()
        -> std::vector<std::unique_ptr<Expr>>;

    [[nodiscard]] auto parse_block() -> Block;
    [[nodiscard]] auto parse_argument() -> Argument;
    [[nodiscard]] auto try_parse_value_argument() -> std::unique_ptr<Expr>;
    [[nodiscard]] auto parse_atom() -> Term;
    [[nodiscard]] auto parse_postfix() -> Term;
    [[nodiscard]] auto parse_parallel() -> Term;
    [[nodiscard]] auto parse_pipe(CompExpr lhs) -> Term;
    [[nodiscard]] auto parse_composition() -> CompExpr;

    void parse_statement(Program &program);
    [[nodiscard]] auto parse_var_decl() -> VarDecl;
    [[nodiscard]] auto parse_play_stmt() -> PlayStmt;

  public:
    explicit Parser(Tokenizer tokenizer);

    auto parse() -> Program;
    [[nodiscard]] auto errors() const -> const std::vector<ParseException> & {
        return found_errors;
    }
};
