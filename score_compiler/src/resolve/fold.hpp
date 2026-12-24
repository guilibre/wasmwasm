#pragma once

#include "ast/ast.hpp"
#include <map>
#include <optional>
#include <string>
#include <variant>

struct NullExpr {
    auto operator==(const NullExpr &) const -> bool = default;
};

struct SkipExpr {
    auto operator==(const SkipExpr &) const -> bool = default;
};

using FoldValue = std::variant<ExprValue, NullExpr, SkipExpr>;
using FoldResult = std::optional<FoldValue>;
using ParamMap = std::map<std::string, ExprValue>;

[[nodiscard]] auto fold_constant_expr(const Expr &expr) -> FoldResult;
[[nodiscard]] auto fold_expr_with_params(const Expr &expr,
                                         const ParamMap &params) -> FoldResult;

[[nodiscard]] auto reads_missing_param(const Expr &expr, const ParamMap &params)
    -> bool;

[[nodiscard]] auto to_rational(const ExprValue &value) -> Rational;
[[nodiscard]] auto make_value_expr(const ExprValue &value)
    -> std::unique_ptr<Expr>;
