#include "fold.hpp"

#include "ast/binop_eval.hpp"

#include <cmath>
#include <cstdint>
#include <stdexcept>
#include <string>

namespace {

auto rational_from_double(double value) -> Rational {
    constexpr int kMaxTerms = 32;
    constexpr double kMaxDenominator = 1e9;
    constexpr double kMaxFraction = 1e9;
    constexpr double kMaxMagnitude = 9e18;
    constexpr double kTolerance = 1e-13;
    if (!std::isfinite(value) || std::abs(value) > kMaxMagnitude)
        throw std::overflow_error("rational overflow");
    if (std::abs(value) > kMaxFraction)
        return Rational(static_cast<int64_t>(std::round(value)));

    const auto magnitude = std::abs(value);
    double previous_num = 1;
    double previous_den = 0;
    double num = std::floor(magnitude);
    double den = 1;
    double rest = magnitude - num;
    for (int i = 0; i < kMaxTerms && rest != 0; ++i) {
        if (std::abs(magnitude - (num / den)) <= kTolerance * magnitude) break;
        const auto inverse = 1 / rest;
        const auto term = std::floor(inverse);
        const auto next_num = (term * num) + previous_num;
        const auto next_den = (term * den) + previous_den;
        if (next_den > kMaxDenominator) break;
        previous_num = num;
        previous_den = den;
        num = next_num;
        den = next_den;
        rest = inverse - term;
    }
    const auto signed_num = value < 0 ? -num : num;
    return Rational(static_cast<int64_t>(signed_num),
                    static_cast<int64_t>(den));
}

auto fold_result_as_double(const FoldResult &result) -> std::optional<double> {
    if (!result || !std::holds_alternative<ExprValue>(*result))
        return std::nullopt;
    const auto &value = std::get<ExprValue>(*result);
    if (std::holds_alternative<std::string>(value)) return std::nullopt;
    return to_double(value);
}

auto fold(const Expr &expr, const ParamMap *params) -> FoldResult {
    switch (expr.kind) {
    case Expr::Kind::Number:
        return FoldValue{std::in_place_type<ExprValue>, expr.number_rational};
    case Expr::Kind::String:
        return FoldValue{std::in_place_type<ExprValue>, expr.string_value};
    case Expr::Kind::Null:
        return FoldValue{NullExpr{}};
    case Expr::Kind::Skip:
        return FoldValue{SkipExpr{}};
    case Expr::Kind::Ident: {
        if (params == nullptr) return std::nullopt;
        const auto it = params->find(expr.ident_name);
        if (it == params->end()) return std::nullopt;
        return FoldValue{std::in_place_type<ExprValue>, it->second};
    }
    case Expr::Kind::Binary: {
        const auto lhs = fold(*expr.lhs, params);
        const auto rhs = fold(*expr.rhs, params);
        if (!lhs || !rhs || !std::holds_alternative<ExprValue>(*lhs) ||
            !std::holds_alternative<ExprValue>(*rhs))
            return std::nullopt;
        const auto result = apply_binary_op(
            expr.op, std::get<ExprValue>(*lhs), std::get<ExprValue>(*rhs));
        if (!result) return std::nullopt;
        return FoldValue{std::in_place_type<ExprValue>, *result};
    }
    case Expr::Kind::Ternary: {
        std::optional<bool> cond;
        if (expr.ternary_cond->kind == Expr::Kind::Ident) {
            if (params != nullptr)
                cond = params->contains(expr.ternary_cond->ident_name);
        } else if (const auto value =
                       fold_result_as_double(fold(*expr.ternary_cond, params)))
            cond = *value != 0;
        if (!cond) return std::nullopt;
        return fold(*cond ? *expr.ternary_then : *expr.ternary_else, params);
    }
    case Expr::Kind::Array:
        return std::nullopt;
    }
    return std::nullopt;
}

} // namespace

auto fold_constant_expr(const Expr &expr) -> FoldResult {
    return fold(expr, nullptr);
}

auto fold_expr_with_params(const Expr &expr, const ParamMap &params)
    -> FoldResult {
    return fold(expr, &params);
}

auto reads_missing_param(const Expr &expr, const ParamMap &params) -> bool {
    switch (expr.kind) {
    case Expr::Kind::Ident:
        return !params.contains(expr.ident_name);
    case Expr::Kind::Binary:
        return reads_missing_param(*expr.lhs, params) ||
               reads_missing_param(*expr.rhs, params);
    case Expr::Kind::Ternary: {
        const auto &cond = *expr.ternary_cond;
        if (cond.kind == Expr::Kind::Ident)
            return reads_missing_param(params.contains(cond.ident_name)
                                           ? *expr.ternary_then
                                           : *expr.ternary_else,
                                       params);
        if (reads_missing_param(cond, params)) return true;
        const auto value = fold_result_as_double(fold(cond, &params));
        if (value)
            return reads_missing_param(
                *value != 0 ? *expr.ternary_then : *expr.ternary_else, params);
        return reads_missing_param(*expr.ternary_then, params) ||
               reads_missing_param(*expr.ternary_else, params);
    }
    default:
        return false;
    }
}

auto to_rational(const ExprValue &value) -> Rational {
    if (std::holds_alternative<Rational>(value))
        return std::get<Rational>(value);
    if (std::holds_alternative<double>(value))
        return rational_from_double(std::get<double>(value));
    return Rational(0);
}

auto make_value_expr(const ExprValue &value) -> std::unique_ptr<Expr> {
    auto expr = std::make_unique<Expr>();
    if (std::holds_alternative<std::string>(value)) {
        expr->kind = Expr::Kind::String;
        expr->string_value = std::get<std::string>(value);
        return expr;
    }
    expr->kind = Expr::Kind::Number;
    expr->number_rational = to_rational(value);
    expr->number = to_double(value);
    return expr;
}
