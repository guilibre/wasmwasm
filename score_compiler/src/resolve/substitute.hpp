#pragma once

#include "ast/ast.hpp"
#include <map>
#include <memory>
#include <string>
#include <unordered_map>

struct Binding {
    std::unique_ptr<Expr> value;
    std::unique_ptr<CompExpr> comp;
};

using Bindings = std::map<std::string, Binding>;
using SymbolTable = std::unordered_map<std::string, const VarDecl *>;

struct ParamUsage {
    bool as_value = false;
    bool as_composition = false;
};

[[nodiscard]] auto find_param_usage(const VarDecl &decl,
                                    const std::string &param,
                                    const SymbolTable &symbols) -> ParamUsage;

[[nodiscard]] auto clone_comp(const CompExpr &comp, const Bindings &bindings)
    -> CompExpr;
