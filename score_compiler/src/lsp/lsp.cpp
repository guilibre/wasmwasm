#include "lsp.hpp"

#include "backend/json_writer.hpp"
#include "diagnostics.hpp"
#include "parser/parser.hpp"
#include "parser/tokenizer.hpp"
#include "resolve/resolver.hpp"
#include <algorithm>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

namespace {

auto keyword_help() -> const std::map<std::string, std::string> & {
    static const std::map<std::string, std::string> help = {
        {"play", "play <composition>; starts a voice"},
        {"tempo", "tempo <bpm>; sets the score's tempo. "
                  "... |> tempo <bpm> sets it for one passage"},
        {"seed", "seed <n>; makes '&' and '|' draw the same results every "
                 "time"},
        {"if", "if <predicate> then <a> else <b> end: plays one of two "
               "compositions, according to the last event played"},
        {"then", "if <predicate> then <a> else <b> end"},
        {"else", "if <predicate> then <a> else <b> end"},
        {"end", "if <predicate> then <a> else <b> end"},
        {"emit", "emit \"signal\" {...}: sends fields to every 'listen' of "
                 "that signal"},
        {"const", "const <field>: no '@{...}' around it can change the field"},
        {"null", "null: removes the field"},
        {"true", "true: 1"},
        {"false", "false: 0"},
        {"reverse", "... |> reverse: plays it back to front"},
        {"repeat", "... |> repeat <n>: plays it n times"},
        {"skip", "... |> skip <n>: leaves out the first n events"},
        {"fit", "... |> fit <beats>: scales every duration so that it lasts "
                "that many beats"},
        {"listen", "... |> listen \"signal\": applies the fields last sent by "
                   "'emit'"},
    };
    return help;
}

auto operator_help() -> const std::map<std::string, std::string> & {
    static const std::map<std::string, std::string> help = {
        {"||", "a || b: plays both at the same time"},
        {"|>", "a |> op: applies op to everything before it"},
        {"~", "a ~ b: ties the last note of a to the first of b"},
        {"@", "a@{field: value}: changes the fields of every event in a"},
        {"!", "a!d: gives every event in a the duration d, in beats"},
        {"'", "a': one octave up"},
        {",", "a,: one octave down"},
        {"&", "a & b: true with probability a * b; logical AND for 0 and 1"},
        {"|", "a | b: true with probability a + b - a * b; logical OR for 0 "
              "and 1"},
    };
    return help;
}

auto read_tokens(const std::string &src) -> std::vector<Token> {
    std::vector<Token> tokens;
    Tokenizer tokenizer(src);
    while (!tokenizer.is_done()) tokens.push_back(tokenizer.next());
    return tokens;
}

auto kind_before(const std::vector<Token> &tokens, size_t index) -> TokenKind {
    return index == 0 ? TokenKind::Semicolon : tokens[index - 1].kind;
}

auto is_contextual_keyword(const std::vector<Token> &tokens, size_t index)
    -> bool {
    const auto &tok = tokens[index];
    if (tok.kind != TokenKind::Ident) return false;
    const auto before = kind_before(tokens, index);
    if (before == TokenKind::Pipe)
        return tok.lexeme == "fit" || tok.lexeme == "tempo";
    if (before != TokenKind::Semicolon ||
        (tok.lexeme != "tempo" && tok.lexeme != "seed") ||
        index + 1 >= tokens.size())
        return false;
    const auto after = tokens[index + 1].kind;
    return after == TokenKind::Number || after == TokenKind::LParen ||
           after == TokenKind::Minus;
}

auto token_class(const std::vector<Token> &tokens, size_t index)
    -> const char * {
    const auto &tok = tokens[index];
    switch (tok.kind) {
    case TokenKind::Number:
        return "number";
    case TokenKind::String:
        return "string";
    case TokenKind::KwPlay:
    case TokenKind::KwReverse:
    case TokenKind::KwRepeat:
    case TokenKind::KwIf:
    case TokenKind::KwThen:
    case TokenKind::KwElse:
    case TokenKind::KwEnd:
    case TokenKind::KwEmit:
    case TokenKind::KwListen:
    case TokenKind::KwNull:
    case TokenKind::KwConst:
    case TokenKind::KwSkip:
        return "keyword";
    case TokenKind::Ident:
        if (tok.lexeme == "true" || tok.lexeme == "false" ||
            is_contextual_keyword(tokens, index))
            return "keyword";
        if (index + 1 < tokens.size() && tokens[index + 1].glued &&
            tokens[index + 1].kind == TokenKind::LParen)
            return "function";
        return "variable";
    case TokenKind::Plus:
    case TokenKind::Minus:
    case TokenKind::Star:
    case TokenKind::Slash:
    case TokenKind::Percent:
    case TokenKind::Equals:
    case TokenKind::Colon:
    case TokenKind::Semicolon:
    case TokenKind::Ampersand:
    case TokenKind::BarBar:
    case TokenKind::At:
    case TokenKind::Tilde:
    case TokenKind::Caret:
    case TokenKind::Pipe:
    case TokenKind::Or:
    case TokenKind::Question:
    case TokenKind::EqEq:
    case TokenKind::NotEq:
    case TokenKind::Less:
    case TokenKind::Greater:
    case TokenKind::LessEq:
    case TokenKind::GreaterEq:
        return "operator";
    default:
        return nullptr;
    }
}

auto params_in_scope(const std::vector<Token> &tokens, size_t index)
    -> std::vector<std::string> {
    std::vector<std::string> params;
    size_t depth = 0;
    size_t statement = 0;
    for (size_t i = 0; i < index; ++i) {
        switch (tokens[i].kind) {
        case TokenKind::LBrace:
        case TokenKind::LParen:
            ++depth;
            break;
        case TokenKind::RBrace:
        case TokenKind::RParen:
            if (depth > 0) --depth;
            break;
        case TokenKind::Semicolon:
            if (depth > 0) break;
            statement = i + 1;
            params.clear();
            break;
        case TokenKind::Equals:
            for (size_t j = statement + 1; j < i; ++j)
                if (tokens[j].kind == TokenKind::Ident)
                    params.push_back(tokens[j].lexeme);
            break;
        default:
            break;
        }
    }
    return params;
}

auto diagnostics_to_json(const std::vector<Diagnostic> &diagnostics)
    -> std::string {
    std::string json = "[";
    for (const auto &d : diagnostics) {
        if (json.size() > 1) json += ',';
        const auto [line, col] = normalize_position(d.line, d.col);
        json += R"({"msg":)" + json_string(d.message) + R"(,"line":)" +
                std::to_string(line) + R"(,"col":)" + std::to_string(col) +
                R"(,"severity":")" + (d.is_warning ? "warning" : "error") +
                R"("})";
    }
    return json + ']';
}

auto enclosing_decl(const Program &program, size_t line, size_t col)
    -> const VarDecl * {
    const auto position = std::pair(line, col);
    auto start = std::pair<size_t, size_t>(0, 0);
    const VarDecl *result = nullptr;
    const auto consider = [&](size_t l, size_t c, const VarDecl *decl) -> void {
        if (std::pair(l, c) > position || std::pair(l, c) < start) return;
        start = {l, c};
        result = decl;
    };
    for (const auto &decl : program.decls)
        consider(decl.line, decl.column, &decl);
    for (const auto &play : program.plays)
        consider(play.line, play.column, nullptr);
    return result;
}

} // namespace

auto lsp_tokens(const std::string &src) -> std::string {
    const auto tokens = read_tokens(src);
    std::string json = "[";
    for (size_t i = 0; i < tokens.size(); ++i) {
        const auto *type = token_class(tokens, i);
        if (type == nullptr) continue;
        const auto &tok = tokens[i];
        const auto quotes = tok.kind == TokenKind::String ? 2 : 0;
        if (json.size() > 1) json += ',';
        json += R"({"line":)" + std::to_string(tok.line - 1) + R"(,"col":)" +
                std::to_string(tok.column - 1) + R"(,"len":)" +
                std::to_string(tok.lexeme.size() + quotes) + R"(,"type":")" +
                type + R"("})";
    }
    return json + ']';
}

auto lsp_diagnostics(const std::string &src) -> std::string {
    std::vector<Diagnostic> diagnostics;
    try {
        Parser parser{Tokenizer(src)};
        const auto program = parser.parse();
        for (const auto &e : parser.errors())
            diagnostics.push_back(
                Diagnostic{.message = e.what(), .line = e.line, .col = e.col});
        if (diagnostics.empty()) diagnostics = check_program(program);
    } catch (const std::exception &e) {
        diagnostics.push_back(Diagnostic{.message = e.what()});
    }
    return diagnostics_to_json(diagnostics);
}

auto lsp_completions(const std::string &src, size_t line, size_t col)
    -> std::string {
    std::string json = "[";
    std::set<std::string> seen;
    const auto emit = [&](const std::string &label, const std::string &detail,
                          const char *kind) -> void {
        if (!seen.insert(label).second) return;
        if (json.size() > 1) json += ',';
        json += R"({"label":)" + json_string(label) + R"(,"detail":)" +
                json_string(detail) + R"(,"kind":")" + kind + R"("})";
    };

    const auto tokens = read_tokens(src);
    const auto cursor = std::pair(line + 1, col + 1);
    size_t word = 0;
    std::vector<TokenKind> open;
    for (size_t i = 0; i < tokens.size(); ++i) {
        const auto &tok = tokens[i];
        if (tok.kind == TokenKind::Eof ||
            std::pair(tok.line, tok.column) >= cursor)
            break;
        word = i;
        if (tok.kind == TokenKind::LBrace || tok.kind == TokenKind::LParen)
            open.push_back(tok.kind);
        else if ((tok.kind == TokenKind::RBrace ||
                  tok.kind == TokenKind::RParen) &&
                 !open.empty())
            open.pop_back();
    }
    const auto before = kind_before(tokens, word);

    if (before == TokenKind::Pipe) {
        for (const auto *op :
             {"reverse", "repeat", "skip", "fit", "tempo", "listen"})
            emit(op, "", "keyword");
        return json + ']';
    }
    if (!open.empty() && open.back() == TokenKind::LBrace &&
        (before == TokenKind::LBrace || before == TokenKind::Semicolon ||
         before == TokenKind::KwConst)) {
        for (const auto *field :
             {"instrument", "freq", "dur", "degree", "octave", "scale"})
            emit(field, "field", "variable");
        for (size_t i = 0; i + 1 < tokens.size(); ++i)
            if (i != word && tokens[i].kind == TokenKind::Ident &&
                tokens[i + 1].kind == TokenKind::Colon)
                emit(tokens[i].lexeme, "field", "variable");
        emit("const", "", "keyword");
        return json + ']';
    }

    Parser parser{Tokenizer(src)};
    const auto program = parser.parse();
    for (const auto &name : params_in_scope(tokens, word))
        emit(name, "parameter", "variable");

    for (const auto &decl : program.decls) {
        const auto *detail = decl.kind == VarDecl::Kind::ScaleDef ? "scale"
                             : decl.kind == VarDecl::Kind::BlockDef
                                 ? "event"
                                 : "composition";
        emit(decl.name, detail,
             decl.params.empty() ? "variable" : "function");
    }
    for (const auto *keyword : {"play", "if", "then", "else", "end", "emit",
                                "null", "true", "false"})
        emit(keyword, "", "keyword");
    if (before == TokenKind::Semicolon && open.empty())
        for (const auto *keyword : {"tempo", "seed"})
            emit(keyword, "", "keyword");
    for (const auto *scale : {"chromatic", "major", "minor", "harmonic_minor",
                              "melodic_minor"})
        emit(scale, "scale", "variable");
    return json + ']';
}

auto lsp_hover(const std::string &src, size_t line, size_t col)
    -> std::string {
    const auto tokens = read_tokens(src);
    std::optional<size_t> found;
    for (size_t i = 0; i < tokens.size(); ++i) {
        const auto &tok = tokens[i];
        if (tok.kind != TokenKind::Eof && tok.line == line + 1 &&
            tok.column <= col + 1 && col + 1 < tok.column + tok.lexeme.size())
            found = i;
    }
    if (!found) return "null";
    const auto &tok = tokens[*found];
    const auto reply = [](const std::string &text) -> std::string {
        return R"({"type":)" + json_string(text) + "}";
    };
    if (tok.kind == TokenKind::String || tok.kind == TokenKind::Number)
        return "null";
    if (const auto it = operator_help().find(tok.lexeme);
        it != operator_help().end())
        return reply(it->second);
    if (tok.kind != TokenKind::Ident || tok.lexeme == "true" ||
        tok.lexeme == "false" || is_contextual_keyword(tokens, *found)) {
        const auto it = keyword_help().find(tok.lexeme);
        return it == keyword_help().end() ? "null" : reply(it->second);
    }
    if (*found + 1 < tokens.size() &&
        tokens[*found + 1].kind == TokenKind::Colon &&
        kind_before(tokens, *found) != TokenKind::Question)
        return "null";

    try {
        Parser parser{Tokenizer(src)};
        const auto program = parser.parse();
        const auto *decl = enclosing_decl(program, tok.line, tok.column);
        if (decl != nullptr && std::ranges::find(decl->params, tok.lexeme) !=
                                   decl->params.end())
            return reply(tok.lexeme + ": parameter of " + decl->name);
        const auto text = describe_declaration(program, tok.lexeme);
        return text ? reply(*text) : "null";
    } catch (const std::exception &) { return "null"; }
}
