#pragma once

#include "auth.hpp"
#include <crow.h>
#include <cstdint>
#include <string>
#include <string_view>

struct JwtAuth : crow::ILocalMiddleware {
    struct context {
        std::int64_t user_id{};
    };

    void before_handle(crow::request &req, crow::response &res, context &ctx) {
        constexpr std::string_view SCHEME = "Bearer ";
        const std::string &header = req.get_header_value("Authorization");
        if (!header.starts_with(SCHEME)) {
            res.code = 401;
            res.end("missing bearer token");
            return;
        }

        const auto user_id = auth::verify_token(header.substr(SCHEME.size()));
        if (!user_id) {
            res.code = 401;
            res.end("invalid or expired token");
            return;
        }

        ctx.user_id = *user_id;
    }

    void after_handle(crow::request & /*request*/,
                      crow::response & /*response*/, context & /*context*/) {}
};
