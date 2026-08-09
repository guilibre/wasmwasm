#include "routes_users.hpp"

#include "auth.hpp"
#include "db.hpp"
#include "rate_limiter.hpp"
#include <chrono>
#include <cstdlib>
#include <cstring>
#include <occi.h>

namespace routes {

namespace {

constexpr std::size_t LOGIN_ATTEMPTS = 10;
constexpr std::size_t REGISTER_ATTEMPTS = 30;

auto trusts_proxy() -> bool {
    const auto *value = std::getenv("TRUST_PROXY");
    return value != nullptr && std::strcmp(value, "true") == 0;
}

auto client_ip(const crow::request &req) -> std::string {
    if (trusts_proxy()) {
        const std::string &forwarded = req.get_header_value("X-Forwarded-For");
        if (!forwarded.empty()) { return forwarded; }
    }
    return req.remote_ip_address;
}

auto session_response(int status, std::int64_t user_id,
                      const std::string &username) -> crow::response {
    crow::json::wvalue json_res;
    json_res["token"] = auth::create_token(user_id);
    json_res["user"]["id"] = user_id;
    json_res["user"]["username"] = username;
    return {status, json_res.dump()};
}

auto handle_register(const crow::request &req) -> crow::response {
    static RateLimiter limiter{REGISTER_ATTEMPTS, std::chrono::hours{1}};
    if (!limiter.allow(client_ip(req))) { return {429, "too many attempts"}; }

    const auto body = crow::json::load(req.body);
    if (!body || !body.has("username") || !body.has("password")) {
        return {400, "expected {username, password}"};
    }

    const std::string username = body["username"].s();
    const std::string password = body["password"].s();
    if (username.empty() || username.size() > 50 || password.size() < 8) {
        return {400, "invalid username or password"};
    }

    try {
        db::Connection connection;
        const auto hash = auth::hash_password(password);

        auto stmt = connection.statement(
            "INSERT INTO users (username, password_hash) VALUES (:1, :2) "
            "RETURNING id INTO :3");
        stmt->setString(1, username);
        stmt->setString(2, hash);
        stmt->registerOutParam(3, oracle::occi::OCCIINT);
        stmt->executeUpdate();
        const auto user_id = stmt->getInt(3);
        connection.conn()->commit();

        return session_response(201, user_id, username);
    } catch (const oracle::occi::SQLException &ex) {
        if (ex.getErrorCode() == 1) { return {409, "username already taken"}; }
        CROW_LOG_ERROR << "failed to register user: " << ex.what();
        return {500, "failed to register user"};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to register user: " << ex.what();
        return {500, "failed to register user"};
    }
}

auto handle_login(const crow::request &req) -> crow::response {
    static RateLimiter limiter{LOGIN_ATTEMPTS, std::chrono::minutes{1}};
    if (!limiter.allow(client_ip(req))) { return {429, "too many attempts"}; }

    const auto body = crow::json::load(req.body);
    if (!body || !body.has("username") || !body.has("password")) {
        return {400, "expected {username, password}"};
    }

    const std::string username = body["username"].s();
    const std::string password = body["password"].s();

    try {
        db::Connection connection;

        auto stmt = connection.statement(
            "SELECT id, password_hash FROM users WHERE username = :1");
        stmt->setString(1, username);
        const auto rs = db::query(stmt);

        if (rs->next() == oracle::occi::ResultSet::END_OF_FETCH) {
            return {401, "invalid credentials"};
        }

        const auto user_id = rs->getInt(1);
        const auto password_hash = rs->getString(2);
        if (!auth::verify_password(password, password_hash)) {
            return {401, "invalid credentials"};
        }

        return session_response(200, user_id, username);
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to log in: " << ex.what();
        return {500, "failed to log in"};
    }
}

auto handle_me(std::int64_t user_id) -> crow::response {
    try {
        db::Connection connection;
        auto stmt =
            connection.statement("SELECT username FROM users WHERE id = :1");
        stmt->setInt(1, static_cast<int>(user_id));
        const auto rs = db::query(stmt);

        if (rs->next() == oracle::occi::ResultSet::END_OF_FETCH) {
            return {401, "invalid session"};
        }

        crow::json::wvalue json_res;
        json_res["id"] = user_id;
        json_res["username"] = rs->getString(1);
        return {200, json_res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to fetch current user: " << ex.what();
        return {500, "failed to fetch current user"};
    }
}

} // namespace

void register_user_routes(App &app) {
    CROW_ROUTE(app, "/register")
        .methods(crow::HTTPMethod::Post)(handle_register);

    CROW_ROUTE(app, "/login").methods(crow::HTTPMethod::Post)(handle_login);

    CROW_ROUTE(app, "/me")
        .methods(crow::HTTPMethod::Get)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(app, JwtAuth)([&app](const crow::request &req) {
            auto &ctx = app.get_context<JwtAuth>(req);
            return handle_me(ctx.user_id);
        });
}

} // namespace routes
