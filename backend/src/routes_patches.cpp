#include "routes_patches.hpp"

#include "db.hpp"
#include <algorithm>
#include <array>
#include <charconv>
#include <cstring>
#include <format>
#include <occi.h>
#include <optional>
#include <string>
#include <utility>

namespace routes {

namespace {

constexpr std::size_t MAX_PATCH_BYTES = 1024UL * 1024;
constexpr std::size_t MAX_TITLE_BYTES = 120;
constexpr std::size_t MAX_SEARCH_BYTES = 120;
constexpr std::size_t LOB_CHUNK_BYTES = 8192;
constexpr int PAGE_SIZE = 20;
constexpr int MAX_PAGE = 100000;

constexpr auto CREDIT_COLUMNS = "src.id, p.source_title, p.source_owner, "
                                "org.id, p.origin_title, p.origin_owner";
constexpr auto CREDIT_JOINS =
    "LEFT JOIN patches src ON src.id = p.source_patch_id "
    "AND src.is_public = 1 "
    "LEFT JOIN patches org ON org.id = p.origin_patch_id "
    "AND org.is_public = 1";
constexpr auto ISO_FORMAT = R"('YYYY-MM-DD"T"HH24:MI:SS"Z"')";

struct Credit {
    int id{};
    std::string title;
    std::string owner;
};

struct Lineage {
    Credit source;
    Credit origin;
};

auto has_row(oracle::occi::ResultSet *rs) -> bool {
    return rs->next() != oracle::occi::ResultSet::END_OF_FETCH;
}

auto read_clob(oracle::occi::ResultSet *rs, unsigned int index) -> std::string {
    auto clob = rs->getClob(index);
    std::string result;
    if (clob.isNull() || clob.length() == 0) return result;

    auto *stream = clob.getStream();
    std::array<char, LOB_CHUNK_BYTES> buffer{};
    auto count = stream->readBuffer(buffer.data(), buffer.size());
    while (count > 0) {
        result.append(buffer.data(), static_cast<std::size_t>(count));
        count = stream->readBuffer(buffer.data(), buffer.size());
    }
    clob.closeStream(stream);
    return result;
}

auto read_credit(oracle::occi::ResultSet *rs, unsigned int first) -> Credit {
    return {.id = rs->isNull(first) ? 0 : rs->getInt(first),
            .title = rs->getString(first + 1),
            .owner = rs->getString(first + 2)};
}

auto credit_json(oracle::occi::ResultSet *rs, unsigned int first)
    -> crow::json::wvalue {
    const auto credit = read_credit(rs, first);
    crow::json::wvalue json;
    if (credit.title.empty()) return json;
    if (credit.id == 0) {
        json["id"] = nullptr;
    } else {
        json["id"] = credit.id;
    }
    json["title"] = credit.title;
    json["owner"] = credit.owner;
    return json;
}

void bind_credit(oracle::occi::Statement *stmt, unsigned int first,
                 const Credit &credit) {
    if (credit.id == 0) {
        stmt->setNull(first, oracle::occi::OCCIINT);
    } else {
        stmt->setInt(first, credit.id);
    }
    stmt->setString(first + 1, credit.title);
    stmt->setString(first + 2, credit.owner);
}

auto resolve_lineage(db::Connection &connection, int source_id,
                     std::int64_t user_id) -> Lineage {
    auto stmt = connection.statement(
        "SELECT p.user_id, p.is_public, p.title, u.username, "
        "p.source_patch_id, p.source_title, p.source_owner, "
        "p.origin_patch_id, p.origin_title, p.origin_owner "
        "FROM patches p JOIN users u ON u.id = p.user_id WHERE p.id = :1");
    stmt->setInt(1, source_id);
    const auto rs = db::query(stmt);
    if (!has_row(rs.get())) return {};

    auto parent = Lineage{.source = read_credit(rs.get(), 5),
                          .origin = read_credit(rs.get(), 8)};
    if (rs->getInt(1) == user_id) return parent;
    if (rs->getInt(2) != 1) return {};

    return {.source = {.id = source_id,
                       .title = rs->getString(3),
                       .owner = rs->getString(4)},
            .origin = parent.origin.title.empty() ? std::move(parent.source)
                                                  : std::move(parent.origin)};
}

auto deny_non_owner(db::Connection &connection, int patch_id,
                    std::int64_t user_id) -> std::optional<crow::response> {
    auto stmt = connection.statement(
        "SELECT user_id FROM patches WHERE id = :1 FOR UPDATE");
    stmt->setInt(1, patch_id);
    const auto rs = db::query(stmt);
    if (!has_row(rs.get())) return crow::response{404, "patch not found"};
    if (rs->getInt(1) != user_id) {
        return crow::response{403, "not the owner of this patch"};
    }
    return std::nullopt;
}

auto insert_version(db::Connection &connection, int patch_id, int version,
                    const std::string &data) -> int {
    const db::TemporaryClob clob{connection, data};
    auto stmt = connection.statement(
        "INSERT INTO patch_versions (patch_id, version_number, data) "
        "VALUES (:1, :2, :3) RETURNING id INTO :4");
    stmt->setInt(1, patch_id);
    stmt->setInt(2, version);
    stmt->setClob(3, clob.get());
    stmt->registerOutParam(4, oracle::occi::OCCIINT);
    stmt->executeUpdate();
    return stmt->getInt(4);
}

auto next_version_number(db::Connection &connection, int patch_id) -> int {
    auto stmt = connection.statement(
        "SELECT NVL(MAX(version_number), 0) + 1 FROM patch_versions "
        "WHERE patch_id = :1");
    stmt->setInt(1, patch_id);
    const auto rs = db::query(stmt);
    return has_row(rs.get()) ? rs->getInt(1) : 1;
}

auto invalid_title(const std::string &title) -> bool {
    return title.empty() || title.size() > MAX_TITLE_BYTES;
}

auto handle_create(const crow::request &req, const JwtAuth::context &ctx)
    -> crow::response {
    const auto body = crow::json::load(req.body);
    if (!body || !body.has("title") || !body.has("data")) {
        return {400, "expected {title, data}"};
    }

    const std::string title = body["title"].s();
    const std::string data = body["data"].s();
    const bool is_public = body.has("is_public") && body["is_public"].b();
    const bool has_source =
        body.has("source_patch_id") &&
        body["source_patch_id"].t() == crow::json::type::Number;
    if (invalid_title(title)) { return {400, "invalid title"}; }
    if (data.empty()) { return {400, "invalid data"}; }
    if (data.size() > MAX_PATCH_BYTES) { return {413, "patch too large"}; }

    try {
        db::Connection connection;

        const auto lineage =
            has_source
                ? resolve_lineage(connection,
                                  static_cast<int>(body["source_patch_id"].i()),
                                  ctx.user_id)
                : Lineage{};

        auto insert_patch = connection.statement(
            "INSERT INTO patches (user_id, title, is_public, "
            "source_patch_id, source_title, source_owner, "
            "origin_patch_id, origin_title, origin_owner) VALUES "
            "(:1, :2, :3, :4, :5, :6, :7, :8, :9) RETURNING id INTO :10");
        insert_patch->setInt(1, static_cast<int>(ctx.user_id));
        insert_patch->setString(2, title);
        insert_patch->setInt(3, is_public ? 1 : 0);
        bind_credit(insert_patch.get(), 4, lineage.source);
        bind_credit(insert_patch.get(), 7, lineage.origin);
        insert_patch->registerOutParam(10, oracle::occi::OCCIINT);
        insert_patch->executeUpdate();
        const auto patch_id = insert_patch->getInt(10);

        const auto version_id = insert_version(connection, patch_id, 1, data);

        auto update_current = connection.statement(
            "UPDATE patches SET current_version_id = :1 WHERE id = :2");
        update_current->setInt(1, version_id);
        update_current->setInt(2, patch_id);
        update_current->executeUpdate();

        connection.conn()->commit();

        crow::json::wvalue res;
        res["id"] = patch_id;
        res["title"] = title;
        res["is_public"] = is_public;
        res["version"] = 1;
        return {201, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to create patch: " << ex.what();
        return {500, "failed to create patch"};
    }
}

auto handle_list_mine(const JwtAuth::context &ctx) -> crow::response {
    try {
        db::Connection connection;

        auto stmt = connection.statement(std::format(
            "SELECT p.id, p.title, p.is_public, pv.version_number, "
            "TO_CHAR(p.updated_at, {}), {} "
            "FROM patches p "
            "JOIN patch_versions pv ON pv.id = p.current_version_id {} "
            "WHERE p.user_id = :1 ORDER BY p.updated_at DESC, p.id DESC",
            ISO_FORMAT, CREDIT_COLUMNS, CREDIT_JOINS));
        stmt->setInt(1, static_cast<int>(ctx.user_id));
        const auto rs = db::query(stmt);

        crow::json::wvalue::list items;
        while (has_row(rs.get())) {
            crow::json::wvalue item;
            item["id"] = rs->getInt(1);
            item["title"] = rs->getString(2);
            item["is_public"] = rs->getInt(3) == 1;
            item["version"] = rs->getInt(4);
            item["updated_at"] = rs->getString(5);
            item["source"] = credit_json(rs.get(), 6);
            item["origin"] = credit_json(rs.get(), 9);
            items.push_back(std::move(item));
        }

        crow::json::wvalue res;
        res["patches"] = std::move(items);
        return {200, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to list patches: " << ex.what();
        return {500, "failed to list patches"};
    }
}

auto fetch_patch(int patch_id, std::int64_t viewer_id) -> crow::response {
    try {
        db::Connection connection;

        auto stmt = connection.statement(
            "SELECT p.title, u.username, p.is_public, "
            "pv.data "
            "FROM patches p JOIN users u ON u.id = p.user_id "
            "JOIN patch_versions pv ON pv.id = p.current_version_id "
            "WHERE p.id = :1 AND (p.is_public = 1 OR p.user_id = :2)");
        stmt->setInt(1, patch_id);
        stmt->setInt(2, static_cast<int>(viewer_id));
        const auto rs = db::query(stmt);
        if (!has_row(rs.get())) { return {404, "patch not found"}; }

        crow::json::wvalue res;
        res["id"] = patch_id;
        res["title"] = rs->getString(1);
        res["owner"] = rs->getString(2);
        res["is_public"] = rs->getInt(3) == 1;
        res["data"] = crow::json::load(read_clob(rs.get(), 4));
        return {200, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to fetch patch: " << ex.what();
        return {500, "failed to fetch patch"};
    }
}

auto handle_update(int patch_id, const crow::request &req,
                   const JwtAuth::context &ctx) -> crow::response {
    const auto body = crow::json::load(req.body);
    const auto has_data = body && body.has("data");
    const auto has_title = body && body.has("title");
    const auto has_visibility = body && body.has("is_public");
    if (!has_data && !has_title && !has_visibility) {
        return {400, "expected data, title or is_public"};
    }

    const auto data = has_data ? std::string{body["data"].s()} : std::string{};
    const auto title =
        has_title ? std::string{body["title"].s()} : std::string{};
    const auto is_public = has_visibility && body["is_public"].b();
    if (has_title && invalid_title(title)) { return {400, "invalid title"}; }
    if (has_data && data.empty()) { return {400, "invalid data"}; }
    if (data.size() > MAX_PATCH_BYTES) { return {413, "patch too large"}; }

    try {
        db::Connection connection;
        if (auto denied = deny_non_owner(connection, patch_id, ctx.user_id)) {
            return std::move(*denied);
        }

        crow::json::wvalue res;
        res["id"] = patch_id;

        auto stmt = connection.statement(
            "UPDATE patches SET "
            "current_version_id = COALESCE(:1, current_version_id), "
            "title = COALESCE(:2, title), "
            "is_public = COALESCE(:3, is_public), "
            "updated_at = SYS_EXTRACT_UTC(SYSTIMESTAMP) WHERE id = :4");
        if (has_data) {
            const auto version = next_version_number(connection, patch_id);
            stmt->setInt(1,
                         insert_version(connection, patch_id, version, data));
            res["version"] = version;
        } else {
            stmt->setNull(1, oracle::occi::OCCIINT);
        }
        stmt->setString(2, title);
        if (has_visibility) {
            stmt->setInt(3, is_public ? 1 : 0);
        } else {
            stmt->setNull(3, oracle::occi::OCCIINT);
        }
        stmt->setInt(4, patch_id);
        stmt->executeUpdate();
        connection.conn()->commit();

        return {200, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to update patch: " << ex.what();
        return {500, "failed to update patch"};
    }
}

auto handle_delete(int patch_id, const JwtAuth::context &ctx)
    -> crow::response {
    try {
        db::Connection connection;
        if (auto denied = deny_non_owner(connection, patch_id, ctx.user_id)) {
            return std::move(*denied);
        }

        auto detach_stmt = connection.statement(
            "UPDATE patches SET current_version_id = NULL WHERE id = :1");
        detach_stmt->setInt(1, patch_id);
        detach_stmt->executeUpdate();

        auto delete_stmt =
            connection.statement("DELETE FROM patches WHERE id = :1");
        delete_stmt->setInt(1, patch_id);
        delete_stmt->executeUpdate();
        connection.conn()->commit();

        return {204, ""};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to delete patch: " << ex.what();
        return {500, "failed to delete patch"};
    }
}

auto handle_list_versions(int patch_id, const JwtAuth::context &ctx)
    -> crow::response {
    try {
        db::Connection connection;
        if (auto denied = deny_non_owner(connection, patch_id, ctx.user_id)) {
            return std::move(*denied);
        }

        auto stmt = connection.statement(
            std::format("SELECT version_number, TO_CHAR(created_at, {}) "
                        "FROM patch_versions WHERE patch_id = :1 "
                        "ORDER BY version_number DESC",
                        ISO_FORMAT));
        stmt->setInt(1, patch_id);
        const auto rs = db::query(stmt);

        crow::json::wvalue::list versions;
        while (has_row(rs.get())) {
            crow::json::wvalue item;
            item["version"] = rs->getInt(1);
            item["created_at"] = rs->getString(2);
            versions.push_back(std::move(item));
        }

        crow::json::wvalue res;
        res["versions"] = std::move(versions);
        return {200, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to list patch versions: " << ex.what();
        return {500, "failed to list patch versions"};
    }
}

auto handle_get_version(int patch_id, int version_number,
                        const JwtAuth::context &ctx) -> crow::response {
    try {
        db::Connection connection;
        if (auto denied = deny_non_owner(connection, patch_id, ctx.user_id)) {
            return std::move(*denied);
        }

        auto stmt =
            connection.statement("SELECT data FROM patch_versions "
                                 "WHERE patch_id = :1 AND version_number = :2");
        stmt->setInt(1, patch_id);
        stmt->setInt(2, version_number);
        const auto rs = db::query(stmt);
        if (!has_row(rs.get())) { return {404, "version not found"}; }

        crow::json::wvalue res;
        res["version"] = version_number;
        res["data"] = crow::json::load(read_clob(rs.get(), 1));
        return {200, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to fetch patch version: " << ex.what();
        return {500, "failed to fetch patch version"};
    }
}

auto page_param(const crow::request &req) -> int {
    const auto *text = req.url_params.get("page");
    if (text == nullptr) return 1;
    int page = 1;
    std::from_chars(text, text + std::strlen(text), page);
    return std::clamp(page, 1, MAX_PAGE);
}

auto search_param(const crow::request &req) -> std::string {
    const auto *text = req.url_params.get("q");
    return text == nullptr ? std::string{} : std::string{text};
}

auto handle_list_public(const crow::request &req) -> crow::response {
    const auto page = page_param(req);
    const auto search = search_param(req);
    if (search.size() > MAX_SEARCH_BYTES) { return {400, "invalid search"}; }

    try {
        db::Connection connection;

        auto stmt = connection.statement(std::format(
            "SELECT p.id, p.title, u.username, TO_CHAR(p.updated_at, {}), {} "
            "FROM patches p JOIN users u ON u.id = p.user_id {} "
            "WHERE p.is_public = 1 AND (:1 IS NULL "
            "OR INSTR(LOWER(p.title), LOWER(:2)) > 0 "
            "OR INSTR(LOWER(u.username), LOWER(:3)) > 0) "
            "ORDER BY p.updated_at DESC, p.id DESC "
            "OFFSET :4 ROWS FETCH NEXT :5 ROWS ONLY",
            ISO_FORMAT, CREDIT_COLUMNS, CREDIT_JOINS));
        stmt->setString(1, search);
        stmt->setString(2, search);
        stmt->setString(3, search);
        stmt->setInt(4, (page - 1) * PAGE_SIZE);
        stmt->setInt(5, PAGE_SIZE + 1);
        const auto rs = db::query(stmt);

        crow::json::wvalue::list items;
        bool has_more = false;
        while (has_row(rs.get())) {
            if (items.size() == PAGE_SIZE) {
                has_more = true;
                break;
            }
            crow::json::wvalue item;
            item["id"] = rs->getInt(1);
            item["title"] = rs->getString(2);
            item["owner"] = rs->getString(3);
            item["updated_at"] = rs->getString(4);
            item["source"] = credit_json(rs.get(), 5);
            item["origin"] = credit_json(rs.get(), 8);
            items.push_back(std::move(item));
        }

        crow::json::wvalue res;
        res["patches"] = std::move(items);
        res["page"] = page;
        res["has_more"] = has_more;
        return {200, res.dump()};
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to list public patches: " << ex.what();
        return {500, "failed to list public patches"};
    }
}

} // namespace

void register_patch_routes(App &app) {
    CROW_ROUTE(app, "/patches")
        .methods(crow::HTTPMethod::Post)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(app, JwtAuth)([&app](const crow::request &req) {
            return handle_create(req, app.get_context<JwtAuth>(req));
        });

    CROW_ROUTE(app, "/patches")
        .methods(crow::HTTPMethod::Get)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(app, JwtAuth)([&app](const crow::request &req) {
            return handle_list_mine(app.get_context<JwtAuth>(req));
        });

    CROW_ROUTE(app, "/patches/<int>")
        .methods(crow::HTTPMethod::Get)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(
            app, JwtAuth)([&app](const crow::request &req, int patch_id) {
            return fetch_patch(patch_id, app.get_context<JwtAuth>(req).user_id);
        });

    CROW_ROUTE(app, "/patches/<int>")
        .methods(crow::HTTPMethod::Put)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(
            app, JwtAuth)([&app](const crow::request &req, int patch_id) {
            return handle_update(patch_id, req, app.get_context<JwtAuth>(req));
        });

    CROW_ROUTE(app, "/patches/<int>")
        .methods(crow::HTTPMethod::Delete)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(app, JwtAuth)(
            [&app](const crow::request &req, int patch_id) {
                return handle_delete(patch_id, app.get_context<JwtAuth>(req));
            });

    CROW_ROUTE(app, "/patches/<int>/versions")
        .methods(crow::HTTPMethod::Get)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(app, JwtAuth)(
            [&app](const crow::request &req, int patch_id) {
                return handle_list_versions(patch_id,
                                            app.get_context<JwtAuth>(req));
            });

    CROW_ROUTE(app, "/patches/<int>/versions/<int>")
        .methods(crow::HTTPMethod::Get)
        // NOLINTNEXTLINE
        .CROW_MIDDLEWARES(app, JwtAuth)(
            [&app](const crow::request &req, int patch_id, int version) {
                return handle_get_version(patch_id, version,
                                          app.get_context<JwtAuth>(req));
            });

    CROW_ROUTE(app, "/public/patches")
        .methods(crow::HTTPMethod::Get)(handle_list_public);

    CROW_ROUTE(app, "/public/patches/<int>")
        .methods(crow::HTTPMethod::Get)(
            [](int patch_id) { return fetch_patch(patch_id, 0); });
}

} // namespace routes
