#pragma once

#include <functional>
#include <memory>
#include <occi.h>
#include <string>

namespace db {

using ConnPtr =
    std::unique_ptr<oracle::occi::Connection,
                    std::function<void(oracle::occi::Connection *)>>;
using StmtPtr = std::unique_ptr<oracle::occi::Statement,
                                std::function<void(oracle::occi::Statement *)>>;
using ResultSetPtr =
    std::unique_ptr<oracle::occi::ResultSet,
                    std::function<void(oracle::occi::ResultSet *)>>;

class Connection {
    ConnPtr conn_;

  public:
    Connection();

    [[nodiscard]] auto conn() -> oracle::occi::Connection *;
    [[nodiscard]] auto statement(const std::string &sql) -> StmtPtr;
};

class TemporaryClob {
    Connection &connection_;
    oracle::occi::Clob clob_;

  public:
    TemporaryClob(Connection &connection, std::string content);
    ~TemporaryClob();

    TemporaryClob(const TemporaryClob &) = delete;
    TemporaryClob(TemporaryClob &&) = delete;
    auto operator=(const TemporaryClob &) -> TemporaryClob & = delete;
    auto operator=(TemporaryClob &&) -> TemporaryClob & = delete;

    [[nodiscard]] auto get() const -> const oracle::occi::Clob &;
};

[[nodiscard]] auto query(StmtPtr &stmt) -> ResultSetPtr;

} // namespace db
