#include "db.hpp"

#include <crow/logging.h>
#include <cstdlib>
#include <stdexcept>
#include <utility>

namespace db {

namespace {

auto getenv_required(const char *name) -> std::string {
    const auto *value = std::getenv(name);
    if (value == nullptr) {
        throw std::runtime_error(std::string{"missing environment variable "} +
                                 name);
    }
    return value;
}

using EnvPtr = std::unique_ptr<oracle::occi::Environment,
                               void (*)(oracle::occi::Environment *)>;
using PoolPtr = std::unique_ptr<
    oracle::occi::StatelessConnectionPool,
    std::function<void(oracle::occi::StatelessConnectionPool *)>>;

constexpr unsigned int MAX_CONNECTIONS = 10;
constexpr unsigned int IDLE_TIMEOUT_SECONDS = 300;

void discard(oracle::occi::StatelessConnectionPool *pool,
             oracle::occi::Connection *conn) {
    try {
        pool->terminateConnection(conn);
    } catch (const std::exception &ex) {
        CROW_LOG_ERROR << "failed to discard connection: " << ex.what();
    }
}

void release(oracle::occi::StatelessConnectionPool *pool,
             oracle::occi::Connection *conn) {
    try {
        conn->rollback();
        pool->releaseConnection(conn);
    } catch (const std::exception &ex) {
        CROW_LOG_WARNING << "failed to release connection: " << ex.what();
        discard(pool, conn);
    }
}

class Pool {
    EnvPtr env_;
    PoolPtr pool_;

    Pool()
        : env_{oracle::occi::Environment::createEnvironment(
                   "AL32UTF8", "AL32UTF8",
                   oracle::occi::Environment::THREADED_MUTEXED),
               oracle::occi::Environment::terminateEnvironment} {
        auto *raw_env = env_.get();
        pool_ = PoolPtr{
            raw_env->createStatelessConnectionPool(
                getenv_required("DB_USER"), getenv_required("DB_PASSWORD"),
                getenv_required("DB_CONNECT_STRING"), MAX_CONNECTIONS, 1, 1,
                oracle::occi::StatelessConnectionPool::HOMOGENEOUS),
            [raw_env](oracle::occi::StatelessConnectionPool *pool) {
                raw_env->terminateStatelessConnectionPool(pool);
            }};
        pool_->setBusyOption(oracle::occi::StatelessConnectionPool::WAIT);
        pool_->setTimeOut(IDLE_TIMEOUT_SECONDS);
    }

  public:
    static auto instance() -> Pool & {
        static Pool pool;
        return pool;
    }

    auto acquire() -> ConnPtr {
        auto *raw_pool = pool_.get();
        return ConnPtr{raw_pool->getConnection(std::string{}),
                       [raw_pool](oracle::occi::Connection *conn) {
                           release(raw_pool, conn);
                       }};
    }
};

} // namespace

Connection::Connection() : conn_{Pool::instance().acquire()} {}

auto Connection::conn() -> oracle::occi::Connection * { return conn_.get(); }

auto Connection::statement(const std::string &sql) -> StmtPtr {
    auto *raw_conn = conn_.get();
    return StmtPtr{raw_conn->createStatement(sql),
                   [raw_conn](oracle::occi::Statement *s) {
                       raw_conn->terminateStatement(s);
                   }};
}

TemporaryClob::TemporaryClob(Connection &connection, std::string content)
    : connection_{connection} {
    auto stmt = connection_.statement(
        "DECLARE target CLOB; BEGIN "
        "DBMS_LOB.CREATETEMPORARY(target, TRUE, DBMS_LOB.SESSION); "
        ":1 := target; END;");
    stmt->registerOutParam(1, oracle::occi::OCCICLOB);
    stmt->executeUpdate();
    clob_ = stmt->getClob(1);

    auto text = std::move(content);
    auto *stream = clob_.getStream(1, 0);
    stream->writeLastBuffer(text.data(),
                            static_cast<unsigned int>(text.size()));
    clob_.closeStream(stream);
}

TemporaryClob::~TemporaryClob() {
    try {
        auto stmt =
            connection_.statement("BEGIN DBMS_LOB.FREETEMPORARY(:1); END;");
        stmt->setClob(1, clob_);
        stmt->executeUpdate();
    } catch (const std::exception &ex) {
        CROW_LOG_WARNING << "failed to free temporary clob: " << ex.what();
    }
}

auto TemporaryClob::get() const -> const oracle::occi::Clob & { return clob_; }

auto query(StmtPtr &stmt) -> ResultSetPtr {
    auto *raw_stmt = stmt.get();
    return ResultSetPtr{raw_stmt->executeQuery(),
                        [raw_stmt](oracle::occi::ResultSet *rs) {
                            raw_stmt->closeResultSet(rs);
                        }};
}

} // namespace db
