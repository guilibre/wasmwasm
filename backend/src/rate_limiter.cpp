#include "rate_limiter.hpp"

RateLimiter::RateLimiter(std::size_t max_attempts, Clock::duration duration)
    : max_attempts_{max_attempts}, duration_{duration} {}

auto RateLimiter::allow(const std::string &key) -> bool {
    const std::scoped_lock lock{mutex_};
    const auto now = Clock::now();

    std::erase_if(windows_, [&](const auto &entry) {
        return now - entry.second.start >= duration_;
    });

    auto &window =
        windows_.try_emplace(key, Window{.start = now}).first->second;
    if (window.attempts >= max_attempts_) return false;
    ++window.attempts;
    return true;
}
