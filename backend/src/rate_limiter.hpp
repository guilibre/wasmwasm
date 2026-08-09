#pragma once

#include <chrono>
#include <cstddef>
#include <mutex>
#include <string>
#include <unordered_map>

class RateLimiter {
    using Clock = std::chrono::steady_clock;

    struct Window {
        Clock::time_point start;
        std::size_t attempts{};
    };

    std::size_t max_attempts_;
    Clock::duration duration_;
    std::mutex mutex_;
    std::unordered_map<std::string, Window> windows_;

  public:
    RateLimiter(std::size_t max_attempts, Clock::duration duration);

    [[nodiscard]] auto allow(const std::string &key) -> bool;
};
