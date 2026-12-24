#include <algorithm>
#include <bit>
#include <cmath>
#include <numbers>

using v2df = double __attribute__((vector_size(16)));
using v2di = long long __attribute__((vector_size(16)));

namespace {

[[clang::always_inline]] auto fast_round(double x) -> double {
    return __builtin_trunc(x + (x >= 0.0 ? 0.5 : -0.5));
}

[[clang::always_inline]] auto fast_round_x2(v2df x) -> v2df {
    const v2di neg_mask = x < 0.0;
    const v2df half =
        0.5 - __builtin_convertvector(neg_mask & v2di{1, 1}, v2df);
    return __builtin_elementwise_trunc(x + half);
}

constexpr auto HALF_PI = std::numbers::pi / 2.0;
constexpr auto TWO_PI = std::numbers::pi * 2.0;
constexpr auto INV_TWO_PI = 1.0 / TWO_PI;

constexpr auto SIN_K1 = -0.10132115932809633325;
constexpr auto SIN_K3 = 0.0066207573105392506452;
constexpr auto SIN_K5 = -0.00017340570931388484812;
constexpr auto SIN_K7 = 0.0000024940488157234983694;
constexpr auto SIN_K9 = -0.000000020042233402464272374;

[[clang::always_inline]] auto sin_core(double x) -> double {
    const auto x2 = x * x;
    auto p = SIN_K9;
    p = (p * x2) + SIN_K7;
    p = (p * x2) + SIN_K5;
    p = (p * x2) + SIN_K3;
    p = (p * x2) + SIN_K1;

    return (x - std::numbers::pi) * (x + std::numbers::pi) * p * x;
}

[[clang::always_inline]] auto sin_core_x2(v2df x) -> v2df {
    const v2df x2 = x * x;
    v2df p = v2df{SIN_K9, SIN_K9};
    p = (p * x2) + v2df{SIN_K7, SIN_K7};
    p = (p * x2) + v2df{SIN_K5, SIN_K5};
    p = (p * x2) + v2df{SIN_K3, SIN_K3};
    p = (p * x2) + v2df{SIN_K1, SIN_K1};

    return (x - std::numbers::pi) * (x + std::numbers::pi) * p * x;
}

} // namespace

extern "C" {
auto wasmwasm_sin(double x) -> double {
    const auto q = fast_round(x * INV_TWO_PI);
    x -= q * TWO_PI;
    return sin_core(x);
}

auto wasmwasm_cos(double x) -> double {
    auto y = x + HALF_PI;
    const auto q = fast_round(y * INV_TWO_PI);
    y -= q * TWO_PI;
    return sin_core(y);
}

auto wasmwasm_tan(double x) -> double {
    return wasmwasm_sin(x) / wasmwasm_cos(x);
}

auto wasmwasm_sin_x2(v2df x) -> v2df {
    const auto q = fast_round_x2(x * INV_TWO_PI);
    x -= q * TWO_PI;
    return sin_core_x2(x);
}

auto wasmwasm_cos_x2(v2df x) -> v2df {
    v2df y = x + HALF_PI;
    const auto q = fast_round_x2(y * INV_TWO_PI);
    y -= q * TWO_PI;
    return sin_core_x2(y);
}

auto wasmwasm_sincos_x2(v2df x) -> v2df {
    const v2df sin_result = wasmwasm_sin_x2(x);
    const v2df cos_result = wasmwasm_cos_x2(x);
    return v2df{sin_result[0], cos_result[1]};
}

[[clang::always_inline]] auto vec_min(v2df a, v2df b) -> v2df {
    const v2di mask = a < b;
    const v2di bits = (mask & __builtin_bit_cast(v2di, a)) |
                      (~mask & __builtin_bit_cast(v2di, b));
    return __builtin_bit_cast(v2df, bits);
}

[[clang::always_inline]] auto vec_max(v2df a, v2df b) -> v2df {
    const v2di mask = a > b;
    const v2di bits = (mask & __builtin_bit_cast(v2di, a)) |
                      (~mask & __builtin_bit_cast(v2di, b));
    return __builtin_bit_cast(v2df, bits);
}

auto wasmwasm_clip_x2(v2df x) -> v2df {
    return vec_min(vec_max(x, v2df{-1.0, -1.0}), v2df{1.0, 1.0});
}

auto wasmwasm_min_x2(v2df a, v2df b) -> v2df { return vec_min(a, b); }

auto wasmwasm_max_x2(v2df a, v2df b) -> v2df { return vec_max(a, b); }

auto wasmwasm_sign(double x) -> double {
    if (x >= 0) return 1.0;
    return -1.0;
}

auto wasmwasm_fract(double x) -> double { return x - std::trunc(x); }

auto wasmwasm_clip(double x) -> double {
    return std::min(std::max(x, -1.0), 1.0);
}

auto wasmwasm_exp(double x) -> double {
    const auto c = std::min(std::max(x, -708.0), 709.0);
    const auto n = std::floor((c * std::numbers::log2e) + 0.5);
    const auto r = c - (n * std::numbers::ln2);
    const auto p4 = (1.0 / 24.0) + (r * (1.0 / 120.0));
    const auto p3 = (1.0 / 6.0) + (r * p4);
    const auto p2 = 0.5 + (r * p3);
    const auto p = 1.0 + (r * (1.0 + (r * p2)));
    return p * std::bit_cast<double>((static_cast<long long>(n) + 1023) << 52);
}

namespace {

[[clang::always_inline]] auto next_u01() -> double {
    static unsigned long long random_state = __builtin_readcyclecounter();
    random_state += 0x9e3779b97f4a7c15ULL;
    unsigned long long s = random_state;
    s ^= s >> 30;
    s *= 0xbf58476d1ce4e5b9ULL;
    s ^= s >> 27;
    s *= 0x94d049bb133111ebULL;
    s ^= s >> 31;
    return std::bit_cast<double>((s >> 12) | 0x3FF0000000000000ULL) - 1.0;
}

[[clang::always_inline]] auto next_u01_x2() -> v2df {
    return v2df{next_u01(), next_u01()};
}

} // namespace

auto wasmwasm_uniform(double lower, double upper) -> double {
    return lower + (next_u01() * (upper - lower));
}

auto wasmwasm_gaussian(double mean, double std) -> double {
    const auto u = next_u01() + next_u01() + next_u01() + next_u01();
    return mean + (std * (u - 2.0) * std::numbers::sqrt3);
}

auto wasmwasm_uniform_x2(v2df lower, v2df upper) -> v2df {
    return lower + (next_u01_x2() * (upper - lower));
}

auto wasmwasm_gaussian_x2(v2df mean, v2df std) -> v2df {
    const v2df u =
        next_u01_x2() + next_u01_x2() + next_u01_x2() + next_u01_x2();
    return mean + (std * (u - 2.0) * std::numbers::sqrt3);
}

auto wasmwasm_floor(double x) -> double { return __builtin_floor(x); }

auto wasmwasm_ceil(double x) -> double { return __builtin_ceil(x); }

auto wasmwasm_sqrt(double x) -> double { return __builtin_sqrt(x); }

auto wasmwasm_round(double x) -> double { return fast_round(x); }

auto wasmwasm_log(double x) -> double {
    const auto bits_in = std::bit_cast<unsigned long long>(x);
    const auto e = static_cast<int>((bits_in >> 52) & 0x7FF) - 1023;
    const auto m = std::bit_cast<double>((bits_in & 0x000FFFFFFFFFFFFFULL) |
                                         (1023ULL << 52));
    const auto t = (m - 1.0) / (m + 1.0);
    const auto t2 = t * t;
    const auto p = 1.0 / 9.0;
    const auto p7 = (1.0 / 7.0) + (t2 * p);
    const auto p5 = (1.0 / 5.0) + (t2 * p7);
    const auto p3 = (1.0 / 3.0) + (t2 * p5);
    const auto log_m = 2.0 * t * (1.0 + (t2 * p3));
    return log_m + (static_cast<double>(e) * std::numbers::ln2);
}

auto wasmwasm_pow(double base, double exp) -> double {
    return wasmwasm_exp(exp * wasmwasm_log(base));
}

auto wasmwasm_abs(double x) -> double { return x < 0.0 ? -x : x; }

auto wasmwasm_tanh(double x) -> double {
    const auto e = wasmwasm_exp(2.0 * x);
    return (e - 1.0) / (e + 1.0);
}

auto wasmwasm_min(double a, double b) -> double { return a < b ? a : b; }

auto wasmwasm_max(double a, double b) -> double { return a > b ? a : b; }
}
