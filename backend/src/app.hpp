#pragma once

#include "cors_middleware.hpp"
#include "jwt_middleware.hpp"
#include <crow.h>

using App = crow::App<CorsAuth, JwtAuth>;
