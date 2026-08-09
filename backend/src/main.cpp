#include "app.hpp"
#include "routes_patches.hpp"
#include "routes_users.hpp"
#include <crow.h>

auto main() -> int {
    App app;

    routes::register_user_routes(app);
    routes::register_patch_routes(app);

    app.port(8080).multithreaded().run();
}
