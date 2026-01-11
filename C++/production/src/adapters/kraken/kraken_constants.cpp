#include "kraken_constants.h"

namespace adapter::kraken {

std::string_view ws_url(bool is_private, bool use_beta) {
    if (use_beta) {
        return is_private ? kWsPrivateV2Beta : kWsPublicV2Beta;
    }
    return is_private ? kWsPrivateV2 : kWsPublicV2;
}

} // namespace adapter::kraken
