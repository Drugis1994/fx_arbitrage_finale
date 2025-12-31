#include "balance_poller.h"

// Global instance - initialized by Run.cpp, used by order handlers
BalancePoller* g_balance_poller = nullptr;
