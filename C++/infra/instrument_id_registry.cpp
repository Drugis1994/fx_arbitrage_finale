#include "instrument_id_registry.h"
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <assert.h>

// Simple FNV-1a hash (fast, good distribution)
static uint64_t hash_string(const char *str) {
    uint64_t hash = 14695981039346656037ULL;  // FNV offset basis
    while (*str) {
        hash ^= (uint64_t)(unsigned char)(*str++);
        hash *= 1099511628211ULL;  // FNV prime
    }
    return hash;
}

// Hash table entry (open addressing with linear probing)
typedef struct {
    char *instrument;          // Owned string (NULL = empty slot)
    instrument_id_t id;        // Assigned ID
    uint64_t hash;             // Cached hash (avoid recomputation)
} hash_entry_t;

struct instrument_id_registry {
    // Hash table for string → ID (open addressing)
    hash_entry_t *hash_table;
    size_t hash_capacity;      // Power of 2 for fast modulo
    size_t hash_mask;          // capacity - 1
    size_t hash_count;         // Number of entries

    // Array for ID → string (direct indexing)
    const char **id_to_name;
    size_t id_capacity;
    size_t id_count;

    // Statistics (relaxed, approximate)
    size_t hash_collisions;
    size_t total_lookups;
    size_t failed_lookups;
};

// Initial capacities (power of 2)
#define INITIAL_HASH_CAPACITY 128
#define INITIAL_ID_CAPACITY 64

// Load factor before rehash (75%)
#define MAX_LOAD_FACTOR 0.75

instrument_id_registry_t *instrument_id_registry_create(void) {
    instrument_id_registry_t *reg = (instrument_id_registry_t *)calloc(1, sizeof(*reg));
    if (!reg) return NULL;

    // Allocate hash table
    reg->hash_capacity = INITIAL_HASH_CAPACITY;
    reg->hash_mask = reg->hash_capacity - 1;
    reg->hash_table = (hash_entry_t *)calloc(reg->hash_capacity, sizeof(hash_entry_t));
    if (!reg->hash_table) {
        free(reg);
        return NULL;
    }

    // Allocate ID array
    reg->id_capacity = INITIAL_ID_CAPACITY;
    reg->id_to_name = (const char **)calloc(reg->id_capacity, sizeof(char *));
    if (!reg->id_to_name) {
        free(reg->hash_table);
        free(reg);
        return NULL;
    }

    return reg;
}

void instrument_id_registry_destroy(instrument_id_registry_t *reg) {
    if (!reg) return;

    // Free all instrument strings
    if (reg->hash_table) {
        for (size_t i = 0; i < reg->hash_capacity; i++) {
            if (reg->hash_table[i].instrument) {
                free(reg->hash_table[i].instrument);
            }
        }
        free(reg->hash_table);
    }

    free(reg->id_to_name);
    free(reg);
}

// Grow hash table (rehash all entries)
static int rehash_table(instrument_id_registry_t *reg) {
    size_t old_capacity = reg->hash_capacity;
    hash_entry_t *old_table = reg->hash_table;

    // Double capacity
    size_t new_capacity = old_capacity * 2;
    hash_entry_t *new_table = (hash_entry_t *)calloc(new_capacity, sizeof(hash_entry_t));
    if (!new_table) return -1;

    reg->hash_table = new_table;
    reg->hash_capacity = new_capacity;
    reg->hash_mask = new_capacity - 1;
    reg->hash_count = 0;

    // Rehash all entries
    for (size_t i = 0; i < old_capacity; i++) {
        if (old_table[i].instrument) {
            // Find new slot (linear probing)
            size_t slot = old_table[i].hash & reg->hash_mask;
            while (new_table[slot].instrument) {
                slot = (slot + 1) & reg->hash_mask;
            }

            new_table[slot] = old_table[i];
            reg->hash_count++;
        }
    }

    free(old_table);
    return 0;
}

// Grow ID array
static int grow_id_array(instrument_id_registry_t *reg) {
    size_t new_capacity = reg->id_capacity * 2;
    const char **new_array = (const char **)realloc(reg->id_to_name, new_capacity * sizeof(char *));
    if (!new_array) return -1;

    // Zero new entries
    memset(new_array + reg->id_capacity, 0, (new_capacity - reg->id_capacity) * sizeof(char *));

    reg->id_to_name = new_array;
    reg->id_capacity = new_capacity;
    return 0;
}

instrument_id_t instrument_id_register(instrument_id_registry_t *reg, const char *instrument) {
    if (!reg || !instrument || !*instrument) {
        return INSTRUMENT_ID_INVALID;
    }

    // Check if already registered (lookup first)
    instrument_id_t existing_id = instrument_id_lookup(reg, instrument);
    if (existing_id != INSTRUMENT_ID_INVALID) {
        return existing_id;  // Already exists
    }

    // Check load factor - rehash if needed
    double load_factor = (double)reg->hash_count / (double)reg->hash_capacity;
    if (load_factor >= MAX_LOAD_FACTOR) {
        if (rehash_table(reg) != 0) {
            return INSTRUMENT_ID_INVALID;
        }
    }

    // Grow ID array if needed
    if (reg->id_count >= reg->id_capacity) {
        if (grow_id_array(reg) != 0) {
            return INSTRUMENT_ID_INVALID;
        }
    }

    // Assign new ID
    instrument_id_t new_id = (instrument_id_t)reg->id_count;

    // Duplicate string
    char *instrument_copy = strdup(instrument);
    if (!instrument_copy) {
        return INSTRUMENT_ID_INVALID;
    }

    // Hash and find slot (linear probing)
    uint64_t hash = hash_string(instrument);
    size_t slot = hash & reg->hash_mask;

    while (reg->hash_table[slot].instrument) {
        slot = (slot + 1) & reg->hash_mask;
        reg->hash_collisions++;
    }

    // Insert into hash table
    reg->hash_table[slot].instrument = instrument_copy;
    reg->hash_table[slot].id = new_id;
    reg->hash_table[slot].hash = hash;
    reg->hash_count++;

    // Insert into ID array
    reg->id_to_name[new_id] = instrument_copy;
    reg->id_count++;

    return new_id;
}

instrument_id_t instrument_id_lookup(const instrument_id_registry_t *reg, const char *instrument) {
    if (!reg || !instrument || !*instrument) {
        return INSTRUMENT_ID_INVALID;
    }

    // Update stats (relaxed, non-atomic - approximate)
    ((instrument_id_registry_t *)reg)->total_lookups++;

    // Hash and probe
    uint64_t hash = hash_string(instrument);
    size_t slot = hash & reg->hash_mask;

    // Linear probing until we find match or empty slot
    while (reg->hash_table[slot].instrument) {
        if (reg->hash_table[slot].hash == hash &&
            strcmp(reg->hash_table[slot].instrument, instrument) == 0) {
            return reg->hash_table[slot].id;
        }
        slot = (slot + 1) & reg->hash_mask;
    }

    // Not found
    ((instrument_id_registry_t *)reg)->failed_lookups++;
    return INSTRUMENT_ID_INVALID;
}

const char *instrument_id_get_name(const instrument_id_registry_t *reg, instrument_id_t id) {
    if (!reg || id < 0 || (size_t)id >= reg->id_count) {
        return NULL;
    }
    return reg->id_to_name[id];
}

size_t instrument_id_count(const instrument_id_registry_t *reg) {
    return reg ? reg->id_count : 0;
}

size_t instrument_id_capacity(const instrument_id_registry_t *reg) {
    return reg ? reg->id_capacity : 0;
}

int instrument_id_reserve(instrument_id_registry_t *reg, size_t capacity) {
    if (!reg) return -1;

    // Round up to next power of 2
    size_t target_capacity = 1;
    while (target_capacity < capacity) {
        target_capacity *= 2;
    }

    // Grow ID array if needed
    while (reg->id_capacity < target_capacity) {
        if (grow_id_array(reg) != 0) {
            return -1;
        }
    }

    // Grow hash table if needed (maintain load factor)
    size_t required_hash_capacity = (size_t)(capacity / MAX_LOAD_FACTOR) + 1;
    size_t target_hash_capacity = 1;
    while (target_hash_capacity < required_hash_capacity) {
        target_hash_capacity *= 2;
    }

    while (reg->hash_capacity < target_hash_capacity) {
        if (rehash_table(reg) != 0) {
            return -1;
        }
    }

    return 0;
}

void instrument_id_get_stats(const instrument_id_registry_t *reg, instrument_id_stats_t *out) {
    if (!reg || !out) return;

    out->count = reg->id_count;
    out->capacity = reg->id_capacity;
    out->hash_collisions = reg->hash_collisions;
    out->total_lookups = reg->total_lookups;
    out->failed_lookups = reg->failed_lookups;
}
