// GHC 9.10, non-profiling, one capability. One unsafe FFI call covers
// every root of a snapshot. No GC or Haskell callbacks occur in this call.
#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <map>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>
extern "C" {
#include "Rts.h"
#include "rts/storage/Heap.h"
#include "rts/storage/HeapAlloc.h"
}

namespace {
const char *owners[] = {"input", "opening", "ledger", "transfer", "inventory",
    "profit", "balances", "closing_input", "entries", "joined", "bar"};
enum Role { Order, Amount, Codes, Direct, Dictionary, Reverse, OpeningMap,
            BarMap, Note, Association, Frequency, ReverseStarts, RoleCount };
const char *roles[] = {"order", "amount", "codes", "direct", "dictionary",
    "reverse", "opening_map", "bar_map", "note", "association", "frequency", "reverse_starts"};
struct Marks {
    unsigned owners = 0;
    unsigned roles = 0;
    bool algebra = false;
    bool sharedField = false;
    int lastField = -1;
};
using Closure = StgClosure;
using Graph = std::unordered_map<Closure *, Marks>;

Closure *resolved(Closure *p) {
    p = UNTAG_CLOSURE(p);
    // A CAF can be the root of a dynamic result.
    while (get_itbl(p)->type == IND_STATIC)
        p = UNTAG_CLOSURE(reinterpret_cast<StgIndStatic *>(p)->indirectee);
    return p;
}

const char *constructor(Closure *p) {
    auto type = get_itbl(p)->type;
    return type >= CONSTR && type <= CONSTR_NOCAF ? GET_CON_DESC(get_con_itbl(p)) : "";
}

bool thunk(Closure *p) {
    auto type = get_itbl(p)->type;
    return type >= THUNK && type <= THUNK_SELECTOR;
}

class Census {
    std::vector<Closure *> pending, edges;

    void children(Closure *p) {
        if (get_itbl(p)->type == ARR_WORDS) return;
        auto words = heap_view_closureSize(p);
        if (edges.size() < words) edges.resize(words);
        auto count = collect_pointers(p, edges.data());
        pending.insert(pending.end(), edges.begin(), edges.begin() + count);
    }

public:
    Graph graph;
    std::vector<Closure *> bucketStarts;

    // On this model a dictionary reader captures a raw digit array and a
    // boxed forward array. A direct reader captures only the boxed vector.
    // Stop at boxed arrays: their element payloads do not define the reader.
    bool dictionaryReader(Closure *root) {
        std::unordered_set<Closure *> seen;
        pending = {root};
        while (!pending.empty()) {
            auto p = resolved(pending.back());
            pending.pop_back();
            if (!HEAP_ALLOCED(p) || !seen.insert(p).second) continue;
            auto type = get_itbl(p)->type;
            if (type == ARR_WORDS) return true;
            if (type >= MUT_ARR_PTRS_CLEAN && type <= MUT_ARR_PTRS_FROZEN_CLEAN) continue;
            children(p);
        }
        return false;
    }

    // Each occurrence is one amount reader or one varying axis in a
    // ledger position. Multiple paths within that field still count once.
    void fieldUse(Closure *root, int field) {
        pending = {root};
        while (!pending.empty()) {
            auto p = resolved(pending.back());
            pending.pop_back();
            if (!HEAP_ALLOCED(p)) continue;
            auto &entry = graph[p];
            if (entry.lastField == field) continue;
            if (entry.lastField >= 0) entry.sharedField = true;
            entry.lastField = field;
            children(p);
        }
    }

    // Journal's two strict HAMTs are direct constructor fields. Exclude its
    // class dictionaries and its separate, lazy note-field index roots.
    void noteMaps(Closure *journal) {
        std::vector<Closure *> fields(heap_view_closureSize(journal));
        auto n = collect_pointers(journal, fields.data());
        for (size_t i = 0; i < n; ++i) {
            auto p = resolved(fields[i]);
            if (strstr(constructor(p), ":Data.HashMap.Internal."))
                walk(p, 1u << Note, true);
        }
    }

    void walk(Closure *root, unsigned bit, bool structural) {
        pending = {root};
        while (!pending.empty()) {
            auto p = resolved(pending.back());
            pending.pop_back();
            if (!HEAP_ALLOCED(p)) continue;
            auto &entry = graph[p];
            if (structural && bit == (1u << Note) &&
                (entry.algebra || strstr(constructor(p), ":ExchangeAlgebra.Algebra.Core.Representation.")))
                continue;
            auto &marks = structural ? entry.roles : entry.owners;
            if (marks & bit) continue;
            marks |= bit;
            // The unevaluated index/label builder may capture source vectors.
            // Its work has no stored result at this checkpoint.
            if (structural && (bit == (1u << Codes) || bit == (1u << Reverse) || bit == (1u << Frequency)) && thunk(p))
                continue;
            if (structural && bit == (1u << Reverse) &&
                (strstr(constructor(p), ":ExchangeAlgebra.Algebra.Core.Columnar.BucketStarts") ||
                 strstr(constructor(p), ":ExchangeAlgebra.Algebra.Core.Columnar.PageStarts")))
                bucketStarts.push_back(p);
            children(p);
        }
    }
};

std::string category(Closure *p, const Marks &mark) {
    if (mark.owners & 1) return "input";
    auto has = [&](Role role) { return (mark.roles & (1u << role)) != 0; };
    bool raw = get_itbl(p)->type == ARR_WORDS;
    if (has(Codes) || (raw && has(Dictionary))) return "codes";
    if (has(Association)) return "association";
    if (has(Frequency)) return "frequency";
    if (has(Order)) return "order";
    if (has(Amount)) return "amount";
    if (has(Dictionary)) return "dictionary";
    if (has(Direct)) return "direct";
    if (has(OpeningMap)) return "opening_map";
    if (has(BarMap)) return "bar_map";
    if (raw && has(ReverseStarts)) return "reverse_starts";
    if (has(Reverse)) return raw ? "reverse_rows" : "reverse_map";
    if (has(Note)) return "note";
    return std::string(owners[__builtin_ctz(mark.owners)]) + "_other";
}
}

// Lists of stable pointers and tags are constructed after the live-heap
// sample. Only the union of model roots contributes to the result.
extern "C" uint64_t owner_census(int term, const char *stage, int count,
                                 StgStablePtr *pointers, const char **labels) {
    Census census;
    unsigned active = 0;
    for (int i = 0; i < count; ++i) {
        auto p = resolved(reinterpret_cast<Closure *>(deRefStablePtr(pointers[i])));
        if (!strcmp(labels[i], "alg_stop")) census.graph[p].algebra = true;
        for (size_t j = 0; j < sizeof owners / sizeof *owners; ++j) {
            if (strcmp(labels[i], owners[j])) continue;
            active |= 1u << j;
            census.walk(p, 1u << j, false);
        }
    }
    for (int i = 0; i < count; ++i) {
        auto p = resolved(reinterpret_cast<Closure *>(deRefStablePtr(pointers[i])));
        const char *label = labels[i];
        if (!strcmp(label, "note")) {
            census.noteMaps(p);
            continue;
        }
        if (!strcmp(label, "field_use")) census.fieldUse(p, i);
        if (!strcmp(label, "reader"))
            label = census.dictionaryReader(p) ? "dictionary" : "direct";
        for (int j = 0; j < RoleCount; ++j)
            if (!strcmp(label, roles[j])) census.walk(p, 1u << j, true);
    }

    for (auto p : census.bucketStarts) census.walk(p, 1u << ReverseStarts, true);

    std::map<unsigned, uint64_t> groups;
    std::map<std::string, uint64_t> structures;
    for (const char *label : {"amount", "codes", "order", "dictionary", "direct",
                              "opening_map", "reverse_rows", "reverse_starts", "reverse_map", "bar_map", "note", "association", "frequency"})
        structures[label] = 0;
    uint64_t singleField = 0, sharedFields = 0, directPointers = 0;
    uint64_t total = 0;
    for (const auto &item : census.graph) {
        auto p = item.first;
        const auto &mark = item.second;
        if (!mark.owners) continue;
        uint64_t bytes = heap_view_closureSize(p) * sizeof(StgWord);
        groups[mark.owners] += bytes;
        auto part = category(p, mark);
        structures[part] += bytes;
        auto t = get_itbl(p)->type;
        if (part == "direct" && t >= MUT_ARR_PTRS_CLEAN && t <= MUT_ARR_PTRS_FROZEN_CLEAN)
            directPointers += bytes;
        if (mark.lastField >= 0 && (t == ARR_WORDS ||
                (t >= MUT_ARR_PTRS_CLEAN && t <= MUT_ARR_PTRS_FROZEN_CLEAN) ||
                (t >= SMALL_MUT_ARR_PTRS_CLEAN && t <= SMALL_MUT_ARR_PTRS_FROZEN_CLEAN)))
            (mark.sharedField ? sharedFields : singleField) += bytes;
        total += bytes;
    }
    auto print = [&](std::string label, uint64_t bytes) {
        printf("term %d b_%s_%s %llu\n", term, stage, label.c_str(),
               static_cast<unsigned long long>(bytes));
    };
    print("direct_pointer_arrays", directPointers);
    print("field_arrays_single", singleField);
    print("field_arrays_shared", sharedFields);
    for (const auto &item : structures) print("struct_" + item.first, item.second);
    for (const auto &item : groups) {
        std::string label;
        for (unsigned j = 0; (1u << j) <= item.first; ++j)
            if (item.first & (1u << j)) {
                if (!label.empty()) label += "+";
                label += owners[j];
            }
        print("owners_" + label, item.second);
    }
    for (unsigned j = 0; (1u << j) <= active; ++j) {
        unsigned bit = 1u << j;
        if (!(bit & active)) continue;
        uint64_t alone = 0, shared = 0, outsideLedger = 0;
        for (const auto &item : groups) {
            if (!(item.first & bit)) continue;
            (item.first == bit ? alone : shared) += item.second;
            if (!(item.first & (1u << 2))) outsideLedger += item.second;
        }
        print(std::string("only_") + owners[j], alone);
        print(std::string("shared_") + owners[j], shared);
        if (j == 4 || j == 5) print(std::string("outside_ledger_") + owners[j], outsideLedger);
    }
    fflush(stdout);
    return total;
}
