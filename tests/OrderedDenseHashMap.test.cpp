// This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details
#include "Luau/OrderedDenseHashMap.h"

#include "doctest.h"

#include <memory>
#include <string>
#include <vector>

using Luau::OrderedDenseHashMap;

namespace
{

std::vector<int> keysOf(const OrderedDenseHashMap<int, int>& m)
{
    std::vector<int> keys;
    keys.reserve(m.size());
    for (const auto& [k, _] : m)
        keys.push_back(k);
    return keys;
}

} // namespace

TEST_SUITE_BEGIN("OrderedDenseHashMapTests");

TEST_CASE("empty_map")
{
    OrderedDenseHashMap<int, int> m;

    CHECK(m.empty());
    CHECK(!m.contains(1));
    CHECK(m.find(1) == nullptr);
    CHECK(m.begin() == m.end());
}

TEST_CASE("try_insert_and_find")
{
    OrderedDenseHashMap<int, int> m;

    auto [kv, fresh] = m.try_insert(1, 10);
    CHECK(fresh);
    CHECK(kv.first == 1);
    CHECK(kv.second == 10);

    CHECK(!m.empty());
    CHECK(m.contains(1));
    REQUIRE(m.find(1));
    CHECK(*m.find(1) == 10);
    CHECK(m.find(2) == nullptr);
}

TEST_CASE("try_insert_does_not_overwrite")
{
    OrderedDenseHashMap<int, int> m;

    m.try_insert(1, 10);
    auto [kv, fresh] = m.try_insert(1, 20);

    CHECK(!fresh);
    CHECK(kv.second == 10);
    CHECK(*m.find(1) == 10);
}

TEST_CASE("try_insert_reference_is_mutable")
{
    OrderedDenseHashMap<int, int> m;

    auto [kv, _] = m.try_insert(1, 10);
    kv.second = 42;

    CHECK(*m.find(1) == 42);
}

TEST_CASE("insert_or_assign_overwrites")
{
    OrderedDenseHashMap<int, int> m;

    m.insert_or_assign(1, 10);
    m.insert_or_assign(1, 20);

    REQUIRE(m.find(1));
    CHECK(*m.find(1) == 20);
    CHECK(keysOf(m) == std::vector<int>{1});
    CHECK(m.size() == 1);
}

TEST_CASE("find_returns_mutable_pointer")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);

    *m.find(1) = 99;

    const auto& cm = m;
    REQUIRE(cm.find(1));
    CHECK(*cm.find(1) == 99);
}

TEST_CASE("iteration_preserves_insertion_order")
{
    OrderedDenseHashMap<int, int> m;

    for (int k : {5, 3, 9, 1, 7})
        m.try_insert(k, k * 10);

    CHECK(keysOf(m) == std::vector<int>{5, 3, 9, 1, 7});

    for (const auto& [k, v] : m)
        CHECK(v == k * 10);
}

TEST_CASE("iteration_allows_mutating_values")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 1);
    m.try_insert(2, 2);

    for (auto& [_, v] : m)
        v *= 100;

    CHECK(*m.find(1) == 100);
    CHECK(*m.find(2) == 200);
}

TEST_CASE("erase_removes_entry")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);
    m.try_insert(2, 20);
    m.try_insert(3, 30);

    m.erase(2);

    CHECK(!m.contains(2));
    CHECK(m.find(2) == nullptr);
    CHECK(m.contains(1));
    CHECK(m.contains(3));
    CHECK(keysOf(m) == std::vector<int>{1, 3});
}

TEST_CASE("erase_missing_key_is_noop")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);

    m.erase(2);
    m.erase(1);
    m.erase(1);

    CHECK(m.empty());
    CHECK(m.begin() == m.end());
}

TEST_CASE("erase_first_and_last_skipped_by_iteration")
{
    OrderedDenseHashMap<int, int> m;
    for (int k : {1, 2, 3, 4})
        m.try_insert(k, k);

    m.erase(1);
    m.erase(4);

    CHECK(keysOf(m) == std::vector<int>{2, 3});
}

TEST_CASE("erase_all_makes_map_empty")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);
    m.try_insert(2, 20);

    m.erase(1);
    m.erase(2);

    CHECK(m.empty());
    CHECK(keysOf(m).empty());
}

TEST_CASE("reinsert_after_erase_keeps_original_position")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);
    m.try_insert(2, 20);
    m.try_insert(3, 30);

    m.erase(1);
    auto [kv, fresh] = m.try_insert(1, 11);

    CHECK(fresh);
    CHECK(kv.second == 11);
    CHECK(keysOf(m) == std::vector<int>{1, 2, 3});
}

TEST_CASE("insert_or_assign_after_erase_revives_entry")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);
    m.erase(1);

    m.insert_or_assign(1, 42);

    CHECK(!m.empty());
    REQUIRE(m.find(1));
    CHECK(*m.find(1) == 42);
}

TEST_CASE("erase_during_iteration")
{
    OrderedDenseHashMap<int, int> m;
    for (int k = 0; k < 10; k++)
        m.try_insert(k, k);

    for (const auto& [k, _] : m)
    {
        if (k % 2 == 0)
            m.erase(k);
    }

    CHECK(keysOf(m) == std::vector<int>{1, 3, 5, 7, 9});
}

TEST_CASE("erase_releases_value")
{
    OrderedDenseHashMap<int, std::shared_ptr<int>> m;
    auto value = std::make_shared<int>(5);
    m.try_insert(1, value);
    CHECK(value.use_count() == 2);

    m.erase(1);

    CHECK(value.use_count() == 1);
}

TEST_CASE("clear")
{
    OrderedDenseHashMap<int, int> m;
    m.try_insert(1, 10);
    m.try_insert(2, 20);

    m.clear();

    CHECK(m.empty());
    CHECK(!m.contains(1));
    CHECK(m.begin() == m.end());

    m.try_insert(3, 30);
    CHECK(keysOf(m) == std::vector<int>{3});
}

TEST_CASE("move_only_values")
{
    OrderedDenseHashMap<int, std::unique_ptr<std::string>> m;
    m.try_insert(1, std::make_unique<std::string>("one"));
    m.insert_or_assign(2, std::make_unique<std::string>("two"));

    REQUIRE(m.find(1));
    CHECK(**m.find(1) == "one");
    REQUIRE(m.find(2));
    CHECK(**m.find(2) == "two");
}

TEST_CASE("move_construct_and_assign")
{
    OrderedDenseHashMap<int, int> a;
    a.try_insert(1, 10);
    a.try_insert(2, 20);

    OrderedDenseHashMap<int, int> b{std::move(a)};
    CHECK(keysOf(b) == std::vector<int>{1, 2});
    CHECK(*b.find(2) == 20);

    OrderedDenseHashMap<int, int> c;
    c.try_insert(9, 90);
    c = std::move(b);
    CHECK(keysOf(c) == std::vector<int>{1, 2});
    CHECK(!c.contains(9));
}

TEST_CASE("many_entries")
{
    OrderedDenseHashMap<int, int> m;
    std::vector<int> expected;
    for (int k = 1000; k > 0; k--)
    {
        m.try_insert(k, -k);
        expected.push_back(k);
    }

    CHECK(keysOf(m) == expected);
    for (int k = 1; k <= 1000; k++)
    {
        REQUIRE(m.find(k));
        CHECK(*m.find(k) == -k);
    }
}

TEST_SUITE_END();
