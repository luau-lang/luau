// This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details

#pragma once

#include "Luau/DenseHash.h"
#include "Luau/NotNull.h"

#include <iterator>
#include <type_traits>
#include <utility>
#include <vector>

LUAU_FASTFLAG(LuauOrderedDenseHashMapConstFindDedup)
namespace Luau
{

template<typename Key, typename Value>
struct OrderedDenseHashMap
{
    // Making the keys non-const ... ever ... is bad because you can invalidate the
    // position of the key in the key => index map.
    using value_type = std::pair<const Key, Value>;

private:
    struct Slot
    {
        Slot(Key k, Value v)
            : kv(k, std::move(v))
        {
        }

        value_type kv;

        // Erased entries are marked dead by clearing this flag rather than
        // being removed: this uses more memory when data is at rest but
        // avoids expensive reallocations when we erase data.
        bool present = true;
    };

public:
    static_assert(std::is_trivially_copyable_v<Key>, "key must be trivially copyable");
    static_assert(std::is_default_constructible_v<Value>, "value must be default constructable");

    // The returned reference is invalidated by any subsequent insertion.
    std::pair<value_type&, bool> try_insert(Key key, Value value)
    {
        auto [index, fresh] = indices.try_insert(key, order.size());
        if (fresh)
        {
            order.emplace_back(key, std::move(value));
            entries++;
            return {order.back().kv, true};
        }

        Slot& slot = order[index];
        if (slot.present)
            return {slot.kv, false};

        slot.present = true;
        slot.kv.second = std::move(value);
        entries++;
        return {slot.kv, true};
    }

    void insert_or_assign(Key key, Value value)
    {
        auto [index, fresh] = indices.try_insert(key, order.size());
        if (fresh)
        {
            order.emplace_back(key, std::move(value));
            entries++;
            return;
        }

        Slot& slot = order[index];
        if (!slot.present)
        {
            slot.present = true;
            entries++;
        }
        slot.kv.second = std::move(value);
    }

    void erase(const Key& key)
    {
        size_t* index = indices.find(key);
        if (!index)
            return;

        Slot& slot = order[*index];
        if (!slot.present)
            return;

        slot.present = false;
        slot.kv.second = Value{};
        entries--;
    }

    bool contains(const Key& key) const
    {
        if (const size_t* index = indices.find(key))
            return order[*index].present;
        return false;
    }

    Value* find(const Key& k)
    {
        size_t* index = indices.find(k);
        if (!index)
            return nullptr;

        if (Slot& slot = order[*index]; slot.present)
            return &slot.kv.second;

        return nullptr;
    }

    const Value* find(const Key& k) const
    {
        if (FFlag::LuauOrderedDenseHashMapConstFindDedup)
        {
            return const_cast<OrderedDenseHashMap*>(this)->find(k);
        }
        else
        {
            const size_t* index = indices.find(k);
            if (!index)
                return nullptr;

            if (const Slot& slot = order[*index]; slot.present)
                return &slot.kv.second;

            return nullptr;
        }
    }

    struct Iterator
    {
        using value_type = OrderedDenseHashMap::value_type;
        using pointer = value_type*;
        using reference = value_type&;
        using iterator_category = std::input_iterator_tag;

        explicit Iterator(NotNull<OrderedDenseHashMap<Key, Value>> object, size_t index)
            : object(object)
            , index(index)
        {
            advanceUntilPresentOrEnd();
        }

        Iterator& operator++()
        {
            if (index < object->order.size())
            {
                index++;
                advanceUntilPresentOrEnd();
            }
            return *this;
        }

        bool operator==(const Iterator& rhs) const
        {
            return object == rhs.object && index == rhs.index;
        }

        bool operator!=(const Iterator& rhs) const
        {
            return !(*this == rhs);
        }

        reference operator*()
        {
            return object->order[index].kv;
        }

        pointer operator->()
        {
            return &object->order[index].kv;
        }

    private:
        NotNull<OrderedDenseHashMap<Key, Value>> object;
        size_t index;

        void advanceUntilPresentOrEnd()
        {
            while (index < object->order.size() && !object->order[index].present)
                index++;
        }
    };

    struct ConstIterator
    {
        using value_type = const OrderedDenseHashMap::value_type;
        using pointer = value_type*;
        using reference = value_type&;
        using iterator_category = std::input_iterator_tag;

        explicit ConstIterator(NotNull<const OrderedDenseHashMap<Key, Value>> object, size_t index)
            : object(object)
            , index(index)
        {
            advanceUntilPresentOrEnd();
        }

        ConstIterator& operator++()
        {
            if (index < object->order.size())
            {
                index++;
                advanceUntilPresentOrEnd();
            }
            return *this;
        }

        bool operator==(const ConstIterator& rhs) const
        {
            return object == rhs.object && index == rhs.index;
        }

        bool operator!=(const ConstIterator& rhs) const
        {
            return !(*this == rhs);
        }

        reference operator*()
        {
            return object->order[index].kv;
        }

        pointer operator->()
        {
            return &object->order[index].kv;
        }

    private:
        NotNull<const OrderedDenseHashMap<Key, Value>> object;
        size_t index;

        void advanceUntilPresentOrEnd()
        {
            while (index < object->order.size() && !object->order[index].present)
                index++;
        }
    };


    Iterator begin()
    {
        return Iterator{NotNull{this}, 0};
    }

    Iterator end()
    {
        return Iterator{NotNull{this}, order.size()};
    }

    ConstIterator begin() const
    {
        return ConstIterator{NotNull{this}, 0};
    }

    ConstIterator end() const
    {
        return ConstIterator{NotNull{this}, order.size()};
    }

    bool empty() const
    {
        return entries == 0;
    }

    size_t size() const
    {
        return entries;
    }


    void clear()
    {
        indices.clear();
        order.clear();
        entries = 0;
    }

private:
    DenseHashMap<Key, size_t> indices;
    std::vector<Slot> order;
    size_t entries = 0;
};

} // namespace Luau
