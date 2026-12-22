// This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details

#include "TypeGenerators.h"

namespace Luau
{

const std::string COMMON_FOODS[20] = {
    "pizza", "sushi", "tacos", "burgers", "ramen",
    "curry", "dumplings", "pho", "falafel", "paella",
    "lasagna", "croissant", "baklava", "pierogi", "kimchi",
    "gyro", "empanada", "risotto", "couscous", "gnocchi"
};

} // namespace Luau

namespace Luau
{

// Stringification hooks for rapidcheck, found by argument-dependent lookup.
void showValue(TypeId ty, std::ostream& os)
{
    os << toString(ty);
}

void showValue(TypePackId tp, std::ostream& os)
{
    os << toString(tp);
}

TypeId TypeGenerationContext::reproduceType()
{
    return mintedTypes[size_t(*rc::gen::inRange(0, 8)) % mintedTypes.size()];
}

std::string TypeGenerationContext::arbitraryString()
{
    constexpr int kFoodCount = int(sizeof(COMMON_FOODS) / sizeof(COMMON_FOODS[0]));
    return COMMON_FOODS[*rc::gen::inRange(0, kFoodCount)];
}

TypePackId TypeGenerationContext::arbitraryPack(size_t fuel)
{
    if (0 == fuel)
        return builtinTypes->emptyTypePack;

    int length = *rc::gen::inRange(0, 4);

    TypePack res;
    res.head.reserve(size_t(length));
    for (int i = 0; i < length; ++i)
        res.head.push_back(arbitraryType(fuel - 1));

    // Optional features attach on the FAR end of the inRange window
    // (shrinking walks choices toward the minimum), so shrink sequences
    // prune them instead of freezing them in.
    if (4 == *rc::gen::inRange(1, 5))
        res.tail = arena->addTypePack(VariadicTypePack{arbitraryType(fuel - 1)});

    return arena->addTypePack(std::move(res));
}

TypeId TypeGenerationContext::arbitraryTestableType(size_t fuel)
{
    // If fuel == 0, only select terminal types.
    switch (*rc::gen::inRange(0, fuel == 0 ? 6 : 9))
    {
        case 0:
            return builtinTypes->nilType;
        case 1:
            return builtinTypes->booleanType;
        case 2:
            return builtinTypes->numberType;
        case 3:
            return builtinTypes->stringType;
        case 4:
            return arena->addType(SingletonType{BooleanSingleton{*rc::gen::arbitrary<bool>()}});
        case 5:
            return arena->addType(SingletonType{StringSingleton{arbitraryString()}});
        case 6:
        {
            UnionType utv;
            size_t optionCount = *rc::gen::inRange(2, 5);
            utv.options.reserve(optionCount);
            for (size_t i = 0; i < optionCount; ++i)
                utv.options.push_back(arbitraryTestableType(fuel - 1));
            return arena->addType(std::move(utv));
        }
        case 7:
        {
            IntersectionType itv;
            size_t optionCount = *rc::gen::inRange(2, 5);
            itv.parts.reserve(optionCount);
            for (size_t i = 0; i < optionCount; ++i)
                itv.parts.push_back(arbitraryTestableType(fuel - 1));
            return arena->addType(std::move(itv));
        }
        case 8:
            return arena->addType(NegationType{arbitraryTestableType(fuel - 1)});
        default:
            LUAU_UNREACHABLE();
    }
}

TypeId TypeGenerationContext::arbitraryType(size_t fuel)
{
    if (0 == fuel)
        return builtinTypes->nilType;

    // Shrinking will result in smaller generated integers, so using the maximum value from the
    // generator ensures that, when we shrink, we cull cyclic references.
    if (3 == *rc::gen::inRange(0, 4) && !mintedTypes.empty())
        return reproduceType();

    switch (*rc::gen::inRange(0, 7))
    {
        case 0:
        {
            auto t = *rc::gen::arbitrary<PrimitiveType::Type>();
            return arena->addType(PrimitiveType{t});
        }
        case 1:
        {
            SingletonVariant sv;
            if (*rc::gen::arbitrary<bool>())
                sv = BooleanSingleton{*rc::gen::arbitrary<bool>()};
            else
                sv = StringSingleton{arbitraryString()};

            return arena->addType(SingletonType{std::move(sv)});
        }
        case 2:
        {
            TypeId ft = arena->addType(FunctionType{builtinTypes->emptyTypePack, builtinTypes->emptyTypePack});
            mintedTypes.push_back(ft);

            FunctionType* ftv = getMutable<FunctionType>(ft);
            ftv->argTypes = arbitraryPack(fuel - 1);
            ftv->retTypes = arbitraryPack(fuel - 1);
            return ft;
        }
        case 3:
            return arbitraryTable(fuel);
        case 4:
        {
            TypeId ut = arena->addType(UnionType{{builtinTypes->nilType, builtinTypes->nilType}});
            mintedTypes.push_back(ut);

            int optionCount = *rc::gen::inRange(2, 5);
            std::vector<TypeId> options;
            options.reserve(size_t(optionCount));
            for (int i = 0; i < optionCount; ++i)
                options.push_back(arbitraryType(fuel - 1));

            getMutable<UnionType>(ut)->options = std::move(options);
            return ut;
        }
        case 5:
        {
            TypeId it = arena->addType(IntersectionType{{builtinTypes->nilType, builtinTypes->nilType}});
            mintedTypes.push_back(it);

            int partCount = *rc::gen::inRange(2, 5);
            std::vector<TypeId> parts;
            parts.reserve(size_t(partCount));
            for (int i = 0; i < partCount; ++i)
                parts.push_back(arbitraryType(fuel - 1));

            getMutable<IntersectionType>(it)->parts = std::move(parts);
            return it;
        }
        case 6:
        {
            TypeId ty = arena->addType(NegationType{arbitraryTestableType(fuel - 1)});
            mintedTypes.push_back(ty);
            return ty;
        }
        default:
            LUAU_UNREACHABLE();
    }
}

TypeId TypeGenerationContext::arbitraryTable(size_t fuel)
{
    if (0 == fuel)
        return builtinTypes->emptyTableType;

    TypeId tt = arena->addType(TableType{TableType::Props{}, std::nullopt, TypeLevel{}, TableState::Sealed});
    mintedTypes.push_back(tt);

    TableType* ttv = getMutable<TableType>(tt);
    int propCount = *rc::gen::inRange(0, 4);
    for (int i = 0; i < propCount; ++i)
    {
        switch (*rc::gen::inRange(0, 4))
        {
            case 0:
                ttv->props[arbitraryString()] = Property::rw(arbitraryType(fuel - 1));
                break;
            case 1:
                ttv->props[arbitraryString()] = Property::readonly(arbitraryType(fuel - 1));
                break;
            case 2:
                ttv->props[arbitraryString()] = Property::writeonly(arbitraryType(fuel - 1));
                break;
            case 3:
                ttv->props[arbitraryString()] = Property::rw(arbitraryTable(fuel - 1), arbitraryType(fuel - 1));
                break;
        }
    }

    if (4 == *rc::gen::inRange(1, 5))
        ttv->indexer = TableIndexer{arbitraryType(fuel - 1), arbitraryType(fuel - 1), /*isReadOnly*/ *rc::gen::arbitrary<bool>()};

    return tt;
}

TypeId TypeGenerationContext::arbitrarySupertypeOf(TypeId t, size_t fuel)
{
    switch (*rc::gen::inRange(0, 4))
    {
        case 0:
            return t;
        case 1:
            return builtinTypes->anyType;
        case 2:
        {
            TypeId other = arbitraryType(fuel - 1);
            return arena->addType(UnionType{{t, other}});
        }
        default:
        {
            const TableType* ttv = get<TableType>(follow(t));
            if (!ttv)
                return t;

            TableType::Props props = ttv->props;
            for (auto it = props.begin(); it != props.end();)
            {
                if (*rc::gen::arbitrary<bool>())
                    it = props.erase(it);
                else
                    ++it;
            }

            return arena->addType(TableType{props, ttv->indexer, TypeLevel{}, TableState::Sealed});
        }
    }
}

rc::Gen<TypeId> ArbitraryType::arbitraryType(size_t fuel) const
{
    return rc::gen::exec([arena = arena, builtinTypes = builtinTypes, fuel] {
        TypeGenerationContext context{arena, builtinTypes};
        return context.arbitraryType(fuel);
    });
}

rc::Gen<TypeId> ArbitraryType::arbitraryTestableType(size_t fuel) const
{
    return rc::gen::exec([arena = arena, builtinTypes = builtinTypes, fuel] {
        TypeGenerationContext context{arena, builtinTypes};
        return context.arbitraryTestableType(fuel);
    });
}

rc::Gen<TypeId> ArbitraryType::arbitraryGenericFunction() const
{
    return rc::gen::exec([arena = arena, concreteType = arbitraryTestableType(1)] {
        std::vector<TypeId> generics;
        const int genericCount = *rc::gen::inRange(1, 5).as("generic count");
        generics.reserve(genericCount);
        for (int i = 0; i < genericCount; ++i)
            generics.push_back(arena->addType(GenericType{}));

        auto leafType = rc::gen::oneOf(rc::gen::elementOf(generics), concreteType);
        auto signatureType = [arena, leafType] {
            TypeId leaf = *leafType.as("signature type");
            if (*rc::gen::inRange(0, 3) == 2)
            {
                TypePackId args = arena->addTypePack({leaf});
                TypePackId returns = arena->addTypePack({*leafType.as("callback return type")});
                return arena->addType(FunctionType{args, returns});
            }
            return leaf;
        };

        // Put every binder in the argument pack so no trial specializes only unused binders.
        std::vector<TypeId> args = generics;
        std::vector<TypeId> returns;
        const int extraArgs = *rc::gen::inRange(0, 4).as("extra argument count");
        const int returnCount = *rc::gen::inRange(0, 4).as("return count");
        for (int i = 0; i < extraArgs; ++i)
            args.push_back(signatureType());

        returns.reserve(returnCount);
        for (int i = 0; i < returnCount; ++i)
            returns.push_back(signatureType());

        TypePackId argTypes = arena->addTypePack(std::move(args));
        TypePackId retTypes = arena->addTypePack(std::move(returns));
        return arena->addType(FunctionType{std::move(generics), {}, argTypes, retTypes});
    });
}

rc::Gen<std::tuple<TypeId, TypeId, TypeId>> ArbitraryType::arbitrarySubtypeChain() const
{
    return rc::gen::exec([arena = arena, builtinTypes = builtinTypes] {
        TypeGenerationContext context{arena, builtinTypes};
        TypeId a = context.arbitraryType();
        TypeId b = context.arbitrarySupertypeOf(a);
        TypeId c = context.arbitrarySupertypeOf(b);
        return std::make_tuple(a, b, c);
    });
}

} // namespace Luau
