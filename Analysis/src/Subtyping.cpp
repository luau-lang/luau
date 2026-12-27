// This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details

#include "Luau/Subtyping.h"

#include "Luau/Common.h"
#include "Luau/Error.h"
#include "Luau/Normalize.h"
#include "Luau/RecursionCounter.h"
#include "Luau/Scope.h"
#include "Luau/ScopedSeenSet.h"
#include "Luau/Substitution.h"
#include "Luau/TxnLog.h"
#include "Luau/Type.h"
#include "Luau/TypeArena.h"
#include "Luau/TypeFunction.h"
#include "Luau/TypeIds.h"
#include "Luau/TypePack.h"
#include "Luau/TypePath.h"
#include "Luau/TypeUtils.h"

LUAU_DYNAMIC_FASTINTVARIABLE(LuauSubtypingRecursionLimit, 100)

LUAU_FASTFLAGVARIABLE(DebugLuauSubtypingCheckPathValidity)
LUAU_FASTINTVARIABLE(LuauSubtypingReasoningLimit, 100)
LUAU_FASTINTVARIABLE(LuauSubtypingIterationLimit, 20000)
LUAU_FASTINTVARIABLE(LuauSubtypingExactIterationLimit, 10000)
LUAU_FASTINTVARIABLE(LuauSubtypingRetryFailuresLimit, 1000)
LUAU_FASTFLAG(LuauRefactorStringSemanticSubtyping)
LUAU_FASTFLAGVARIABLE(LuauSubtypingSkipUnreadReasoning)
LUAU_FASTFLAGVARIABLE(LuauReworkSubtypingSubstitutions2)
LUAU_FASTFLAGVARIABLE(LuauFixRecursiveExternSubtyping)
LUAU_FASTFLAGVARIABLE(LuauErrorSuppressionForIndexers)
LUAU_FASTFLAGVARIABLE(LuauPackShortCircuitASAP)
LUAU_FASTFLAGVARIABLE(LuauSubtypingSharedIterationCount)
LUAU_FASTFLAG(LuauErrorSuppressionIncludedInGenerics)

namespace Luau
{

bool SubtypingReasoning::operator==(const SubtypingReasoning& other) const
{
    return subPath == other.subPath && superPath == other.superPath && variance == other.variance &&
           isPropertyModifierViolation == other.isPropertyModifierViolation;
}

size_t SubtypingReasoningHash::operator()(const SubtypingReasoning& r) const
{
    return TypePath::PathHash()(r.subPath) ^ (TypePath::PathHash()(r.superPath) << 1) ^ (static_cast<size_t>(r.variance) << 1) ^
           (static_cast<size_t>(r.isPropertyModifierViolation) << 2);
}

MappedGenericEnvironment::MappedGenericFrame::MappedGenericFrame(
    DenseHashMap<TypePackId, std::optional<TypePackId>> mappings,
    const std::optional<size_t> parentScopeIndex
)
    : mappings(std::move(mappings))
    , parentScopeIndex(parentScopeIndex)
{
}

MappedGenericEnvironment::LookupResult MappedGenericEnvironment::lookupGenericPack(TypePackId genericTp) const
{
    genericTp = follow(genericTp);

    std::optional<size_t> currentFrameIndex = currentScopeIndex;

    while (currentFrameIndex)
    {
        const MappedGenericFrame& currentFrame = frames[*currentFrameIndex];
        if (const auto mappedPack = currentFrame.mappings.find(genericTp))
        {
            if (*mappedPack)
                return mappedPack->value();
            else
                return Unmapped{*currentFrameIndex};
        }

        currentFrameIndex = currentFrame.parentScopeIndex;
    }

    // Do a DFS of children to see if any enclosed scope mentions this generic pack
    if (currentScopeIndex)
    {
        const MappedGenericFrame& baseFrame = frames[*currentScopeIndex];
        std::vector<size_t> toCheck = std::vector(baseFrame.children.begin(), baseFrame.children.end());

        while (!toCheck.empty())
        {
            const size_t currIndex = toCheck.back();
            toCheck.pop_back();

            const MappedGenericFrame& currentFrame = frames[currIndex];
            if (const auto mappedPack = currentFrame.mappings.find(genericTp))
            {
                if (*mappedPack)
                    return mappedPack->value();
                else
                    return Unmapped{currIndex};
            }

            toCheck.insert(toCheck.end(), currentFrame.children.begin(), currentFrame.children.end());
        }
    }

    return NotBindable{};
}

void MappedGenericEnvironment::pushFrame(const std::vector<TypePackId>& genericTps)
{
    DenseHashMap<TypePackId, std::optional<TypePackId>> mappings;

    for (TypePackId tp : genericTps)
        mappings[tp] = std::nullopt;

    frames.emplace_back(std::move(mappings), currentScopeIndex);

    const size_t newFrameIndex = frames.size() - 1;

    if (currentScopeIndex)
        frames[*currentScopeIndex].children.insert(newFrameIndex);

    currentScopeIndex = newFrameIndex;
}

void MappedGenericEnvironment::popFrame()
{
    LUAU_ASSERT(currentScopeIndex);
    if (currentScopeIndex)
    {
        const std::optional<size_t> newFrameIndex = frames[*currentScopeIndex].parentScopeIndex;
        currentScopeIndex = newFrameIndex.value_or(0);
    }
}

bool MappedGenericEnvironment::bindGeneric(TypePackId genericTp, TypePackId bindeeTp)
{
    // We shouldn't bind generic type packs to themselves
    if (genericTp == bindeeTp)
        return true;

    if (!get<GenericTypePack>(genericTp))
    {
        LUAU_ASSERT(!"bindGeneric should not be called with a non-generic type pack");
        return false;
    }

    const LookupResult lookupResult = lookupGenericPack(genericTp);
    if (const Unmapped* unmapped = get_if<Unmapped>(&lookupResult))
    {
        frames[unmapped->scopeIndex].mappings[genericTp] = bindeeTp;
        return true;
    }
    else
    {
        return false;
    }
}

template<typename TID>
static void assertReasoningValid(TID subTy, TID superTy, const SubtypingResult& result, NotNull<BuiltinTypes> builtinTypes, NotNull<TypeArena> arena)
{
    if (!FFlag::DebugLuauSubtypingCheckPathValidity)
        return;

    for (const SubtypingReasoning& reasoning : result.reasoning)
    {
        TypePathRenderMetadata renderMetadata;
        LUAU_ASSERT(traverse(subTy, reasoning.subPath, builtinTypes, arena, &renderMetadata));
        LUAU_ASSERT(traverse(superTy, reasoning.superPath, builtinTypes, arena, &renderMetadata));
    }
}

static SubtypingReasonings mergeReasonings(const SubtypingReasonings& a, const SubtypingReasonings& b)
{
    SubtypingReasonings result;

    for (const SubtypingReasoning& r : a)
    {
        if (r.variance == SubtypingVariance::Invariant)
            result.insert(r);
        else if (r.variance == SubtypingVariance::Covariant || r.variance == SubtypingVariance::Contravariant)
        {
            SubtypingReasoning inverseReasoning = SubtypingReasoning{
                r.subPath, r.superPath, r.variance == SubtypingVariance::Covariant ? SubtypingVariance::Contravariant : SubtypingVariance::Covariant
            };
            if (b.contains(inverseReasoning))
                result.insert(SubtypingReasoning{r.subPath, r.superPath, SubtypingVariance::Invariant});
            else
                result.insert(r);
        }

        if (result.size() >= size_t(FInt::LuauSubtypingReasoningLimit))
            return result;
    }

    for (const SubtypingReasoning& r : b)
    {
        if (r.variance == SubtypingVariance::Invariant)
            result.insert(r);
        else if (r.variance == SubtypingVariance::Covariant || r.variance == SubtypingVariance::Contravariant)
        {
            SubtypingReasoning inverseReasoning = SubtypingReasoning{
                r.subPath, r.superPath, r.variance == SubtypingVariance::Covariant ? SubtypingVariance::Contravariant : SubtypingVariance::Covariant
            };
            if (a.contains(inverseReasoning))
                result.insert(SubtypingReasoning{r.subPath, r.superPath, SubtypingVariance::Invariant});
            else
                result.insert(r);
        }

        if (result.size() >= size_t(FInt::LuauSubtypingReasoningLimit))
            return result;
    }

    return result;
}

SubtypingResult& SubtypingResult::andAlso(SubtypingResult other)
{
    // If the other result is not a subtype, we want to join all of its
    // reasonings to this one. If this result already has reasonings of its own,
    // those need to be attributed here whenever this _also_ failed.
    if (!other.isSubtype)
    {
        if (isSubtype)
            reasoning = std::move(other.reasoning);
        else
            // NOTE: This probably doesn't need to be two copies.
            reasoning = mergeReasonings(reasoning, other.reasoning);
    }

    isSubtype &= other.isSubtype;

    isErrorSuppressing |= other.isErrorSuppressing;
    normalizationTooComplex |= other.normalizationTooComplex;
    isCacheable &= other.isCacheable;
    restsOn = std::min(restsOn, other.restsOn);
    errors.insert(errors.end(), other.errors.begin(), other.errors.end());
    genericBoundsMismatches.insert(genericBoundsMismatches.end(), other.genericBoundsMismatches.begin(), other.genericBoundsMismatches.end());
    assumingConstraints |= other.assumingConstraints;

    return *this;
}

SubtypingResult& SubtypingResult::orElse(SubtypingResult other)
{
    // If this result is a subtype, we do not join the reasoning lists. If this
    // result is not a subtype, but the other is a subtype, we want to _clear_
    // our reasoning list. If both results are not subtypes, we join the
    // reasoning lists.
    if (!isSubtype)
    {
        if (other.isSubtype)
        {
            reasoning.clear();
            assumingConstraints = other.assumingConstraints;
        }
        else
        {
            reasoning = mergeReasonings(reasoning, other.reasoning);
            isErrorSuppressing |= other.isErrorSuppressing;
        }
    }
    else if (other.isSubtype)
    {
        assumingConstraints = assumingConstraints && other.assumingConstraints;
    }

    isSubtype |= other.isSubtype;
    normalizationTooComplex |= other.normalizationTooComplex;
    isCacheable &= other.isCacheable;
    restsOn = std::min(restsOn, other.restsOn);
    errors.insert(errors.end(), other.errors.begin(), other.errors.end());
    genericBoundsMismatches.insert(genericBoundsMismatches.end(), other.genericBoundsMismatches.begin(), other.genericBoundsMismatches.end());

    return *this;
}

SubtypingResult& SubtypingResult::withBothComponent(TypePath::Component component)
{
    return withSubComponent(component).withSuperComponent(std::move(component));
}

SubtypingResult& SubtypingResult::withSubComponent(TypePath::Component component)
{
    // Nothing reads the reasoning of a successful result: andAlso and orElse drop it, and negate
    // discards it.
    if (FFlag::LuauSubtypingSkipUnreadReasoning && isSubtype)
        return *this;

    if (reasoning.empty())
        reasoning.insert(SubtypingReasoning{Path(std::move(component)), TypePath::kEmpty});
    else
    {
        for (auto& r : reasoning)
            r.subPath = r.subPath.push_front(component);
    }

    return *this;
}

SubtypingResult& SubtypingResult::withSuperComponent(TypePath::Component component)
{
    if (FFlag::LuauSubtypingSkipUnreadReasoning && isSubtype)
        return *this;

    if (reasoning.empty())
        reasoning.insert(SubtypingReasoning{TypePath::kEmpty, Path(std::move(component))});
    else
    {
        for (auto& r : reasoning)
            r.superPath = r.superPath.push_front(component);
    }

    return *this;
}

SubtypingResult& SubtypingResult::withBothPath(TypePath::Path path)
{
    return withSubPath(path).withSuperPath(std::move(path));
}

SubtypingResult& SubtypingResult::withSubPath(TypePath::Path path)
{
    if (FFlag::LuauSubtypingSkipUnreadReasoning && isSubtype)
        return *this;

    if (reasoning.empty())
        reasoning.insert(SubtypingReasoning{std::move(path), TypePath::kEmpty});
    else
    {
        for (auto& r : reasoning)
            r.subPath = path.append(r.subPath);
    }

    return *this;
}

SubtypingResult& SubtypingResult::withSuperPath(TypePath::Path path)
{
    if (FFlag::LuauSubtypingSkipUnreadReasoning && isSubtype)
        return *this;

    if (reasoning.empty())
        reasoning.insert(SubtypingReasoning{TypePath::kEmpty, std::move(path)});
    else
    {
        for (auto& r : reasoning)
            r.superPath = path.append(r.superPath);
    }

    return *this;
}

SubtypingResult& SubtypingResult::withErrors(ErrorVec& err)
{
    for (TypeError& e : err)
        errors.emplace_back(e);
    return *this;
}

SubtypingResult& SubtypingResult::withError(TypeError err)
{
    errors.push_back(std::move(err));
    return *this;
}

SubtypingResult& SubtypingResult::withPropertyModifierViolation()
{
    for (auto& r : reasoning)
        r.isPropertyModifierViolation = true;
    return *this;
}

std::string explainPropertyModifierViolation(const Path& subPath)
{
    std::string propName = "a property";
    bool isReadOnly = true;
    bool renderedIndexerMismatch = false;
    std::optional<TypePath::Component> last = subPath.last();

    const TypePath::Property* property = last ? get_if<TypePath::Property>(&*last) : nullptr;
    const TypePath::TypeField* typeField = last ? get_if<TypePath::TypeField>(&*last) : nullptr;
    LUAU_ASSERT(property || (typeField && *typeField == TypePath::TypeField::IndexResult));

    std::string reason;

    if (typeField && *typeField == TypePath::TypeField::IndexResult)
    {
        reason = "the indexer is read-only in the latter type, but the former type requires a read-write indexer";
        renderedIndexerMismatch = true;
    }

    if (!renderedIndexerMismatch)
    {
        LUAU_ASSERT(property);
        if (property)
        {
            propName = "`" + property->name + "`";
            isReadOnly = property->isRead;
        }

        if (isReadOnly)
            reason = propName + " is a read-only property in the latter type, but the former type requires a read-write property";
        else
            reason = propName + " is a write-only property in the latter type, but the former type requires a read-write property";
    }

    return reason;
}

SubtypingResult& SubtypingResult::withAssumedConstraint(ConstraintV)
{
    assumingConstraints = true;
    return *this;
}

SubtypingResult SubtypingResult::negate(const SubtypingResult& result)
{
    return SubtypingResult{
        !result.isSubtype,
        result.normalizationTooComplex,
    };
}

struct ApplyMappedGenerics : Substitution
{
    NotNull<BuiltinTypes> builtinTypes;
    NotNull<TypeArena> arena;
    NotNull<InternalErrorReporter> iceReporter;

    NotNull<SubtypingEnvironment> env;

    ApplyMappedGenerics(
        NotNull<BuiltinTypes> builtinTypes,
        NotNull<TypeArena> arena,
        SubtypingEnvironment& env,
        NotNull<InternalErrorReporter> iceReporter
    )
        : Substitution(TxnLog::empty(), arena)
        , builtinTypes(builtinTypes)
        , arena(arena)
        , iceReporter(iceReporter.get())
        , env(NotNull{&env})
    {
    }

    bool isDirty(TypeId ty) override
    {
        return env->containsMappedType(ty);
    }

    bool isDirty(TypePackId tp) override
    {
        return env->containsMappedPack(tp);
    }

    TypeId clean(TypeId ty) override
    {
        const auto& [lowerBound, upperBound, _fresh, _instantiated] = env->getMappedTypeBounds(ty, NotNull{iceReporter});

        if (upperBound.empty() && lowerBound.empty())
        {
            // No bounds for the generic we're mapping.
            // In this case, unknown vs never is an arbitrary choice:
            // ie, does it matter if we map add<A, A> to add<unknown, unknown> or add<never, never> in the context of subtyping?
            // We choose unknown here, since it's closest to the original behavior.
            return builtinTypes->unknownType;
        }
        else if (!upperBound.empty())
        {
            IntersectionBuilder ib{arena, builtinTypes};
            for (TypeId ub : upperBound)
            {
                // NOTE: The original implementation skips over generic
                // types, but that seems incorrect to me.
                if (!get<GenericType>(ub))
                    ib.add(ub);
            }
            return ib.build();
        }
        else if (!lowerBound.empty())
        {
            UnionBuilder ub{arena, builtinTypes};
            for (TypeId lb : lowerBound)
            {
                // NOTE: The original implementation skips over generic
                // types, but that seems incorrect to me.
                if (!get<GenericType>(lb))
                    ub.add(lb);
            }
            return ub.build();
        }
        else
        {
            LUAU_ASSERT(!"Unreachable path");
            return builtinTypes->unknownType;
        }
    }

    TypePackId clean(TypePackId tp) override
    {
        const MappedGenericEnvironment::LookupResult result =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env->getPackBounds(tp) : env->DEPRECATED_lookupGenericPack(tp);

        if (const TypePackId* mappedGen = get_if<TypePackId>(&result))
            return *mappedGen;
        // Clean is only called when isDirty found a pack bound
        LUAU_ASSERT(!"Unreachable");
        return builtinTypes->anyTypePack;
    }

    bool ignoreChildren(TypeId ty) override
    {
        if (get<ExternType>(ty))
            return true;

        if (const FunctionType* f = get<FunctionType>(ty))
        {
            for (TypeId g : f->generics)
            {
                g = follow(g);
                if (FFlag::LuauReworkSubtypingSubstitutions2)
                {
                    if (env->isBound(g))
                    {
                        // We don't want to mutate the generics of a function that's being subtyped
                        return true;
                    }
                }
                else
                {
                    if (const std::vector<SubtypingEnvironment::GenericBounds>* bounds = env->DEPRECATED_mappedGenerics.find(g);
                        bounds && !bounds->empty())
                    {
                        // We don't want to mutate the generics of a function that's being subtyped
                        return true;
                    }
                }
            }
        }

        return ty->persistent;
    }
    bool ignoreChildren(TypePackId ty) override
    {
        return ty->persistent;
    }
};

SubtypingEnvironment::SubtypingEnvironment()
    : frames{MappingFrame{}}
{
}

MappingFrame& SubtypingEnvironment::currentFrame()
{
    return frames.back();
}

const MappingFrame& SubtypingEnvironment::currentFrame() const
{
    return frames.back();
}

void SubtypingEnvironment::pushFrame(const TypeIds& types, const std::vector<TypePackId>& packs, bool instantiated)
{
    MappingFrame& newFrame = frames.emplace_back();

    for (TypeId ty : types)
    {
        newFrame.types.try_insert(ty, GenericBounds{{}, {}, /*fresh*/ true, instantiated});
        mappedTypes.insert(ty);
    }

    for (TypePackId tp: packs)
        newFrame.packs.try_insert(tp, PackBinding{std::nullopt, /*fresh*/ true});
}

void SubtypingEnvironment::popFrame()
{
    LUAU_ASSERT(frames.size() > 1);
    frames.pop_back();
}

void SubtypingEnvironment::commitFrame()
{
    LUAU_ASSERT(frames.size() > 1);

    const MappingFrame& frame = frames.back();
    MappingFrame& parentFrame = frames[frames.size() - 2];

    // Fresh bindings on the top frame are about to disappear.  Non-fresh entries are overlays atop
    // a generic that's fresh in an upper frame.  If any non-fresh generics refer to fresh generics,
    // propagate their constraints upward.
    auto project = [&](TypeId owner, const GenericBounds& bounds, GenericBounds& parentBounds, TypeIds GenericBounds::* side)
    {
        const TypeIds& source = bounds.*side;
        TypeIds& target = parentBounds.*side;
        std::vector<TypeId> work(source.begin(), source.end());
        DenseHashSet<TypeId> seen;

        while (!work.empty())
        {
            TypeId ty = work.back();
            work.pop_back();

            if (ty == owner || !seen.try_insert(ty))
                continue;

            // `ty` is a fresh generic that appears in the bounds of `owner`.  Propagate its bounds
            // upward.
            if (const GenericBounds* local = frame.types.find(ty); local && local->fresh)
            {
                const TypeIds& next = local->*side;
                work.insert(work.end(), next.begin(), next.end());
            }
            else
                target.insert(ty);
        }
    };

    for (const auto& [ty, bounds] : frame.types)
    {
        if (bounds.fresh)
            continue;

        GenericBounds& parentBounds = parentFrame.types[ty];
        project(ty, bounds, parentBounds, &GenericBounds::lowerBound);
        project(ty, bounds, parentBounds, &GenericBounds::upperBound);
    }

    // Propagate pack constraints upward.  Packs don't have bounds, so this is much more
    // straightforward than it is for types.
    for (const auto& [tp, binding] : frame.packs)
    {
        PackBinding& target = parentFrame.packs[tp];
        target.fresh |= binding.fresh;
        if (binding.binding)
            target.binding = binding.binding;
    }

    // A committed bound or pack can still refer to this clone by ID.
    for (const auto& [ty, bounds] : frame.types)
    {
        if (bounds.fresh && bounds.instantiated)
            parentFrame.types.try_insert(ty, bounds);
    }
}

bool SubtypingEnvironment::hasBindableTypes() const
{
    for (const MappingFrame& frame : frames)
    {
        if (!frame.types.empty())
            return true;
    }

    return false;
}

bool SubtypingEnvironment::hasBindablePacks() const
{
    for (const MappingFrame& frame : frames)
    {
        if (!frame.packs.empty())
            return true;
    }

    return false;
}

template <typename F>
void SubtypingEnvironment::forEachLocalGeneric(F f)
{
    for (const auto& [ty, bounds] : currentFrame().types)
    {
        if (bounds.fresh)
            f(ty);
    }
}

bool SubtypingEnvironment::isBound(TypeId ty) const
{
    for (const MappingFrame& frame : frames)
    {
        if (frame.types.contains(ty))
            return true;
    }

    return false;
}

bool SubtypingEnvironment::isBound(TypePackId ty) const
{
    for (const MappingFrame& frame : frames)
    {
        if (frame.packs.contains(ty))
            return true;
    }

    return false;
}

std::optional<SubtypingEnvironment::GenericBounds> SubtypingEnvironment::getBounds(TypeId ty) const
{
    bool hasBounds = false;
    GenericBounds result;

    for (auto frame = frames.rbegin(); frame != frames.rend(); ++frame)
    {
        if (const GenericBounds* frameBounds = frame->types.find(ty))
        {
            hasBounds = true;
            result.upperBound.insert(frameBounds->upperBound.begin(), frameBounds->upperBound.end());
            result.lowerBound.insert(frameBounds->lowerBound.begin(), frameBounds->lowerBound.end());

            if (frameBounds->fresh)
                break;
        }
    }

    if (hasBounds)
        return result;
    else
        return std::nullopt;
}

bool SubtypingEnvironment::wasMappedType(TypeId ty) const
{
    return mappedTypes.contains(ty);
}

SubtypingEnvironment::LookupResult SubtypingEnvironment::getPackBounds(TypePackId tp) const
{
    tp = follow(tp);

    for (auto frame = frames.rbegin(); frame != frames.rend(); ++frame)
    {
        if (const PackBinding* binding = frame->packs.find(tp))
        {
            if (binding->binding)
                return *binding->binding;
            return Unmapped{};
        }
    }

    if (parent)
        return parent->getPackBounds(tp);

    return NotBindable{};
}

/**
 * Copies bounds from one generic to another.
 *
 * @param here A GenericType.
 * @param there Another GenericType
 * @param boundsToUpdate Either the upper or lower bound of `here`
 * @param firstBoundsToCheck Either the upper or lower bound of `there`
 * @param secondBoundsToCheck Either the lower or upper bound of `there`
 *
 * This function first attempts to copy types from `firstBoundsToCheck` into `boundsToUpdate`.  It
 * avoids inserting `here` to prevent cyclic bounds from arising.
 *
 * If no types are introduced by the prior step, the function copies types from
 * `secondBoundsToCheck`.
 *
 * If, after that, no types have been copied, `there` is inserted into the bounds.
 */
static void maybeUpdateBounds(
    TypeId here,
    TypeId there,
    TypeIds& boundsToUpdate,
    const TypeIds& firstBoundsToCheck,
    const TypeIds& secondBoundsToCheck
)
{
    bool boundsChanged = false;

    for (const TypeId t : firstBoundsToCheck)
    {
        if (t != here) // We don't want to bound a generic by itself, ie A <: A
        {
            boundsToUpdate.insert(t);
            boundsChanged = true;
        }
    }

    if (boundsChanged)
        return;

    for (const TypeId t : secondBoundsToCheck)
    {
        if (t != here)
        {
            boundsToUpdate.insert(t);
            boundsChanged = true;
        }
    }

    if (boundsChanged)
        return;

    if (here != there)
        boundsToUpdate.insert(there);
}

void SubtypingEnvironment::bindGeneric(TypeId subTy, TypeId superTy)
{
    LUAU_ASSERT(FFlag::LuauReworkSubtypingSubstitutions2);

    subTy = follow(subTy);
    superTy = follow(superTy);
    std::optional<SubtypingEnvironment::GenericBounds> originalSubTyBounds;

    auto& frame = currentFrame();
    if (isBound(subTy))
    {
        // Subtlety: operator[] is the thing that creates fresh GenericBounds with fresh=false.
        GenericBounds* subBounds = &frame.types[subTy];
        subBounds->upperBound.insert(superTy);
    }

    if (isBound(superTy))
    {
        // Subtlety: operator[] is the thing that creates fresh GenericBounds with fresh=false.
        GenericBounds* superBounds = &frame.types[superTy];
        superBounds->lowerBound.insert(subTy);
    }
}

bool SubtypingEnvironment::bindPack(TypePackId bindee, TypePackId binder)
{
    if (bindee == binder)
        return true;

    if (!is<GenericTypePack>(bindee))
    {
        LUAU_ASSERT(!"bindGeneric should not be called with a non-generic type pack");
        return false;
    }

    const LookupResult current = getPackBounds(bindee);
    if (!isBound(bindee) || !get_if<Unmapped>(&current))
        return false;

    // Pack aliases remain in the environment after commit, so reject
    // cycles before installing a new edge.
    DenseHashSet<TypePackId> seen;
    TypePackId tp = follow(binder);
    while (true)
    {
        if (tp == bindee || !seen.try_insert(tp))
            return false;

        if (const TypePack* pack = get<TypePack>(tp); pack && pack->tail)
            tp = follow(*pack->tail);
        else if (is<GenericTypePack>(tp))
        {
            const LookupResult next = getPackBounds(tp);
            if (const TypePackId* assignment = get_if<TypePackId>(&next))
                tp = follow(*assignment);
            else
                break;
        }
        else
            break;
    }

    currentFrame().packs[bindee].binding = binder;
    return true;
}

namespace
{

// Replaces occurrences of the provided generics and packs with clones. We use these pointer
// identities of these clones to distinguish between different instantiations of the same generic.
struct FreshenSubtypingGenerics : Substitution
{
    const TypeIds& generics;
    const std::vector<TypePackId>& packs;
    DenseHashMap<TypeId, TypeId> instances;
    DenseHashMap<TypePackId, TypePackId> packInstances;

    FreshenSubtypingGenerics(NotNull<TypeArena> arena, const TypeIds& generics, const std::vector<TypePackId>& packs)
        : Substitution(TxnLog::empty(), arena)
        , generics(generics)
        , packs(packs)
    {
    }

    bool ignoreChildren(TypeId ty) override
    {
        if (is<ExternType>(ty))
            return true;
        else if (const auto* fn = get<FunctionType>(ty))
        {
            // A recursive reference still denotes the polymorphic function.
            for (TypeId g : fn->generics)
            {
                if (generics.contains(follow(g)))
                    return true;
            }
            for (TypePackId g : fn->genericPacks)
            {
                if (isDirty(follow(g)))
                    return true;
            }
        }

        return false;
    }

    bool isDirty(TypeId ty) override
    {
        return generics.contains(ty);
    }

    bool isDirty(TypePackId tp) override
    {
        return std::find(packs.begin(), packs.end(), tp) != packs.end();
    }

    TypeId clean(TypeId ty) override
    {
        if (const TypeId* found = instances.find(ty))
            return *found;
        TypeId instance = addType(*get<GenericType>(ty));
        instances[ty] = instance;
        return instance;
    }

    TypePackId clean(TypePackId tp) override
    {
        if (const TypePackId* found = packInstances.find(tp))
            return *found;
        TypePackId instance = addTypePack(*get<GenericTypePack>(tp));
        packInstances[tp] = instance;
        return instance;
    }
};

struct FramePusher
{
    FramePusher(SubtypingEnvironment* env, const TypeIds& types, const std::vector<TypePackId>& packs, bool instantiated = false)
        : env(env)
    {
        env->pushFrame(types, packs, instantiated);
    }

    FramePusher(const FramePusher&) = delete;
    FramePusher& operator=(const FramePusher&) = delete;

    ~FramePusher()
    {
        env->popFrame();
    }

private:
    NotNull<SubtypingEnvironment> env;
};

struct SeenSetCacheSnapshot
{
    explicit SeenSetCacheSnapshot(SubtypingEnvironment& env)
        : cache(env.seenSetCache)
    {
        std::swap(cache, saved);
    }

    SeenSetCacheSnapshot(const SeenSetCacheSnapshot&) = delete;
    SeenSetCacheSnapshot& operator=(const SeenSetCacheSnapshot&) = delete;
    SeenSetCacheSnapshot(SeenSetCacheSnapshot&&) = delete;
    SeenSetCacheSnapshot& operator=(SeenSetCacheSnapshot&&) = delete;

    ~SeenSetCacheSnapshot()
    {
        std::swap(cache, saved);
    }

private:
    SubtypingEnvironment::SeenSetCache& cache;
    SubtypingEnvironment::SeenSetCache saved;
};

}

std::optional<TypeId> SubtypingEnvironment::applyMappedGenerics(
    NotNull<BuiltinTypes> builtinTypes,
    NotNull<TypeArena> arena,
    TypeId ty,
    NotNull<InternalErrorReporter> iceReporter
)
{
    ApplyMappedGenerics amg{builtinTypes, arena, *this, iceReporter};
    return amg.substitute(ty);
}

std::optional<TypeId> SubtypingEnvironment::tryFindSubstitution(TypeId ty) const
{
    if (const TypeId* it = substitutions.find(ty))
        return *it;

    if (parent)
        return parent->tryFindSubstitution(ty);

    return std::nullopt;
}

const SubtypingResult* SubtypingEnvironment::tryFindSubtypingResult(std::pair<TypeId, TypeId> subAndSuper) const
{
    if (const auto it = seenSetCache.find(subAndSuper))
        return it;

    if (parent)
        return parent->tryFindSubtypingResult(subAndSuper);

    return nullptr;
}

bool SubtypingEnvironment::containsMappedType(TypeId ty) const
{
    ty = follow(ty);
    if (FFlag::LuauReworkSubtypingSubstitutions2)
    {
        if (isBound(ty))
            return true;
    }
    else
    {
        if (const auto bounds = DEPRECATED_mappedGenerics.find(ty); bounds && !bounds->empty())
            return true;
    }

    if (parent)
        return parent->containsMappedType(ty);

    return false;
}

bool SubtypingEnvironment::containsMappedPack(TypePackId tp) const
{
    if (FFlag::LuauReworkSubtypingSubstitutions2)
    {
        if (const LookupResult lookupResult = getPackBounds(tp); get_if<TypePackId>(&lookupResult))
            return true;
    }
    else
    {
        if (const MappedGenericEnvironment::LookupResult lookupResult = DEPRECATED_mappedGenericPacks.lookupGenericPack(tp); get_if<TypePackId>(&lookupResult))
            return true;
    }

    if (parent)
        return parent->containsMappedPack(tp);

    return false;
}

SubtypingEnvironment::GenericBounds SubtypingEnvironment::getMappedTypeBounds(TypeId ty, NotNull<InternalErrorReporter> iceReporter) const
{
    ty = follow(ty);
    if (FFlag::LuauReworkSubtypingSubstitutions2)
    {
        if (const std::optional<GenericBounds> bounds = getBounds(ty))
            return *bounds;
    }
    else
    {
        const std::vector<GenericBounds>* bounds = DEPRECATED_mappedGenerics.find(ty);
        if (bounds && !bounds->empty())
            return bounds->back();
    }

    if (parent)
        return parent->getMappedTypeBounds(ty, iceReporter);

    LUAU_ASSERT(!"Use containsMappedType before asking for bounds!");
    iceReporter->ice("Trying to access bounds for a type with no in-scope bounds");
}

MappedGenericEnvironment::LookupResult SubtypingEnvironment::DEPRECATED_lookupGenericPack(TypePackId tp) const
{
    LUAU_ASSERT(!FFlag::LuauReworkSubtypingSubstitutions2);

    MappedGenericEnvironment::LookupResult result = DEPRECATED_mappedGenericPacks.lookupGenericPack(tp);
    if (get_if<TypePackId>(&result))
        return result;
    else if (parent)
        return parent->DEPRECATED_lookupGenericPack(tp);
    else
        return result;
}

Subtyping::Subtyping(
    NotNull<BuiltinTypes> builtinTypes,
    NotNull<TypeArena> typeArena,
    NotNull<Normalizer> normalizer,
    NotNull<TypeFunctionRuntime> typeFunctionRuntime,
    NotNull<InternalErrorReporter> iceReporter
)
    : builtinTypes(builtinTypes)
    , arena(typeArena)
    , normalizer(normalizer)
    , typeFunctionRuntime(typeFunctionRuntime)
    , iceReporter(iceReporter)
{
}

SubtypingResult Subtyping::isSubtype(TypeId subTy, TypeId superTy, NotNull<Scope> scope)
{
    SubtypingEnvironment env;
    int iterationCount = 0;

    if (FFlag::LuauSubtypingSharedIterationCount)
        env.iterationCount = &iterationCount;

    SubtypingResult result = isCovariantWith(env, subTy, superTy, scope);

    if (result.normalizationTooComplex)
    {
        if (result.isCacheable && !FFlag::LuauFixRecursiveExternSubtyping)
            resultCache[{subTy, superTy}] = result;

        return result;
    }

    if (!FFlag::LuauReworkSubtypingSubstitutions2)
    {
        for (const auto& [_, bounds] : env.DEPRECATED_mappedGenerics)
            LUAU_ASSERT(bounds.empty());
    }

    /* TODO: We presently don't store subtype test results in the persistent
     * cache if the left-side type is a generic function.
     *
     * The implementation would be a bit tricky and we haven't seen any material
     * impact on benchmarks.
     *
     * What we would want to do is to remember points within the type where
     * mapped generics are introduced.  When all the contingent generics are
     * introduced at which we're doing the test, we can mark the result as
     * cacheable.
     */

    // With LuauFixRecursiveExternSubtyping, cache() has already stored it.
    if (result.isCacheable && !FFlag::LuauFixRecursiveExternSubtyping)
        resultCache[{subTy, superTy}] = result;

    return result;
}

SubtypingResult Subtyping::isSubtype(TypePackId subTp, TypePackId superTp, NotNull<Scope> scope, const std::vector<TypeId>& bindableGenerics)
{
    const std::vector<TypePackId> bindableGenericPacks;
    return isSubtype(subTp, superTp, scope, bindableGenerics, bindableGenericPacks);
}

SubtypingResult Subtyping::isSubtype(
    TypePackId subTp,
    TypePackId superTp,
    NotNull<Scope> scope,
    const std::vector<TypeId>& bindableGenerics, // FIXME?  Change this argument type to TypeIds
    const std::vector<TypePackId>& bindableGenericPacks
)
{
    SubtypingEnvironment env;
    int iterationCount = 0;
    if (FFlag::LuauSubtypingSharedIterationCount)
        env.iterationCount = &iterationCount;

    SubtypingResult result;
    if (FFlag::LuauReworkSubtypingSubstitutions2)
    {
        FramePusher fp{&env, TypeIds(bindableGenerics.begin(), bindableGenerics.end()), bindableGenericPacks};

        result = isCovariantWith(env, subTp, superTp, scope);

        if (result.isSubtype && !result.normalizationTooComplex)
            result.andAlso(finalizeFrame(env, scope));
    }
    else
    {
        for (TypeId g : bindableGenerics)
            env.DEPRECATED_mappedGenerics[follow(g)] = {SubtypingEnvironment::GenericBounds{}};

        env.DEPRECATED_mappedGenericPacks.pushFrame(bindableGenericPacks);

        result = isCovariantWith(env, subTp, superTp, scope);

        for (TypeId bg : bindableGenerics)
        {
            bg = follow(bg);

            LUAU_ASSERT(env.DEPRECATED_mappedGenerics.contains(bg));

            if (const std::vector<SubtypingEnvironment::GenericBounds>* bounds = env.DEPRECATED_mappedGenerics.find(bg))
            {
                // Bounds should have exactly one entry
                LUAU_ASSERT(bounds->size() == 1);
                if (bounds->empty())
                    continue;
                if (const GenericType* gen = get<GenericType>(bg))
                    result.andAlso(checkGenericBounds(bounds->back(), env, scope, gen->name));
            }
        }
    }

    return result;
}

static bool hasMappedGenericBounds(const SubtypingEnvironment& env, TypeId subTy, TypeId superTy)
{
    const auto hasBounds = [&](TypeId ty)
    {
        if (!is<GenericType>(ty))
            return false;

        return env.isBound(ty);
    };

    const auto DEPRECATED_hasBounds = [&](TypeId ty)
    {
        if (!is<GenericType>(ty))
            return false;

        const std::vector<SubtypingEnvironment::GenericBounds>* bounds = env.DEPRECATED_mappedGenerics.find(ty);
        return bounds && !bounds->empty();
    };

    if (FFlag::LuauReworkSubtypingSubstitutions2)
        return hasBounds(subTy) || hasBounds(superTy);
    else
        return DEPRECATED_hasBounds(subTy) || DEPRECATED_hasBounds(superTy);
}

static int getIterationCount(const SubtypingEnvironment& env)
{
    return FFlag::LuauSubtypingSharedIterationCount ? *env.iterationCount : env.iterationCount_DEPRECATED;
}

static bool dependsOnActiveSubstitution(const SubtypingEnvironment& env, const TypeIds& tables)
{
    return std::any_of(
        tables.begin(),
        tables.end(),
        [&](TypeId ty)
        {
            return env.tryFindSubstitution(ty).value_or(nullptr) != nullptr;
        }
    );
}

SubtypingResult Subtyping::cache(SubtypingEnvironment& env, SubtypingResult result, TypeId subTy, TypeId superTy, size_t provisionalBefore)
{
    const std::pair<TypeId, TypeId> p{subTy, superTy};

    const bool usedOwnReceiver = pendingResultCacheDeps.contains(superTy);
    pendingResultCacheDeps.erase(superTy);

    // Extern-to-table comparisons bind their own receiver, so independent
    // results can be reused across sibling nodes. Other comparisons made
    // while a receiver is bound stay local to that receiver.
    // The comparison may have bound either type to another one.
    const bool isShared =
        is<ExternType>(follow(subTy)) && is<TableType>(follow(superTy)) && !dependsOnActiveSubstitution(env, pendingResultCacheDeps);

    if (FFlag::LuauFixRecursiveExternSubtyping)
    {
        // A success that only assumed itself is final.
        const size_t depth = seenTypes.size();
        if (result.isSubtype && result.restsOn >= depth)
            result.restsOn = SubtypingResult::kNoAssumption;

        // Results that assumed this one now rest on whatever this one rests on. A shared result must also hold without
        // the receiver that this one may have used, so it waits until the comparison with that receiver is done.
        const auto settle = [&](const std::pair<TypeId, TypeId>& inner)
        {
            bool isFinal = true;
            for (auto* cacheMap : {&receiverScope.cache, &resultCache})
            {
                SubtypingResult* cached = cacheMap->find(inner);
                if (!cached || cached->restsOn == SubtypingResult::kNoAssumption)
                    continue;

                // A failure stays a failure without the assumption, but it can lack some reasons, so it is computed again.
                // After many steps that takes too long, and it is kept until the outermost comparison is done.
                if (!result.isSubtype && !cached->isSubtype && depth > 1 && getIterationCount(env) >= FInt::LuauSubtypingRetryFailuresLimit)
                {
                    cached->restsOn = 1;
                    isFinal = false;
                    continue;
                }

                const bool inShared = cacheMap == &resultCache;
                if (!result.isSubtype || !result.isCacheable || (inShared && usedOwnReceiver))
                {
                    cacheMap->erase(inner);
                    continue;
                }

                if (cached->restsOn >= depth)
                    cached->restsOn = inShared && !isShared ? std::min(result.restsOn, receiverScope.depth) : result.restsOn;

                isFinal &= cached->restsOn == SubtypingResult::kNoAssumption;
            }
            return isFinal;
        };

        provisionalResults.erase(
            std::remove_if(provisionalResults.begin() + provisionalBefore, provisionalResults.end(), settle), provisionalResults.end()
        );
    }

    // A failure that rests on an assumption can lack some reasons, so it isn't kept after the outermost comparison.
    if (result.isCacheable && (result.restsOn == SubtypingResult::kNoAssumption || seenTypes.size() > 1))
    {
        auto& cacheMap = receiverScope.table && !isShared ? receiverScope.cache : resultCache;
        cacheMap[p] = result;
        if (FFlag::LuauFixRecursiveExternSubtyping && &cacheMap == &resultCache)
            resultCacheDeps[p] = pendingResultCacheDeps;
        if (result.restsOn != SubtypingResult::kNoAssumption)
            provisionalResults.push_back(p);
    }

    if (receiverScope.table)
        receiverScope.foreignTables.insert(pendingResultCacheDeps.begin(), pendingResultCacheDeps.end());

    pendingResultCacheDeps.clear();
    return result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, TypeId subTy, TypeId superTy, NotNull<Scope> scope)
{
    NonExceptionalRecursionLimiter nerl(&normalizer->sharedState->counters.recursionCount);
    if (!nerl.isOk(DFInt::LuauSubtypingRecursionLimit))
        return SubtypingResult{false, true};

    if (FFlag::LuauSubtypingSharedIterationCount)
    {
        LUAU_ASSERT(env.iterationCount);
        *env.iterationCount += 1;
        if (FInt::LuauSubtypingIterationLimit > 0 && *env.iterationCount >= FInt::LuauSubtypingIterationLimit)
            return SubtypingResult{false, true};
    }
    else
    {
        env.iterationCount_DEPRECATED++;
        if (FInt::LuauSubtypingIterationLimit > 0 && env.iterationCount_DEPRECATED >= FInt::LuauSubtypingIterationLimit)
            return SubtypingResult{false, true};
    }


    subTy = follow(subTy);
    superTy = follow(superTy);

    // A table on the left may stand in for the extern currently implementing it.
    // Leave a table on the right structural so recursive reads check the actual
    // field type instead of treating the field as the enclosing cycle.
    if (receiverScope.table && is<TableType>(subTy))
        receiverScope.foreignTables.insert(subTy);

    if (std::optional<TypeId> subIt = env.tryFindSubstitution(subTy); subIt && *subIt)
        subTy = *subIt;

    if (!FFlag::LuauFixRecursiveExternSubtyping)
    {
        if (std::optional<TypeId> superIt = env.tryFindSubstitution(superTy); superIt && *superIt)
            subTy = *superIt;
    }

    if (receiverScope.table)
    {
        if (const SubtypingResult* local = receiverScope.cache.find({subTy, superTy}))
            return *local;
    }

    const SubtypingResult* cachedResult = resultCache.find({subTy, superTy});
    if (cachedResult && receiverScope.table)
    {
        const TypeIds& deps = resultCacheDeps[{subTy, superTy}];
        if (is<ExternType>(subTy) && is<TableType>(superTy) && !dependsOnActiveSubstitution(env, deps))
            receiverScope.foreignTables.insert(deps.begin(), deps.end());
        else
            cachedResult = nullptr;
    }
    if (cachedResult)
        return *cachedResult;

    // seenSetCache keeps assumptions that may have failed. Comparisons that involve extern types only
    // use it once they have taken many steps, so that they don't become too complex.
    // LuauReworkSubtypingSubstitutions2 clears it after every option of a union, so there it rarely helps.
    const bool isExact = (receiverScope.table || (FFlag::LuauFixRecursiveExternSubtyping && is<ExternType>(subTy))) &&
                         (FFlag::LuauReworkSubtypingSubstitutions2 || getIterationCount(env) < FInt::LuauSubtypingExactIterationLimit);

    cachedResult = env.tryFindSubtypingResult({subTy, superTy});
    if (cachedResult && !isExact)
    {
        return *cachedResult;
    }

    // TODO: Do we care about returning a proof that this is error-suppressing?
    // e.g. given `a | error <: a | error` where both operands are pointer equal,
    // then should it also carry the information that it's error-suppressing?
    // If it should, then `error <: error` should also do the same.
    if (subTy == superTy)
        return {true};

    std::pair<TypeId, TypeId> typePair{subTy, superTy};
    if (!seenTypes.try_insert(typePair))
    {
        /* TODO: Caching results for recursive types is really tricky to think
         * about.
         *
         * We'd like to cache at the outermost level where we encounter the
         * recursive type, but we do not want to cache interior results that
         * involve the cycle.
         *
         * Presently, we stop at cycles and assume that the subtype check will
         * succeed because we'll eventually get there if it won't. However, if
         * that cyclic type turns out not to have the asked-for subtyping
         * relation, then all the intermediate cached results that were
         * contingent on that assumption need to be evicted from the cache, or
         * not entered into the cache, or something.
         *
         * For now, we do the conservative thing and refuse to cache anything
         * that touches a cycle.
         */
        SubtypingResult res;
        res.isSubtype = true;
        if (isExact)
        {
            res.restsOn = seenDepths[typePair];
            return res;
        }
        res.isCacheable = false;

        env.seenSetCache[typePair] = res;

        return res;
    }

    ScopedSeenSet ssp{seenTypes, typePair};
    if (FFlag::LuauFixRecursiveExternSubtyping)
        seenDepths[typePair] = seenTypes.size();
    const size_t provisionalBefore = provisionalResults.size();

    SubtypingResult result;

    if (FFlag::LuauErrorSuppressionIncludedInGenerics && (is<NeverType>(subTy) || is<UnknownType>(superTy)))
    {
        bool errorSuppressing = is<ErrorType>(subTy);
        result.isSubtype = !errorSuppressing;
        result.isErrorSuppressing = errorSuppressing;
    }
    else if (get2<FreeType, FreeType>(subTy, superTy))
    {
        // Any two free types are potentially subtypes of one another because
        // both of them could be narrowed to never.
        result = {true};
        result.assumingConstraints = true;
    }
    else if (auto superFree = get<FreeType>(superTy))
    {
        // FIXME CLI-185582: See comment below with the same ticket number.

        // Given SubTy <: (LB <: SuperTy <: UB)
        //
        // If SubTy <: UB, then it is possible that SubTy <: SuperTy.
        // If SubTy </: UB, then it is definitely the case that SubTy </: SuperTy.
        //
        // It's always possible for SuperTy's upper bound to later be
        // constrained, so this relation may not actually hold.

        result = isCovariantWith(env, subTy, superFree->upperBound, scope);

        if (result.isSubtype)
        {
            result.assumingConstraints = true;
        }
    }
    else if (auto subFree = get<FreeType>(subTy))
    {
        // FIXME CLI-185582: When combined with unification via subtyping, this
        // can allow generics to appear upper bounds, but unless this is used
        // to resolve function calls (which the linked ticket is for) said
        // generics will be from within the scope of said generic, for example:
        //
        //  local function foo<T>(x): T
        //      -- `T` will appear in the upper bound of `x`, but that's
        //      -- fine, as we are within the scope of T
        //      return x
        //  end

        // Given (LB <: SubTy <: UB) <: SuperTy
        //
        // If UB <: SuperTy, then it is certainly the case that SubTy <: SuperTy.
        // If SuperTy <: UB and LB <: SuperTy, then it is possible that UB will later be narrowed such that SubTy <: SuperTy.
        // If LB </: SuperTy, then SubTy </: SuperTy

        const SubtypingResult lower = isCovariantWith(env, subFree->lowerBound, superTy, scope);
        result = {lower.isSubtype};
        result.assumingConstraints = lower.isSubtype;
        result.restsOn = lower.restsOn;
    }
    else if ((is<BlockedType>(subTy) || is<BlockedType>(superTy)))
    {
        result = {true};
        result.assumingConstraints = true;
    }
    // TODO: These branches are entirely incorrect. We should never consider
    // generic types to "always" be a sub type or super type of another type
    // in a given scope.
    else if (auto subGeneric = get<GenericType>(subTy); subGeneric && subsumes(subGeneric->scope, scope))
        return isCovariantWith(env, builtinTypes->neverType, superTy, scope);
    else if (auto superGeneric = get<GenericType>(superTy); superGeneric && subsumes(superGeneric->scope, scope))
        return isCovariantWith(env, subTy, builtinTypes->unknownType, scope);
    else if (FFlag::LuauErrorSuppressionIncludedInGenerics && hasMappedGenericBounds(env, subTy, superTy))
    {
        result.isSubtype = bindGeneric(env, subTy, superTy);
        result.isCacheable = false;
    }
    else if (get<AnyType>(superTy))
        result = {true};

    // We have added this as an exception - the set of inhabitants of any is exactly the set of inhabitants of unknown (since error has no
    // inhabitants). any = err | unknown, so under semantic subtyping, {} U unknown = unknown
    else if (get<AnyType>(subTy) && get<UnknownType>(superTy))
        result = {true};
    else if (get<AnyType>(subTy))
    {
        // any = unknown | error, so we rewrite this to match.
        // As per TAPL: A | B <: T iff A <: T && B <: T
        result =
            isCovariantWith(env, builtinTypes->unknownType, superTy, scope).andAlso(isCovariantWith(env, builtinTypes->errorType, superTy, scope));
        result.isErrorSuppressing = true;
    }
    else if (!FFlag::LuauErrorSuppressionIncludedInGenerics && get<UnknownType>(superTy) && !get<UnionType>(subTy) && !get<IntersectionType>(subTy))
    {
        LUAU_ASSERT(!get<AnyType>(subTy));          // TODO: replace with ice.
        LUAU_ASSERT(!get<UnionType>(subTy));        // TODO: replace with ice.
        LUAU_ASSERT(!get<IntersectionType>(subTy)); // TODO: replace with ice.

        bool errorSuppressing = nullptr != get<ErrorType>(subTy);
        result.isSubtype = !errorSuppressing;
        result.isErrorSuppressing = errorSuppressing;
    }
    else if (!FFlag::LuauErrorSuppressionIncludedInGenerics && get<NeverType>(subTy))
        result = {true};
    else if (get<ErrorType>(superTy))
        result = {false};
    else if (get<ErrorType>(subTy))
    {
        result = {true};
        result.isErrorSuppressing = true;
    }
    else if (auto subTypeFunctionInstance = get<TypeFunctionInstanceType>(subTy))
    {
        bool mappedGenericsApplied = false;
        if (auto substSubTy = env.applyMappedGenerics(builtinTypes, arena, subTy, iceReporter))
        {
            mappedGenericsApplied = *substSubTy != subTy;
            subTypeFunctionInstance = get<TypeFunctionInstanceType>(*substSubTy);
        }

        result = isCovariantWith(env, subTypeFunctionInstance, superTy, scope);
        result.isCacheable = !mappedGenericsApplied;
    }
    else if (auto superTypeFunctionInstance = get<TypeFunctionInstanceType>(superTy))
    {
        bool mappedGenericsApplied = false;
        if (auto substSuperTy = env.applyMappedGenerics(builtinTypes, arena, superTy, iceReporter))
        {
            mappedGenericsApplied = *substSuperTy != superTy;
            superTypeFunctionInstance = get<TypeFunctionInstanceType>(*substSuperTy);
        }

        result = isCovariantWith(env, subTy, superTypeFunctionInstance, scope);
        result.isCacheable = !mappedGenericsApplied;
    }
    else if (get<GenericType>(subTy) || get<GenericType>(superTy))
    {
        if (FFlag::LuauReworkSubtypingSubstitutions2)
        {
            if (env.isBound(subTy))
            {
                bool ok = bindGeneric(env, subTy, superTy);
                result.isSubtype = ok;
                result.isCacheable = false;
            }
            if (env.isBound(superTy))
            {
                bool ok = bindGeneric(env, subTy, superTy);
                result.isSubtype = ok;
                result.isCacheable = false;
            }
        }
        else
        {
            if (const auto subBounds = env.DEPRECATED_mappedGenerics.find(subTy); subBounds && !subBounds->empty())
            {
                bool ok = bindGeneric(env, subTy, superTy);
                result.isSubtype = ok;
                result.isCacheable = false;
            }
            else if (const auto superBounds = env.DEPRECATED_mappedGenerics.find(superTy); superBounds && !superBounds->empty())
            {
                bool ok = bindGeneric(env, subTy, superTy);
                result.isSubtype = ok;
                result.isCacheable = false;
            }
        }
    }
    else if (auto p = get2<UnionType, UnionType>(subTy, superTy))
    {
        result = isCovariantWith(env, p.first, p.second, scope);
        if (!result.isSubtype && !result.normalizationTooComplex)
            result = trySemanticSubtyping(env, subTy, superTy, scope, result);
    }
    else if (auto subUnion = get<UnionType>(subTy))
        result = isCovariantWith(env, subUnion, superTy, scope);
    else if (auto superUnion = get<UnionType>(superTy))
    {
        result = isCovariantWith(env, subTy, superUnion, scope);
        if (!result.isSubtype && !result.normalizationTooComplex)
            result = trySemanticSubtyping(env, subTy, superTy, scope, result);
    }
    else if (auto superIntersection = get<IntersectionType>(superTy))
        result = isCovariantWith(env, subTy, superIntersection, scope);
    else if (auto subIntersection = get<IntersectionType>(subTy))
    {
        result = isCovariantWith(env, subIntersection, superTy, scope);
        if (!result.isSubtype && !result.normalizationTooComplex)
            result = trySemanticSubtyping(env, subTy, superTy, scope, result);
    }
    else if (auto p = get2<NegationType, NegationType>(subTy, superTy))
    {
        // We use `isContravariantWith` here in order to make sure that the
        // type paths still look coherent.
        result = isContravariantWith(env, p.first->ty, p.second->ty, scope).withBothComponent(TypePath::TypeField::Negated);
    }
    else if (auto subNegation = get<NegationType>(subTy))
    {
        result = isCovariantWith(env, subNegation, superTy, scope);
        if (!result.isSubtype && !result.normalizationTooComplex)
            result = trySemanticSubtyping(env, subTy, superTy, scope, result);
    }
    else if (auto superNegation = get<NegationType>(superTy))
    {
        result = isCovariantWith(env, subTy, superNegation, scope);
        if (!result.isSubtype && !result.normalizationTooComplex)
            result = trySemanticSubtyping(env, subTy, superTy, scope, result);
    }
    else if (auto p = get2<PrimitiveType, PrimitiveType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<SingletonType, PrimitiveType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<SingletonType, SingletonType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<FunctionType, PrimitiveType>(subTy, superTy))
    {
        auto [subFunction, superPrimitive] = p;
        result.isSubtype = superPrimitive->type == PrimitiveType::Function;
    }
    else if (auto p = get2<FunctionType, FunctionType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<TableType, TableType>(subTy, superTy))
    {
        result = isCovariantWith(env, p.first, p.second, scope);
        const bool tableIsMutable = p.first->state != TableState::Sealed;

        if (result.isSubtype && !p.first->indexer && p.second->indexer && tableIsMutable)
        {
            // FIXME CLI-182960
            //
            // Currently, unification is also the mechanism by which unsealed
            // tables may receive an indexer. If we've observed that this is
            // already a subtype and this is something of the form:
            //
            //  {| ... |} <: { [A]: B ... }
            //
            // Then add an assumed constraint stating such.
            result.assumingConstraints = true;
        }
    }
    else if (auto p = get2<MetatableType, MetatableType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<MetatableType, TableType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<MetatableType, PrimitiveType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<ExternType, ExternType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<ExternType, TableType>(subTy, superTy))
        result = isCovariantWith(env, subTy, p.first, superTy, p.second, scope);
    else if (auto p = get2<TableType, PrimitiveType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<PrimitiveType, TableType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);
    else if (auto p = get2<SingletonType, TableType>(subTy, superTy))
        result = isCovariantWith(env, p, scope);

    assertReasoningValid(subTy, superTy, result, builtinTypes, arena);

    return cache(env, std::move(result), subTy, superTy, provisionalBefore);
}

/*
 * Subtyping of packs is fairly involved. There are three parts to the test.
 *
 * 1. If both packs have types at their heads, we do a pairwise test for each
 *    pair of types.
 * 2. If the finite parts of the packs are of inequal length and the pack on the
 *    opposite side has a tail, we test that. (eg
 *    testing concrete types against variadics or a generic pack)
 * 3. Lastly, do a subtype test on non-finite tails. (eg between two generic
 *    packs or variadics)
 */
SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, TypePackId subTp, TypePackId superTp, NotNull<Scope> scope)
{
    NonExceptionalRecursionLimiter nerl{&normalizer->sharedState->counters.recursionCount};
    if (!nerl.isOk(DFInt::LuauSubtypingRecursionLimit))
        return SubtypingResult{false, true};

    subTp = follow(subTp);
    superTp = follow(superTp);

    if (FFlag::LuauPackShortCircuitASAP)
    {
        if (subTp == superTp)
            return {true};
    }

    std::pair<TypePackId, TypePackId> typePair = {subTp, superTp};
    if (!seenPacks.try_insert(typePair))
        return SubtypingResult{true, false, false};
    ScopedSeenSet<Subtyping::SeenTypePackSet, std::pair<TypePackId, TypePackId>> popper{seenPacks, std::move(typePair)};

    auto [subHead, subTail] = flatten(subTp);
    auto [superHead, superTail] = flatten(superTp);

    const size_t headSize = std::min(subHead.size(), superHead.size());

    // SubtypingResult is pretty heavy, we keep it as a pointer for stack pressure reasons.
    std::unique_ptr<SubtypingResult> result = std::make_unique<SubtypingResult>();
    result->isSubtype = true;

    if (!FFlag::LuauPackShortCircuitASAP)
    {
        if (subTp == superTp)
            return {true};
    }

    // Match head types pairwise

    for (size_t i = 0; i < headSize; ++i)
        result->andAlso(isCovariantWith(env, subHead[i], superHead[i], scope).withBothComponent(TypePath::Index{i, TypePath::Index::Variant::Pack}));

    // Handle mismatched head sizes

    if (subHead.size() < superHead.size())
    {
        if (subTail)
        {
            auto earlyExit = isSubTailCovariantWith(env, *result, subTp, *subTail, superTp, headSize, superHead, superTail, scope);
            if (earlyExit == EarlyExit::Yes)
                return *result;
        }
        else
        {
            result->andAlso({false});
            return *result;
        }
    }
    else if (subHead.size() > superHead.size())
    {
        if (superTail)
        {
            auto earlyExit = isCovariantWithSuperTail(env, *result, subTp, headSize, subHead, subTail, superTp, *superTail, scope);
            if (earlyExit == EarlyExit::Yes)
                return *result;
        }
        else
            return {false};
    }

    // Handle tails

    if (subTail && superTail)
    {
        if (auto p = get2<VariadicTypePack, VariadicTypePack>(*subTail, *superTail))
        {
            result->andAlso(isTailCovariantWithTail(env, scope, *subTail, p.first, *superTail, p.second));
        }
        else if (auto p = get2<GenericTypePack, GenericTypePack>(*subTail, *superTail))
        {
            result->andAlso(isTailCovariantWithTail(env, scope, *subTail, p.first, *superTail, p.second));
        }
        else if (auto p = get2<VariadicTypePack, GenericTypePack>(*subTail, *superTail))
        {
            result->andAlso(isTailCovariantWithTail(env, scope, *subTail, p.first, *superTail, p.second));
        }
        else if (auto p = get2<GenericTypePack, VariadicTypePack>(*subTail, *superTail))
        {
            result->andAlso(isTailCovariantWithTail(env, scope, *subTail, p.first, *superTail, p.second));
        }
        else if ((is<FreeTypePack>(*subTail) || is<FreeTypePack>(*superTail)))
        {
            result->andAlso(
                SubtypingResult{true}.withBothComponent(TypePath::PackField::Tail).withAssumedConstraint(PackSubtypeConstraint{*subTail, *superTail})
            );
        }
        else if (get<ErrorTypePack>(*subTail) || get<ErrorTypePack>(*superTail))
            // error type is fine on either side
            result->andAlso(SubtypingResult{true}.withBothComponent(TypePath::PackField::Tail));
        else if (get<FreeTypePack>(*subTail) || get<FreeTypePack>(*superTail))
        {
            // This seems incorrect in the event that the heads don't match ...
            return SubtypingResult{true}
                .withBothComponent(TypePath::PackField::Tail)
                .withAssumedConstraint(PackSubtypeConstraint{*subTail, *superTail});
        }
        else
            return SubtypingResult{false}
                .withBothComponent(TypePath::PackField::Tail)
                .withError({scope->location, UnexpectedTypePackInSubtyping{*subTail}})
                .withError({scope->location, UnexpectedTypePackInSubtyping{*superTail}});
    }
    else if (subTail)
    {
        if (get<VariadicTypePack>(*subTail))
        {
            return SubtypingResult{false}.withSubComponent(TypePath::PackField::Tail);
        }
        else if (auto g = get<GenericTypePack>(*subTail))
        {
            return isTailCovariantWithTail(env, scope, *subTail, g, Nothing{});
        }
        else if (is<FreeTypePack>(*subTail))
        {
            // This is the case where:
            // 1. Both the `superTp` and `subTp` have the same number of types in the head
            // 2. `superTp` does not have a tail (as if it did we'd hit a different branch)
            // 3. `subTp` has a free tail
            // We can treat the lack of a tail as the empty type pack.
            return SubtypingResult{true}
                .withBothComponent(TypePath::PackField::Tail)
                .withAssumedConstraint(PackSubtypeConstraint{*subTail, builtinTypes->emptyTypePack});
        }
        else
            return SubtypingResult{false}
                .withSubComponent(TypePath::PackField::Tail)
                .withError({scope->location, UnexpectedTypePackInSubtyping{*subTail}});
    }
    else if (superTail)
    {
        if (get<VariadicTypePack>(*superTail))
        {
            /*
             * A variadic type pack ...T can be thought of as an infinite union of finite type packs.
             *     () | (T) | (T, T) | (T, T, T) | ...
             *
             * And, per TAPL:
             *     T <: A | B iff T <: A or T <: B
             *
             * All variadic type packs are therefore supertypes of the empty type pack.
             */
        }
        else if (auto g = get<GenericTypePack>(*superTail))
        {
            result->andAlso(isTailCovariantWithTail(env, scope, Nothing{}, *superTail, g));
        }
        else if (is<FreeTypePack>(*superTail))
        {
            // This is the case where:
            // 1. Both the `superTp` and `subTp` have the same number of types in the head
            // 2. `subTp` does not have a tail
            // 3. `superTp` has a free tail
            result->andAlso(
                SubtypingResult{true}
                    .withBothComponent(TypePath::PackField::Tail)
                    .withAssumedConstraint(PackSubtypeConstraint{builtinTypes->emptyTypePack, *superTail})
            );
        }
        else
            return SubtypingResult{false}
                .withSuperComponent(TypePath::PackField::Tail)
                .withError({scope->location, UnexpectedTypePackInSubtyping{*superTail}});
    }

    assertReasoningValid(subTp, superTp, *result, builtinTypes, arena);

    return *result;
}

/* Check the tail of the subtype pack against a slice of the finite part of the
 * pack in supertype position. For example, in the following type, the head of
 * the pack in supertype position is longer than that of the subtype head:
 *
 *     (number, string, any...) <: (number, string, boolean, thread, any...),
 *
 * This function handles the mismatched heads: any... <: (boolean, thread)
 *
 * Notably, this function does _not_ handle the test between the actual tail
 * packs.
 *
 * The contract on this function is a bit strange. If the function returns a
 * SubtypingResult, it should be considered to be the result for the entire pack
 * subtyping relation.  It is not necessary to further check the tails.
 */
Subtyping::EarlyExit Subtyping::isSubTailCovariantWith(
    SubtypingEnvironment& env,
    SubtypingResult& outputResult,
    TypePackId subTp,
    TypePackId subTail,
    TypePackId superTp,
    size_t superHeadStartIndex,
    const std::vector<TypeId>& superHead,
    std::optional<TypePackId> superTail,
    NotNull<Scope> scope
)
{
    if (auto vt = get<VariadicTypePack>(subTail))
    {
        for (size_t i = superHeadStartIndex; i < superHead.size(); ++i)
            outputResult.andAlso(isCovariantWith(env, vt->ty, superHead[i], scope)
                                     .withSubPath(TypePath::PathBuilder().tail().variadic().build())
                                     .withSuperComponent(TypePath::Index{i, TypePath::Index::Variant::Pack}));
        return EarlyExit::No;
    }
    else if (get<GenericTypePack>(subTail))
    {
        MappedGenericEnvironment::LookupResult lookupResult =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(subTail) : env.DEPRECATED_lookupGenericPack(subTail);
        SubtypingResult result;
        if (get_if<MappedGenericEnvironment::NotBindable>(&lookupResult))
            result = SubtypingResult{false, /* normalizationTooComplex */ false, /* isCacheable */ false}
                         .withSubComponent(TypePath::PackField::Tail)
                         .withSuperComponent(TypePath::PackSlice{superHeadStartIndex});
        else
        {
            TypePackId superTailPack = sliceTypePack(superHeadStartIndex, superTp, superHead, superTail, builtinTypes, arena);

            if (const TypePackId* mappedGen = get_if<TypePackId>(&lookupResult))
            {
                // Subtype against the mapped generic pack.
                TypePackId subTpToCompare = *mappedGen;

                // If mappedGen has a hidden variadic tail, we clip it for better arity mismatch reporting.
                const TypePack* tp = get<TypePack>(*mappedGen);
                if (const VariadicTypePack* vtp = tp ? get<VariadicTypePack>(follow(tp->tail)) : nullptr; vtp && vtp->hidden)
                    subTpToCompare = arena->addTypePack(tp->head);

                result = isCovariantWith(env, subTpToCompare, superTailPack, scope)
                             .withSubPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*mappedGen}}))
                             .withSuperComponent(TypePath::PackSlice{superHeadStartIndex});
            }
            else
            {
                LUAU_ASSERT(get_if<MappedGenericEnvironment::Unmapped>(&lookupResult));

                const bool ok = FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(subTail, superTailPack)
                                                                        : env.DEPRECATED_mappedGenericPacks.bindGeneric(subTail, superTailPack);

                result = SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}
                             .withSubComponent(TypePath::PackField::Tail)
                             .withSuperComponent(TypePath::PackSlice{superHeadStartIndex});
            }
        }

        outputResult.andAlso(result);
        return EarlyExit::Yes;
    }
    else if (get<ErrorTypePack>(subTail))
    {
        outputResult = SubtypingResult{true}.withSubComponent(TypePath::PackField::Tail);
        return EarlyExit::Yes;
    }
    else if (get<FreeTypePack>(subTail))
    {
        TypePackId superTailPack = sliceTypePack(superHeadStartIndex, superTp, superHead, superTail, builtinTypes, arena);
        outputResult.andAlso(
            SubtypingResult{true}.withSubComponent(TypePath::PackField::Tail).withAssumedConstraint(PackSubtypeConstraint{subTail, superTailPack})
        );
        return EarlyExit::Yes;
    }
    else
    {
        outputResult =
            SubtypingResult{false}.withSubComponent(TypePath::PackField::Tail).withError({scope->location, UnexpectedTypePackInSubtyping{subTail}});
        return EarlyExit::Yes;
    }
}

Subtyping::EarlyExit Subtyping::isCovariantWithSuperTail(
    SubtypingEnvironment& env,
    SubtypingResult& outputResult,
    TypePackId subTp,
    size_t subHeadStartIndex,
    const std::vector<TypeId>& subHead,
    std::optional<TypePackId> subTail,
    TypePackId superTp,
    TypePackId superTail,
    NotNull<Scope> scope
)
{
    if (auto vt = get<VariadicTypePack>(superTail))
    {
        for (size_t i = subHeadStartIndex; i < subHead.size(); ++i)
            outputResult.andAlso(isCovariantWith(env, subHead[i], vt->ty, scope)
                                     .withSubComponent(TypePath::Index{i, TypePath::Index::Variant::Pack})
                                     .withSuperPath(TypePath::PathBuilder().tail().variadic().build()));
        return EarlyExit::No;
    }
    else if (get<GenericTypePack>(superTail))
    {
        MappedGenericEnvironment::LookupResult lookupResult =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(superTail) : env.DEPRECATED_lookupGenericPack(superTail);
        SubtypingResult result;
        if (get_if<MappedGenericEnvironment::NotBindable>(&lookupResult))
            result = SubtypingResult{false, /* normalizationTooComplex */ false, /* isCacheable */ false}
                         .withSubComponent(TypePath::PackSlice{subHeadStartIndex})
                         .withSuperComponent(TypePath::PackField::Tail);
        else
        {
            TypePackId subTailPack = sliceTypePack(subHeadStartIndex, subTp, subHead, subTail, builtinTypes, arena);

            if (const TypePackId* mappedGen = get_if<TypePackId>(&lookupResult))
            {
                TypePackId superTpToCompare = *mappedGen;

                // Subtype against the mapped generic pack.
                const TypePack* tp = get<TypePack>(*mappedGen);
                if (const VariadicTypePack* vtp = tp ? get<VariadicTypePack>(follow(tp->tail)) : nullptr; vtp && vtp->hidden)
                    superTpToCompare = arena->addTypePack(tp->head);

                result = isCovariantWith(env, subTailPack, superTpToCompare, scope)
                             .withSubComponent(TypePath::PackSlice{subHeadStartIndex})
                             .withSuperPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*mappedGen}}));
            }
            else
            {
                LUAU_ASSERT(get_if<MappedGenericEnvironment::Unmapped>(&lookupResult));
                bool ok = FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(superTail, subTailPack)
                                                                : env.DEPRECATED_mappedGenericPacks.bindGeneric(superTail, subTailPack);
                result = SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}
                             .withSubComponent(TypePath::PackSlice{subHeadStartIndex})
                             .withSuperComponent(TypePath::PackField::Tail);
            }
        }

        outputResult.andAlso(result);
        return EarlyExit::Yes;
    }
    else if (get<ErrorTypePack>(superTail))
    {
        outputResult = SubtypingResult{true}.withSuperComponent(TypePath::PackField::Tail);
        return EarlyExit::Yes;
    }
    else if (is<FreeTypePack>(superTail))
    {
        TypePackId subTailPack = sliceTypePack(subHeadStartIndex, subTp, subHead, subTail, builtinTypes, arena);
        outputResult.andAlso(
            SubtypingResult{true}.withSuperComponent(TypePath::PackField::Tail).withAssumedConstraint({PackSubtypeConstraint{subTailPack, superTail}})
        );
        return EarlyExit::Yes;
    }
    else
    {
        outputResult = SubtypingResult{false}
                           .withSuperComponent(TypePath::PackField::Tail)
                           .withError({scope->location, UnexpectedTypePackInSubtyping{superTail}});
        return EarlyExit::Yes;
    }
}

SubtypingResult Subtyping::isTailCovariantWithTail(
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    TypePackId subTp,
    const VariadicTypePack* sub,
    TypePackId superTp,
    const VariadicTypePack* super
)
{
    // A variadic type pack is a subtype of another variadic type pack if their
    // respective element types have the same subtyping relationship.
    return isCovariantWith(env, sub->ty, super->ty, scope)
        .withBothComponent(TypePath::TypeField::Variadic)
        .withBothComponent(TypePath::PackField::Tail);
}

SubtypingResult Subtyping::isTailCovariantWithTail(
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    TypePackId subTp,
    const GenericTypePack* sub,
    TypePackId superTp,
    const GenericTypePack* super
)
{
    MappedGenericEnvironment::LookupResult subLookupResult =
        FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(subTp) : env.DEPRECATED_lookupGenericPack(subTp);
    MappedGenericEnvironment::LookupResult superLookupResult =
        FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(superTp) : env.DEPRECATED_lookupGenericPack(superTp);

    // match (subLookup, superLookupResult) {
    //     (TypePackId, _) => do covariant test
    //     (Unmapped, _) => bind the generic
    //     (_, TypePackId) => do covariant test
    //     (_, Unmapped) => bind the generic
    //     (_, _) => subtyping succeeds if the two generics are pointer-identical
    // }
    if (const TypePackId* currMapping = get_if<TypePackId>(&subLookupResult))
    {
        return isCovariantWith(env, *currMapping, superTp, scope)
            .withSubPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*currMapping}}))
            .withSuperComponent(TypePath::PackField::Tail);
    }
    else if (get_if<MappedGenericEnvironment::Unmapped>(&subLookupResult) &&
             !(FFlag::LuauReworkSubtypingSubstitutions2 && get_if<TypePackId>(&superLookupResult)))
    {
        const bool ok =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(subTp, superTp) : env.DEPRECATED_mappedGenericPacks.bindGeneric(subTp, superTp);
        return SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(TypePath::PackField::Tail);
    }
    else if (const TypePackId* currMapping = get_if<TypePackId>(&superLookupResult))
    {
        return isCovariantWith(env, subTp, *currMapping, scope)
            .withSubComponent(TypePath::PackField::Tail)
            .withSuperPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*currMapping}}));
    }
    else if (get_if<MappedGenericEnvironment::Unmapped>(&superLookupResult))
    {
        bool ok =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(superTp, subTp) : env.DEPRECATED_mappedGenericPacks.bindGeneric(superTp, subTp);
        return SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(TypePath::PackField::Tail);
    }
    else
    {
        // Sometimes, we compare generic packs inside the functions which are quantifying them. They're not bindable, but should still
        // subtype against themselves.
        return SubtypingResult{subTp == superTp, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(
            TypePath::PackField::Tail
        );
    }
}

SubtypingResult Subtyping::isTailCovariantWithTail(
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    TypePackId subTp,
    const VariadicTypePack* sub,
    TypePackId superTp,
    const GenericTypePack* super
)
{
    MappedGenericEnvironment::LookupResult lookupResult =
        FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(superTp) : env.DEPRECATED_lookupGenericPack(superTp);
    if (const TypePackId* currMapping = get_if<TypePackId>(&lookupResult))
    {
        return isCovariantWith(env, subTp, *currMapping, scope)
            .withSubComponent(TypePath::PackField::Tail)
            .withSuperPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*currMapping}}));
    }
    else if (get_if<MappedGenericEnvironment::Unmapped>(&lookupResult))
    {
        bool ok =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(superTp, subTp) : env.DEPRECATED_mappedGenericPacks.bindGeneric(superTp, subTp);
        return SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(TypePath::PackField::Tail);
    }
    else
    {
        LUAU_ASSERT(get_if<MappedGenericEnvironment::NotBindable>(&lookupResult));
        return SubtypingResult{false, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(TypePath::PackField::Tail);
    }
}

SubtypingResult Subtyping::isTailCovariantWithTail(
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    TypePackId subTp,
    const GenericTypePack* sub,
    TypePackId superTp,
    const VariadicTypePack* super
)
{
    if (TypeId t = follow(super->ty); get<AnyType>(t) || get<UnknownType>(t))
    {
        // Extra magic rule:
        // T... <: ...any
        // T... <: ...unknown
        //
        // See https://github.com/luau-lang/luau/issues/767
        return SubtypingResult{true};
    }
    else
    {
        MappedGenericEnvironment::LookupResult lookupResult =
            FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(subTp) : env.DEPRECATED_lookupGenericPack(subTp);
        if (const TypePackId* currMapping = get_if<TypePackId>(&lookupResult))
        {
            return isCovariantWith(env, *currMapping, superTp, scope)
                .withSubPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*currMapping}}))
                .withSuperComponent(TypePath::PackField::Tail);
        }
        else if (get_if<MappedGenericEnvironment::Unmapped>(&lookupResult))
        {
            bool ok = FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(subTp, superTp)
                                                              : env.DEPRECATED_mappedGenericPacks.bindGeneric(subTp, superTp);
            return SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(TypePath::PackField::Tail);
        }
        else
        {
            LUAU_ASSERT(get_if<MappedGenericEnvironment::NotBindable>(&lookupResult));
            return SubtypingResult{false, /* normalizationTooComplex */ false, /* isCacheable */ false}.withBothComponent(TypePath::PackField::Tail);
        }
    }
}

SubtypingResult Subtyping::isTailCovariantWithTail(
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    TypePackId subTp,
    const GenericTypePack* sub,
    Nothing
)
{
    MappedGenericEnvironment::LookupResult lookupResult =
        FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(subTp) : env.DEPRECATED_lookupGenericPack(subTp);
    if (const TypePackId* currMapping = get_if<TypePackId>(&lookupResult))
        return isCovariantWith(env, *currMapping, builtinTypes->emptyTypePack, scope)
            .withSubPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*currMapping}}));
    else if (get_if<MappedGenericEnvironment::Unmapped>(&lookupResult))
    {
        bool ok = FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(subTp, builtinTypes->emptyTypePack)
                                                          : env.DEPRECATED_mappedGenericPacks.bindGeneric(subTp, builtinTypes->emptyTypePack);
        return SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}.withSubComponent(TypePath::PackField::Tail);
    }
    else
    {
        LUAU_ASSERT(get_if<MappedGenericEnvironment::NotBindable>(&lookupResult));
        return SubtypingResult{false, /* normalizationTooComplex */ false, /* isCacheable */ false}.withSubComponent(TypePath::PackField::Tail);
    }
}

SubtypingResult Subtyping::isTailCovariantWithTail(
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    Nothing,
    TypePackId superTp,
    const GenericTypePack* super
)
{
    MappedGenericEnvironment::LookupResult lookupResult =
        FFlag::LuauReworkSubtypingSubstitutions2 ? env.getPackBounds(superTp) : env.DEPRECATED_lookupGenericPack(superTp);
    if (const TypePackId* currMapping = get_if<TypePackId>(&lookupResult))
        return isCovariantWith(env, builtinTypes->emptyTypePack, *currMapping, scope)
            .withSuperPath(Path({TypePath::PackField::Tail, TypePath::GenericPackMapping{*currMapping}}));
    else if (get_if<MappedGenericEnvironment::Unmapped>(&lookupResult))
    {
        bool ok = FFlag::LuauReworkSubtypingSubstitutions2 ? env.bindPack(superTp, builtinTypes->emptyTypePack)
                                                          : env.DEPRECATED_mappedGenericPacks.bindGeneric(superTp, builtinTypes->emptyTypePack);
        return SubtypingResult{ok, /* normalizationTooComplex */ false, /* isCacheable */ false}.withSuperComponent(TypePath::PackField::Tail);
    }
    else
    {
        LUAU_ASSERT(get_if<MappedGenericEnvironment::NotBindable>(&lookupResult));
        return SubtypingResult{false, /* normalizationTooComplex */ false, /* isCacheable */ false}.withSuperComponent(TypePath::PackField::Tail);
    }
}


template<typename SubTy, typename SuperTy>
SubtypingResult Subtyping::isContravariantWith(SubtypingEnvironment& env, SubTy subTy, SuperTy superTy, NotNull<Scope> scope)
{
    SubtypingResult result = isCovariantWith(env, superTy, subTy, scope);
    if (FFlag::LuauSubtypingSkipUnreadReasoning && result.isSubtype)
        return result;

    if (result.reasoning.empty())
        result.reasoning.insert(SubtypingReasoning{TypePath::kEmpty, TypePath::kEmpty, SubtypingVariance::Contravariant});
    else
    {
        // If we don't swap the paths here, we will end up producing an invalid path
        // whenever we involve contravariance. We'll end up appending path
        // components that should belong to the supertype to the subtype, and vice
        // versa.
        for (auto& reasoning : result.reasoning)
        {
            std::swap(reasoning.subPath, reasoning.superPath);

            // Also swap covariant/contravariant, since those are also the other way
            // around.
            if (reasoning.variance == SubtypingVariance::Covariant)
                reasoning.variance = SubtypingVariance::Contravariant;
            else if (reasoning.variance == SubtypingVariance::Contravariant)
                reasoning.variance = SubtypingVariance::Covariant;
        }
    }

    assertReasoningValid(subTy, superTy, result, builtinTypes, arena);

    return result;
}

template<typename SubTy, typename SuperTy>
SubtypingResult Subtyping::isInvariantWith(SubtypingEnvironment& env, SubTy subTy, SuperTy superTy, NotNull<Scope> scope)
{
    SubtypingResult result = isCovariantWith(env, subTy, superTy, scope);
    result.andAlso(isContravariantWith(env, subTy, superTy, scope));

    if (FFlag::LuauSubtypingSkipUnreadReasoning && result.isSubtype)
        return result;

    if (result.reasoning.empty())
        result.reasoning.insert(SubtypingReasoning{TypePath::kEmpty, TypePath::kEmpty, SubtypingVariance::Invariant});
    else
    {
        for (auto& reasoning : result.reasoning)
            reasoning.variance = SubtypingVariance::Invariant;
    }

    assertReasoningValid(subTy, superTy, result, builtinTypes, arena);

    return result;
}

template<typename SubTy, typename SuperTy>
SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const TryPair<const SubTy*, const SuperTy*>& pair, NotNull<Scope> scope)
{
    return isCovariantWith(env, pair.first, pair.second, scope);
}

template<typename SubTy, typename SuperTy>
SubtypingResult Subtyping::isContravariantWith(SubtypingEnvironment& env, const TryPair<const SubTy*, const SuperTy*>& pair, NotNull<Scope> scope)
{
    return isContravariantWith(env, pair.first, pair.second, scope);
}

template<typename SubTy, typename SuperTy>
SubtypingResult Subtyping::isInvariantWith(SubtypingEnvironment& env, const TryPair<const SubTy*, const SuperTy*>& pair, NotNull<Scope> scope)
{
    return isInvariantWith(env, pair.first, pair.second);
}

/*
 * This is much simpler than the Unifier implementation because we don't
 * actually care about potential "cross-talk" between union parts that match the
 * left side.
 *
 * In fact, we're very limited in what we can do: If multiple choices match, but
 * all of them have non-overlapping constraints, then we're stuck with an "or"
 * conjunction of constraints.  Solving this in the general case is quite
 * difficult.
 *
 * For example, we cannot dispatch anything from this constraint:
 *
 * {x: number, y: string} <: {x: number, y: 'a} | {x: 'b, y: string}
 *
 * From this constraint, we can know that either string <: 'a or number <: 'b,
 * but we don't know which!
 *
 * However:
 *
 * {x: number, y: string} <: {x: number, y: 'a} | {x: number, y: string}
 *
 * We can dispatch this constraint because there is no 'or' conjunction.  One of
 * the arms requires 0 matches.
 *
 * {x: number, y: string, z: boolean} | {x: number, y: 'a, z: 'b} | {x: number,
 * y: string, z: 'b}
 *
 * Here, we have two matches.  One asks for string ~ 'a and boolean ~ 'b.  The
 * other just asks for boolean ~ 'b. We can dispatch this and only commit
 * boolean ~ 'b.  This constraint does not teach us anything about 'a.
 */
SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, TypeId subTy, const UnionType* superUnion, NotNull<Scope> scope)
{
    // As per TAPL: T <: A | B iff T <: A || T <: B

    SubtypingResult result{false};

    // First pass: If the union already includes subTy, stop.  Do not
    // attempt to bind any generics.
    for (TypeId ty : superUnion)
    {
        if (follow(ty) == subTy)
            return {true};
    }

    size_t index = 0;
    for (TypeId ty : superUnion)
    {
        SubtypingResult next;
        if (FFlag::LuauReworkSubtypingSubstitutions2)
        {
            FramePusher frame{&env, {}, {}};
            // Union tests are provisional, so we don't want them to poison the SeenSetCache.
            // Unconditionally roll it back after each arm.
            SeenSetCacheSnapshot cache{env};
            next = isCovariantWith(env, subTy, ty, scope);
            if (next.isSubtype && !next.normalizationTooComplex)
                env.commitFrame();
        }
        else
            next = isCovariantWith(env, subTy, ty, scope);

        if (next.normalizationTooComplex)
            return SubtypingResult{false, /* normalizationTooComplex */ true};

        if (next.isSubtype)
            return next;

        if (FFlag::LuauSubtypingSkipUnreadReasoning)
        {
            // The failed reasoning emitted when subtyping `T <: A | B | C` is always cleared before returning, so we can simply skip its inclusion.
            next.reasoning.clear();
            result.andAlso(std::move(next));
        }
        else
            result.andAlso(next.withSuperComponent(TypePath::Index{index, TypePath::Index::Variant::Union}));
        ++index;
    }

    LUAU_ASSERT(!result.isSubtype);
    result.reasoning.clear();

    return result;
}

LUAU_NOINLINE
SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const UnionType* subUnion, const UnionType* superUnion, NotNull<Scope> scope)
{
    // A | B | C <: D | E | F
    //
    // ... when all of A, B and C are subtypes of D | E | F. However, we can
    // optimize this (and avoid some correctness issues) by skipping any
    // options in the union subtype that are present in the union super type.
    // A trivial example is:
    //
    //  -- We can skip the `nil` part of the subtype.
    //  T? <: U? iff T <: U
    //
    // NOTE: The correct way to do this would be to unconditionally
    // semantically subtype unions.
    std::unique_ptr<SubtypingResult> result = std::make_unique<SubtypingResult>();
    result->isSubtype = true;

    TypeIds superUnionOptions;
    superUnionOptions.reserve(superUnion->options.size());
    superUnionOptions.insert(begin(superUnion), end(superUnion));

    for (TypeId ty : superUnionOptions)
        LUAU_ASSERT(ty == follow(ty));

    size_t subIndex = 0;

    for (TypeId ty : subUnion)
    {
        if (!superUnionOptions.contains(ty))
        {
            result->andAlso(isCovariantWith(env, ty, superUnion, scope).withSubComponent(TypePath::Index{subIndex, TypePath::Index::Variant::Union}));
            if (result->normalizationTooComplex)
                return SubtypingResult{false, /* normalizationTooComplex */ true};
        }

        subIndex++;
    }

    return *result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const UnionType* subUnion, TypeId superTy, NotNull<Scope> scope)
{
    // As per TAPL: A | B <: T iff A <: T && B <: T
    // Keep in the heap for stack pressure reasons.
    std::unique_ptr<SubtypingResult> result = std::make_unique<SubtypingResult>();
    result->isSubtype = true;
    size_t i = 0;
    for (TypeId ty : subUnion)
    {
        result->andAlso(isCovariantWith(env, ty, superTy, scope).withSubComponent(TypePath::Index{i++, TypePath::Index::Variant::Union}));

        if (result->normalizationTooComplex)
            return SubtypingResult{false, /* normalizationTooComplex */ true};
    }

    return *result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, TypeId subTy, const IntersectionType* superIntersection, NotNull<Scope> scope)
{
    // As per TAPL: T <: A & B iff T <: A && T <: B
    std::unique_ptr<SubtypingResult> result = std::make_unique<SubtypingResult>();
    result->isSubtype = true;
    size_t i = 0;
    for (TypeId ty : superIntersection)
    {
        result->andAlso(isCovariantWith(env, subTy, ty, scope).withSuperComponent(TypePath::Index{i++, TypePath::Index::Variant::Intersection}));

        if (result->normalizationTooComplex)
            return SubtypingResult{false, /* normalizationTooComplex */ true};
    }

    return *result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const IntersectionType* subIntersection, TypeId superTy, NotNull<Scope> scope)
{
    // As per TAPL: A & B <: T iff A <: T || B <: T
    std::unique_ptr<SubtypingResult> result = std::make_unique<SubtypingResult>();
    result->isSubtype = false;
    size_t i = 0;

    if (FFlag::LuauReworkSubtypingSubstitutions2)
    {
        SubtypingResult next;
        for (TypeId ty : subIntersection)
        {
            FramePusher frame{&env, {}, {}};
            SeenSetCacheSnapshot cache{env};
            next = isCovariantWith(env, ty, superTy, scope);
            if (next.isSubtype && !next.normalizationTooComplex)
                env.commitFrame();

            if (next.normalizationTooComplex)
                return SubtypingResult{false, /*normalizationTooComplex*/ true};

            if (next.isSubtype)
                return next;

            result->orElse(next.withSubComponent(TypePath::Index{i++, TypePath::Index::Variant::Intersection}));
        }
    }
    else
    {
        for (TypeId ty : subIntersection)
        {
            result->orElse(isCovariantWith(env, ty, superTy, scope).withSubComponent(TypePath::Index{i++, TypePath::Index::Variant::Intersection}));

            if (result->normalizationTooComplex)
                return SubtypingResult{false, /* normalizationTooComplex */ true};
        }
    }

    return *result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const NegationType* subNegation, TypeId superTy, NotNull<Scope> scope)
{
    TypeId negatedTy = follow(subNegation->ty);

    SubtypingResult result;

    // In order to follow a consistent codepath, rather than folding the
    // isCovariantWith test down to its conclusion here, we test the subtyping test
    // of the result of negating the type for never, unknown, any, and error.
    if (is<NeverType>(negatedTy))
    {
        // ¬never ~ unknown
        result = isCovariantWith(env, builtinTypes->unknownType, superTy, scope).withSubComponent(TypePath::TypeField::Negated);
    }
    else if (is<UnknownType>(negatedTy))
    {
        // ¬unknown ~ never
        result = isCovariantWith(env, builtinTypes->neverType, superTy, scope).withSubComponent(TypePath::TypeField::Negated);
    }
    else if (is<AnyType>(negatedTy))
    {
        // ¬any ~ any
        result = isCovariantWith(env, negatedTy, superTy, scope).withSubComponent(TypePath::TypeField::Negated);
    }
    else if (auto u = get<UnionType>(negatedTy))
    {
        // ¬(A ∪ B) ~ ¬A ∩ ¬B
        // follow intersection rules: A & B <: T iff A <: T && B <: T
        result = {true};

        for (TypeId ty : u)
        {
            if (auto negatedPart = get<NegationType>(follow(ty)))
                result.andAlso(isCovariantWith(env, negatedPart->ty, superTy, scope).withSubComponent(TypePath::TypeField::Negated));
            else
            {
                NegationType negatedTmp{ty};
                result.andAlso(isCovariantWith(env, &negatedTmp, superTy, scope));
            }
        }
    }
    else if (auto i = get<IntersectionType>(negatedTy))
    {
        // ¬(A ∩ B) ~ ¬A ∪ ¬B
        // follow union rules: A | B <: T iff A <: T || B <: T
        result = {false};

        for (TypeId ty : i)
        {
            if (auto negatedPart = get<NegationType>(follow(ty)))
                result.orElse(isCovariantWith(env, negatedPart->ty, superTy, scope).withSubComponent(TypePath::TypeField::Negated));
            else
            {
                NegationType negatedTmp{ty};
                result.orElse(isCovariantWith(env, &negatedTmp, superTy, scope));
            }
        }
    }
    else if (is<ErrorType, FunctionType, TableType, MetatableType>(negatedTy))
    {
        iceReporter->ice("attempting to negate a non-testable type");
    }
    // negating a different subtype will get you a very wide type that's not a
    // subtype of other stuff.
    else
    {
        result = SubtypingResult{false}.withSubComponent(TypePath::TypeField::Negated);
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const TypeId subTy, const NegationType* superNegation, NotNull<Scope> scope)
{
    TypeId negatedTy = follow(superNegation->ty);

    SubtypingResult result;

    if (is<NeverType>(negatedTy))
    {
        // ¬never ~ unknown
        result = isCovariantWith(env, subTy, builtinTypes->unknownType, scope).withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (is<UnknownType>(negatedTy))
    {
        // ¬unknown ~ never
        result = isCovariantWith(env, subTy, builtinTypes->neverType, scope).withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (is<AnyType>(negatedTy))
    {
        // ¬any ~ any
        result = isCovariantWith(env, subTy, negatedTy, scope).withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto u = get<UnionType>(negatedTy))
    {
        // ¬(A ∪ B) ~ ¬A ∩ ¬B
        // follow intersection rules: A & B <: T iff A <: T && B <: T
        std::vector<SubtypingResult> subtypings;
        result = {true};

        for (TypeId ty : u)
        {
            if (auto negatedPart = get<NegationType>(follow(ty)))
            {
                result.andAlso(isCovariantWith(env, subTy, negatedPart->ty, scope).withSuperComponent(TypePath::TypeField::Negated));
            }
            else
            {
                NegationType negatedTmp{ty};
                result.andAlso(isCovariantWith(env, subTy, &negatedTmp, scope));
            }
        }
    }
    else if (auto i = get<IntersectionType>(negatedTy))
    {
        // ¬(A ∩ B) ~ ¬A ∪ ¬B
        // follow union rules: A | B <: T iff A <: T || B <: T
        result = {false};

        for (TypeId ty : i)
        {
            if (auto negatedPart = get<NegationType>(follow(ty)))
            {
                result.orElse(isCovariantWith(env, subTy, negatedPart->ty, scope).withSuperComponent(TypePath::TypeField::Negated));
            }
            else
            {
                NegationType negatedTmp{ty};
                result.orElse(isCovariantWith(env, subTy, &negatedTmp, scope));
            }
        }
    }
    else if (auto p = get2<PrimitiveType, PrimitiveType>(subTy, negatedTy))
    {
        // number <: ¬boolean
        // number </: ¬number
        result = SubtypingResult{p.first->type != p.second->type}.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto p = get2<SingletonType, PrimitiveType>(subTy, negatedTy))
    {
        // "foo" </: ¬string
        if (get<StringSingleton>(p.first) && p.second->type == PrimitiveType::String)
            result = {false};
        // false </: ¬boolean
        else if (get<BooleanSingleton>(p.first) && p.second->type == PrimitiveType::Boolean)
            result = {false};
        // other cases are true
        else
            result = {true};

        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto p = get2<PrimitiveType, SingletonType>(subTy, negatedTy))
    {
        if (p.first->type == PrimitiveType::String && get<StringSingleton>(p.second))
            result = {false};
        else if (p.first->type == PrimitiveType::Boolean && get<BooleanSingleton>(p.second))
            result = {false};
        else
            result = {true};

        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    // the top class type is not actually a primitive type, so the negation of
    // any one of them includes the top class type.
    else if (auto p = get2<ExternType, PrimitiveType>(subTy, negatedTy))
    {
        result = {true};
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto p = get<PrimitiveType>(negatedTy); p && is<TableType, MetatableType>(subTy))
    {
        result = {p->type != PrimitiveType::Table};
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto p = get2<FunctionType, PrimitiveType>(subTy, negatedTy))
    {
        result = {p.second->type != PrimitiveType::Function};
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto p = get2<SingletonType, SingletonType>(subTy, negatedTy))
    {
        result = {*p.first != *p.second};
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (auto p = get2<ExternType, ExternType>(subTy, negatedTy))
    {
        result = SubtypingResult::negate(isCovariantWith(env, p.first, p.second, scope));
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (get2<FunctionType, ExternType>(subTy, negatedTy))
    {
        result = {true};
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }
    else if (is<ErrorType, FunctionType, TableType, MetatableType>(negatedTy))
        iceReporter->ice("attempting to negate a non-testable type");
    else
    {
        result = {false};
        result = result.withSuperComponent(TypePath::TypeField::Negated);
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const PrimitiveType* subPrim,
    const PrimitiveType* superPrim,
    NotNull<Scope> scope
)
{
    return {subPrim->type == superPrim->type};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const SingletonType* subSingleton,
    const PrimitiveType* superPrim,
    NotNull<Scope> scope
)
{
    if (get<StringSingleton>(subSingleton) && superPrim->type == PrimitiveType::String)
        return {true};
    else if (get<BooleanSingleton>(subSingleton) && superPrim->type == PrimitiveType::Boolean)
        return {true};
    else
        return {false};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const SingletonType* subSingleton,
    const SingletonType* superSingleton,
    NotNull<Scope> scope
)
{
    return {*subSingleton == *superSingleton};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const TableType* subTable,
    const TableType* superTable,
    NotNull<Scope> scope
)
{
    SubtypingResult result{true};

    if (subTable->props.empty() && !subTable->indexer && subTable->state == TableState::Sealed && superTable->indexer)
    {
        // While it is certainly the case that {} </: {T}, the story is a little bit different for {| |} <: {T}
        // The shape of an unsealed table is still in flux, so it is probably the case that the unsealed table
        // will later gain the necessary indexer as type inference proceeds.
        //
        // Unsealed tables are always sealed by the time inference completes, so this should never affect the
        // type checking phase.
        return {false};
    }

    // This is an unfortunately complicated state machine. Consider something like:
    //
    //  local function launderone(t: { propone: string }): { propone: any }
    //      return t
    //  end
    //
    // As per the stated semantics of `any`, we do not want this to surface a
    // type checking error, but we do want to note that this is error
    // suppressing.
    //
    //  local function laundertwo(t: { propone: string, proptwo: number }): { propone: any, proptwo: boolean }
    //      return t
    //  end
    //
    // We want to report an error here: `number != boolean`. Even though we
    // have an error suppressing result as part of this type check, it would
    // be a pretty unexpected (and bad) UX that the `any` creates spooky
    // action at a distance.
    bool hasErrorSuppression = false;
    bool shouldSuppressErrors = true;

    auto record = [&](SubtypingResult subResult)
    {
        hasErrorSuppression |= subResult.isErrorSuppressing;
        shouldSuppressErrors &= subResult.isSubtype || subResult.isErrorSuppressing;
        result.andAlso(std::move(subResult));
    };

    for (const auto& [name, superProp] : superTable->props)
    {
        // If the sub table has the property with the specific name: then
        // check whether the two are invariant subtypes (the below overload
        // will do an invariant check).
        if (auto subIter = subTable->props.find(name); subIter != subTable->props.end())
        {
            record(isCovariantWith(env, subIter->second, superProp, name, scope));
        }
        // Otherwise, if the sub table has an indexer where the key type is a
        // super type of string, then use that as the "property" type, e.g.
        // as in:
        //
        //  { [string]: number } <: { foo: number }
        //
        else if (subTable->indexer && isCovariantWith(env, builtinTypes->stringType, subTable->indexer->indexType, scope).isSubtype)
        {
            if (superProp.isShared())
            {
                if (subTable->indexer->isReadOnly)
                    // A read-only indexer cannot satisfy a read-write property requirement.
                    record(
                        SubtypingResult{false}.withSubComponent(TypePath::TypeField::IndexResult).withSuperComponent(TypePath::Property::read(name))
                    );
                else
                    record(isInvariantWith(env, subTable->indexer->indexResultType, *superProp.readTy, scope)
                               .withSubComponent(TypePath::TypeField::IndexResult)
                               .withSuperComponent(TypePath::Property::read(name)));
            }
            else
            {
                if (superProp.readTy)
                {
                    record(isCovariantWith(env, subTable->indexer->indexResultType, *superProp.readTy, scope)
                               .withSubComponent(TypePath::TypeField::IndexResult)
                               .withSuperComponent(TypePath::Property::read(name)));
                }
                if (superProp.writeTy)
                {
                    if (subTable->indexer->isReadOnly)
                        record(
                            SubtypingResult{false}
                                .withSubComponent(TypePath::TypeField::IndexResult)
                                .withSuperComponent(TypePath::Property::write(name))
                        );
                    else
                        record(isContravariantWith(env, subTable->indexer->indexResultType, *superProp.writeTy, scope)
                                   .withSubComponent(TypePath::TypeField::IndexResult)
                                   .withSuperComponent(TypePath::Property::write(name)));
                }
            }
        }
        else
        {
            SubtypingResult result;

            // Under width subtyping, {} <: { read X: T } if `X` is
            // *exactly* `unknown` (or `any`). In any other case
            // subtyping will fail.
            if (superProp.isReadOnly())
                result = isCovariantWith(env, Property::readonly(builtinTypes->unknownType), superProp, name, scope);
            else
                result = {false};

            // We must ignore the actual reasoning from here because the subtype doesn't have a property to traverse into later.
            // If there is a type error, we want to point at this spot as being responsible for it!
            result.reasoning.clear();
            record(std::move(result));
        }
    }

    if (superTable->indexer)
    {
        if (subTable->indexer)
        {
            // We say covariant here, but the implementation of
            // isCovariantWith() properly handles variance of the index
            // result type.
            if (FFlag::LuauErrorSuppressionForIndexers)
            {
                record(isCovariantWith(env, *subTable->indexer, *superTable->indexer, scope));
            }
            else
            {
                record(isCovariantWith_DEPRECATED(env, *subTable->indexer, *superTable->indexer, scope));
            }
        }
        else if (subTable->state != TableState::Sealed)
        {
            // As above, we assume that {| |} <: {T} because the unsealed table
            // on the left will eventually gain the necessary indexer.
            return {true};
        }
        else
            return {false};
    }

    result.isErrorSuppressing = hasErrorSuppression && shouldSuppressErrors;
    return result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const MetatableType* subMt, const MetatableType* superMt, NotNull<Scope> scope)
{
    return isCovariantWith(env, subMt->table, superMt->table, scope)
        .withBothComponent(TypePath::TypeField::Table)
        .andAlso(isCovariantWith(env, subMt->metatable, superMt->metatable, scope).withBothComponent(TypePath::TypeField::Metatable));
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const MetatableType* subMt, const TableType* superTable, NotNull<Scope> scope)
{
    if (auto subTable = get<TableType>(follow(subMt->table)))
    {
        auto doDefault = [&]()
        {
            return isCovariantWith(env, subTable, superTable, scope);
        };

        // My kingdom for `do` notation.

        // TODO CLI-169235: This logic is very mechanical and is,
        // effectively a repeat of the logic for the `index<_, _>`
        // type function. These should use similar logic. Otherwise
        // this all constantly falls over for the same reasons
        // structural subtyping falls over.
        //
        // Notably, this does not support `__index` as a function.

        auto subMTTable = get<TableType>(follow(subMt->metatable));
        if (!subMTTable)
            return doDefault();

        auto indexProp = subMTTable->props.find("__index");
        if (indexProp == subMTTable->props.end())
            return doDefault();

        // `read`-only __index sounds reasonable, but write-only
        // or non-shared sounds weird.
        if (!indexProp->second.readTy)
            return doDefault();

        auto indexTableProp = get<TableType>(follow(*indexProp->second.readTy));
        if (!indexTableProp)
            return doDefault();

        // Consider the snippet:
        //
        //  local ItemContainer = {}
        //  ItemContainer.__index = ItemContainer
        //
        //  function ItemContainer.new()
        //      local self = {}
        //      setmetatable(self, ItemContainer)
        //      return self
        //  end
        //
        //  function ItemContainer:removeItem(itemId, itemType)
        //      self:getItem(itemId, itemType)
        //  end
        //
        //  function ItemContainer:getItem(itemId, itemType) end
        //
        //  local container = ItemContainer.new()
        //  container:removeItem(0, "magic")
        //
        // When we go to check this, we're effectively asking whether
        // `container` is a subtype of the first argument of
        // `container.removeItem`. `container` has a metatable with the
        // `__index` metamethod, so we need to include those fields in the
        // subtype check.
        //
        // However, we need to include a read only view of those fields.
        // Consider:
        //
        //  local Foobar = {}
        //  Foobar.__index = Foobar
        //  Foobar.const = 42
        //
        //  local foobar = setmetatable({}, Foobar)
        //
        //  local _: { const: number } = foobar
        //
        // This should error, as we cannot write to `const`.

        TableType fauxSubTable{*subTable};
        for (auto& [name, prop] : indexTableProp->props)
        {
            if (prop.readTy && fauxSubTable.props.find(name) == fauxSubTable.props.end())
                fauxSubTable.props[name] = Property::readonly(*prop.readTy);
        }
        return isCovariantWith(env, &fauxSubTable, superTable, scope);
    }
    else
    {
        // TODO: This may be a case we actually hit?
        return {false};
    }
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const MetatableType* subMt,
    const PrimitiveType* superPrim,
    NotNull<Scope> scope
)
{
    // Metatable types can be subtypes of primitive table types if their table component is a subtype of table.
    if (superPrim->type == PrimitiveType::Table)
    {
        if (auto subTable = get<TableType>(follow(subMt->table)))
        {
            return isCovariantWith(env, subTable, superPrim, scope);
        }
        else if (auto subNestedMt = get<MetatableType>(follow(subMt->table)))
        {
            return isCovariantWith(env, subNestedMt, superPrim, scope);
        }
    }

    return {false};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const ExternType* subExternType,
    const ExternType* superExternType,
    NotNull<Scope> scope
)
{
    return {isSubclass(subExternType, superExternType)};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    TypeId subTy,
    const ExternType* subExternType,
    TypeId superTy,
    const TableType* superTable,
    NotNull<Scope> scope
)
{
    SubtypingResult result{true};

    ReceiverScope saved{superTy, seenTypes.size(), {}, {}};
    TypeId previous = nullptr;
    if (FFlag::LuauFixRecursiveExternSubtyping)
    {
        std::swap(receiverScope, saved);

        // A nested extern may implement the same table with a different receiver.
        previous = env.tryFindSubstitution(superTy).value_or(nullptr);
    }
    env.substitutions[superTy] = subTy;

    for (const auto& [name, prop] : superTable->props)
    {
        if (auto classProp = lookupExternTypeProp(subExternType, name))
        {
            result.andAlso(isCovariantWith(env, *classProp, prop, name, scope));
        }
        else
        {
            result = {false};
            break;
        }
    }

    if (superTable->indexer && subExternType->indexer)
    {
        // NOTE: despite the name, this will internally check that the two
        // indexers are invariant with one another.
        if (FFlag::LuauErrorSuppressionForIndexers)
        {
            result.andAlso(isCovariantWith(env, *subExternType->indexer, *superTable->indexer, scope));
        }
        else
        {
            result.andAlso(isCovariantWith_DEPRECATED(env, *subExternType->indexer, *superTable->indexer, scope));
        }
    }
    else if (superTable->indexer && !subExternType->indexer)
    {
        // If the super table has an indexer and the sub extern type does
        // not, claim this isn't a subtype. For example:
        //
        //  declare extern type Vector3 with
        //      X: number
        //      Y: number
        //      Z: number
        //  end
        //
        //  local function cast(v: Vector3): { [string]: number }
        //      return v
        //  end
        //
        //  local function ohno(v: Vector3)
        //      local v_prime = cast(v)
        //      v_prime["well that's not good"] = 42
        //  end
        result = {/* isSubtype */ false};
    }
    // The remaining cases are:
    //  - The extern type has an indexer and the table does not: this is
    //    fine under width subtyping (for now).
    //  - Neither the extern type nor the table has an indexer, which is
    //    also fine.

    env.substitutions[superTy] = previous;
    if (FFlag::LuauFixRecursiveExternSubtyping)
    {
        std::swap(receiverScope, saved);

        // A result computed while another receiver table was substituted is only
        // valid in that enclosing context. A context-free result can still be
        // cached, but later lookups must ignore it if one of those tables is bound.
        pendingResultCacheDeps = std::move(saved.foreignTables);
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const FunctionType* subFunction,
    const FunctionType* superFunction,
    NotNull<Scope> scope
)
{
    if (!FFlag::LuauReworkSubtypingSubstitutions2)
        return isCovariantWith_DEPRECATED(env, subFunction, superFunction, scope);

    SubtypingResult result;
    std::optional<FramePusher> framePusher;
    TypePackId subArgs = subFunction->argTypes;
    TypePackId subReturns = subFunction->retTypes;

    TypeIds generics;
    std::vector<TypePackId> packs;
    for (TypeId g : subFunction->generics)
    {
        g = follow(g);
        if (is<GenericType>(g))
            generics.insert(g);
    }
    for (TypePackId g : subFunction->genericPacks)
    {
        g = follow(g);
        if (is<GenericTypePack>(g))
            packs.push_back(g);
    }

    const bool hasBindableThings = env.hasBindableTypes() || env.hasBindablePacks();
    const bool freshenTypes = !generics.empty() && hasBindableThings;
    const bool freshenPacks = !packs.empty() && hasBindableThings;
    if (freshenTypes || freshenPacks)
    {
        const TypeIds noGenerics;
        FreshenSubtypingGenerics freshen{arena, freshenTypes ? generics : noGenerics, packs};
        const auto args = freshen.substitute(subArgs);
        const auto returns = freshen.substitute(subReturns);
        if (!args || !returns)
            return SubtypingResult{false, /* normalizationTooComplex */ true, /* isCacheable */ false};

        subArgs = *args;
        subReturns = *returns;
        if (freshenTypes)
        {
            generics.clear();
            for (const auto& [_, instance] : freshen.instances)
                generics.insert(instance);
        }
        packs.clear();
        for (const auto& [_, instance] : freshen.packInstances)
            packs.push_back(instance);
    }

    if (!generics.empty() || !packs.empty())
        framePusher.emplace(&env, generics, packs, freshenTypes);

    {
        result.orElse(
            isContravariantWith(env, subArgs, superFunction->argTypes, scope).withBothComponent(TypePath::PackField::Arguments)
        );

        // If subtyping failed in the argument packs, we should check if there's a hidden variadic tail and try ignoring it.
        // This might cause subtyping correctly because the sub type here may not have a hidden variadic tail or equivalent.
        if (!result.isSubtype)
        {
            auto [arguments, tail] = flatten(superFunction->argTypes);

            if (auto variadic = get<VariadicTypePack>(tail); variadic && variadic->hidden)
            {
                result.orElse(isContravariantWith(env, subArgs, arena->addTypePack(TypePack{arguments}), scope)
                                  .withBothComponent(TypePath::PackField::Arguments));
            }
        }
    }

    result.andAlso(isCovariantWith(env, subReturns, superFunction->retTypes, scope).withBothComponent(TypePath::PackField::Returns));

    if (*subFunction->argTypes == *superFunction->argTypes && *subFunction->retTypes == *superFunction->retTypes)
    {
        // It's fine to upcast a function with generics to a function without, for example:
        //
        //  local f: ({number}) -> number = (nil :: <T>({T}) -> T)
        //
        // ... or even ...
        //
        //  local f: () -> () = (nil :: <T>() -> ())
        //
        // Intuitively: a generic function should always be a subtype of its instantiations.
        if (superFunction->generics.size() != subFunction->generics.size() && !superFunction->generics.empty())
            result.andAlso({false}).withError(
                TypeError{scope->location, GenericTypeCountMismatch{superFunction->generics.size(), subFunction->generics.size()}}
            );

        if (superFunction->genericPacks.size() != subFunction->genericPacks.size() && !superFunction->genericPacks.empty())
            result.andAlso({false}).withError(
                TypeError{scope->location, GenericTypePackCountMismatch{superFunction->genericPacks.size(), subFunction->genericPacks.size()}}
            );
    }

    if (framePusher.has_value() && result.isSubtype && !result.normalizationTooComplex)
    {
        result.andAlso(finalizeFrame(env, scope));
        if (result.isSubtype && !result.normalizationTooComplex)
            env.commitFrame();
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith_DEPRECATED(
    SubtypingEnvironment& env,
    const FunctionType* subFunction,
    const FunctionType* superFunction,
    NotNull<Scope> scope
)
{
    LUAU_ASSERT(!FFlag::LuauReworkSubtypingSubstitutions2);

    SubtypingResult result;
    std::optional<FramePusher> framePusher;

    if (!subFunction->generics.empty())
    {
        for (TypeId g : subFunction->generics)
        {
            g = follow(g);
            if (get<GenericType>(g))
            {
                if (auto bounds = env.DEPRECATED_mappedGenerics.find(g))
                    // g may shadow an existing generic, so push a fresh set of bounds
                    bounds->emplace_back();
                else
                    env.DEPRECATED_mappedGenerics[g] = {SubtypingEnvironment::GenericBounds{}};
            }
        }
    }

    if (!subFunction->genericPacks.empty())
    {
        std::vector<TypePackId> packs;
        packs.reserve(subFunction->genericPacks.size());

        for (TypePackId g : subFunction->genericPacks)
        {
            g = follow(g);
            if (get<GenericTypePack>(g))
                packs.emplace_back(g);
        }

        env.DEPRECATED_mappedGenericPacks.pushFrame(packs);
    }

    {
        result.orElse(
            isContravariantWith(env, subFunction->argTypes, superFunction->argTypes, scope).withBothComponent(TypePath::PackField::Arguments)
        );

        // If subtyping failed in the argument packs, we should check if there's a hidden variadic tail and try ignoring it.
        // This might cause subtyping correctly because the sub type here may not have a hidden variadic tail or equivalent.
        if (!result.isSubtype)
        {
            auto [arguments, tail] = flatten(superFunction->argTypes);

            if (auto variadic = get<VariadicTypePack>(tail); variadic && variadic->hidden)
            {
                result.orElse(isContravariantWith(env, subFunction->argTypes, arena->addTypePack(TypePack{arguments}), scope)
                                  .withBothComponent(TypePath::PackField::Arguments));
            }
        }
    }

    result.andAlso(isCovariantWith(env, subFunction->retTypes, superFunction->retTypes, scope).withBothComponent(TypePath::PackField::Returns));

    if (*subFunction->argTypes == *superFunction->argTypes && *subFunction->retTypes == *superFunction->retTypes)
    {
        // It's fine to upcast a function with generics to a function without, for example:
        //
        //  local f: ({number}) -> number = (nil :: <T>({T}) -> T)
        //
        // ... or even ...
        //
        //  local f: () -> () = (nil :: <T>() -> ())
        //
        // Intuitively: a generic function should always be a subtype of its instantiations.
        if (superFunction->generics.size() != subFunction->generics.size() && !superFunction->generics.empty())
            result.andAlso({false}).withError(
                TypeError{scope->location, GenericTypeCountMismatch{superFunction->generics.size(), subFunction->generics.size()}}
            );

        if (superFunction->genericPacks.size() != subFunction->genericPacks.size() && !superFunction->genericPacks.empty())
            result.andAlso({false}).withError(
                TypeError{scope->location, GenericTypePackCountMismatch{superFunction->genericPacks.size(), subFunction->genericPacks.size()}}
            );
    }

    if (!subFunction->generics.empty())
    {
        for (TypeId g : subFunction->generics)
        {
            g = follow(g);
            if (const GenericType* gen = get<GenericType>(g))
            {
                auto bounds = env.DEPRECATED_mappedGenerics.find(g);
                LUAU_ASSERT(bounds && !bounds->empty());
                // Check the bounds are valid
                result.andAlso(checkGenericBounds(bounds->back(), env, scope, gen->name));

                bounds->pop_back();
            }
        }
    }

    if (!subFunction->genericPacks.empty())
    {
        env.DEPRECATED_mappedGenericPacks.popFrame();
        // This result isn't cacheable, because we may need it to populate the generic pack mapping environment again later
        result.isCacheable = false;
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const TableType* subTable, const PrimitiveType* superPrim, NotNull<Scope> scope)
{
    SubtypingResult result{false};
    if (superPrim->type == PrimitiveType::Table)
    {
        result.isSubtype = true;
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const PrimitiveType* subPrim, const TableType* superTable, NotNull<Scope> scope)
{
    SubtypingResult result{false};
    if (subPrim->type == PrimitiveType::String)
    {
        if (auto metatable = getMetatable(builtinTypes->stringType, builtinTypes))
        {
            if (auto mttv = get<TableType>(follow(metatable)))
            {
                if (auto it = mttv->props.find("__index"); it != mttv->props.end())
                {
                    // the `string` metatable should not have any write-only types.
                    LUAU_ASSERT(*it->second.readTy);

                    if (auto stringTable = get<TableType>(*it->second.readTy))
                    {
                        result.orElse(isCovariantWith(env, stringTable, superTable, scope)
                                          .withSubPath(TypePath::PathBuilder().mt().readProp("__index").build()));
                    }
                }
            }
        }
    }
    else if (subPrim->type == PrimitiveType::Table)
    {
        const bool isSubtype = superTable->props.empty() && (!superTable->indexer.has_value() || superTable->state == TableState::Generic);
        return {isSubtype};
    }

    return result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const SingletonType* subSingleton,
    const TableType* superTable,
    NotNull<Scope> scope
)
{
    SubtypingResult result{false};
    if (get<StringSingleton>(subSingleton))
    {
        if (auto metatable = getMetatable(builtinTypes->stringType, builtinTypes))
        {
            if (auto mttv = get<TableType>(follow(metatable)))
            {
                if (auto it = mttv->props.find("__index"); it != mttv->props.end())
                {
                    // the `string` metatable should not have any write-only types.
                    LUAU_ASSERT(*it->second.readTy);

                    if (auto stringTable = get<TableType>(*it->second.readTy))
                    {
                        result.orElse(isCovariantWith(env, stringTable, superTable, scope)
                                          .withSubPath(TypePath::PathBuilder().mt().readProp("__index").build()));
                    }
                }
            }
        }
    }
    return result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const TableIndexer& subIndexer,
    const TableIndexer& superIndexer,
    NotNull<Scope> scope
)
{
    if (subIndexer.isReadOnly && !superIndexer.isReadOnly)
    {
        return SubtypingResult{false}
            .withBothComponent(TypePath::TypeField::IndexResult)
            .withPropertyModifierViolation();
    }

    bool hasErrorSuppression = false;
    bool shouldSuppressErrors = true;

    SubtypingResult result{true};

    auto record = [&](SubtypingResult subResult)
    {
        hasErrorSuppression |= subResult.isErrorSuppressing;
        shouldSuppressErrors &= subResult.isSubtype || subResult.isErrorSuppressing;
        result.andAlso(std::move(subResult));
    };

    record(isInvariantWith(env, subIndexer.indexType, superIndexer.indexType, scope).withBothComponent(TypePath::TypeField::IndexLookup));

    // Value-type variance: read-only super → covariant; read-write super → invariant.
    if (superIndexer.isReadOnly)
        record(
            isCovariantWith(env, subIndexer.indexResultType, superIndexer.indexResultType, scope).withBothComponent(TypePath::TypeField::IndexResult)
        );
    else
        record(
            isInvariantWith(env, subIndexer.indexResultType, superIndexer.indexResultType, scope).withBothComponent(TypePath::TypeField::IndexResult)
        );

    result.isErrorSuppressing = hasErrorSuppression && shouldSuppressErrors;

    return result;
}

SubtypingResult Subtyping::isCovariantWith_DEPRECATED(
    SubtypingEnvironment& env,
    const TableIndexer& subIndexer,
    const TableIndexer& superIndexer,
    NotNull<Scope> scope
)
{
    SubtypingResult result{false};
    if (subIndexer.isReadOnly && !superIndexer.isReadOnly)
    {
        result.withBothComponent(TypePath::TypeField::IndexResult);
        result.withPropertyModifierViolation();
        return result;
    }

    result = isInvariantWith(env, subIndexer.indexType, superIndexer.indexType, scope).withBothComponent(TypePath::TypeField::IndexLookup);

    // Value-type variance: read-only super → covariant; read-write super → invariant.
    if (superIndexer.isReadOnly)
        result.andAlso(
            isCovariantWith(env, subIndexer.indexResultType, superIndexer.indexResultType, scope).withBothComponent(TypePath::TypeField::IndexResult)
        );
    else
        result.andAlso(
            isInvariantWith(env, subIndexer.indexResultType, superIndexer.indexResultType, scope).withBothComponent(TypePath::TypeField::IndexResult)
        );

    return result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const Property& subProp,
    const Property& superProp,
    const std::string& name,
    NotNull<Scope> scope
)
{
    SubtypingResult res{true};

    if (superProp.isShared() && subProp.isShared())
    {
        res.andAlso(isInvariantWith(env, *subProp.readTy, *superProp.readTy, scope).withBothComponent(TypePath::Property::read(name)));
    }
    else
    {
        if (superProp.readTy.has_value() && subProp.readTy.has_value())
            res.andAlso(isCovariantWith(env, *subProp.readTy, *superProp.readTy, scope).withBothComponent(TypePath::Property::read(name)));
        if (superProp.writeTy.has_value() && subProp.writeTy.has_value())
            res.andAlso(isContravariantWith(env, *subProp.writeTy, *superProp.writeTy, scope).withBothComponent(TypePath::Property::write(name)));

        if (superProp.isReadWrite())
        {
            if (subProp.isReadOnly())
                res.andAlso(SubtypingResult{false}.withBothComponent(TypePath::Property::read(name)).withPropertyModifierViolation());
            else if (subProp.isWriteOnly())
                res.andAlso(SubtypingResult{false}.withBothComponent(TypePath::Property::write(name)).withPropertyModifierViolation());
        }
    }

    return res;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const std::shared_ptr<const NormalizedType>& subNorm,
    const std::shared_ptr<const NormalizedType>& superNorm,
    NotNull<Scope> scope
)
{
    if (!subNorm || !superNorm)
        return {false, true};

    SubtypingResult result = isCovariantWith(env, subNorm->tops, superNorm->tops, scope);
    result.andAlso(isCovariantWith(env, subNorm->booleans, superNorm->booleans, scope));
    result.andAlso(isCovariantWith(env, subNorm->externTypes, superNorm->externTypes, scope)
                       .orElse(isCovariantWith(env, subNorm->externTypes, superNorm->tables, scope)));
    result.andAlso(isCovariantWith(env, subNorm->errors, superNorm->errors, scope));
    result.andAlso(isCovariantWith(env, subNorm->nils, superNorm->nils, scope));
    result.andAlso(isCovariantWith(env, subNorm->numbers, superNorm->numbers, scope));
    if (FFlag::LuauRefactorStringSemanticSubtyping)
    {
        auto subResult = std::make_unique<SubtypingResult>(SubtypingResult{false});
        subResult->orElse(isCovariantWith(env, subNorm->strings, superNorm->strings, scope));
        subResult->orElse(isCovariantWith(env, subNorm->strings, superNorm->tables, scope));
        result.andAlso(std::move(*subResult));
    }
    else
    {
        result.andAlso(isCovariantWith(env, subNorm->strings, superNorm->strings, scope));
        result.andAlso(isCovariantWith(env, subNorm->strings, superNorm->tables, scope));
    }
    result.andAlso(isCovariantWith(env, subNorm->threads, superNorm->threads, scope));
    result.andAlso(isCovariantWith(env, subNorm->buffers, superNorm->buffers, scope));
    result.andAlso(isCovariantWith(env, subNorm->tables, superNorm->tables, scope));
    result.andAlso(isCovariantWith(env, subNorm->functions, superNorm->functions, scope));
    // isCovariantWith(subNorm->tyvars, superNorm->tyvars);
    return result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const NormalizedExternType& subExternType,
    const NormalizedExternType& superExternType,
    NotNull<Scope> scope
)
{
    SubtypingResult all{true};

    for (const auto& [subExternTypeTy, _] : subExternType.externTypes)
    {
        SubtypingResult result;

        for (const auto& [superExternTypeTy, superNegations] : superExternType.externTypes)
        {
            result.orElse(isCovariantWith(env, subExternTypeTy, superExternTypeTy, scope));
            if (!result.isSubtype)
                continue;

            for (TypeId negation : superNegations)
            {
                result.andAlso(SubtypingResult::negate(isCovariantWith(env, subExternTypeTy, negation, scope)));
                if (result.isSubtype)
                    break;
            }
        }

        if (!result.isSubtype)
            return result;

        all.restsOn = std::min(all.restsOn, result.restsOn);
    }

    return all;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const NormalizedExternType& subExternType,
    const TypeIds& superTables,
    NotNull<Scope> scope
)
{
    SubtypingResult all{true};

    for (const auto& [subExternTypeTy, _] : subExternType.externTypes)
    {
        SubtypingResult result;

        for (TypeId superTableTy : superTables)
            result.orElse(isCovariantWith(env, subExternTypeTy, superTableTy, scope));

        if (!result.isSubtype)
            return result;

        all.restsOn = std::min(all.restsOn, result.restsOn);
    }

    return all;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const NormalizedStringType& subString,
    const NormalizedStringType& superString,
    NotNull<Scope> scope
)
{
    bool isSubtype = Luau::isSubtype(subString, superString);
    return {isSubtype};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const NormalizedStringType& subString,
    const TypeIds& superTables,
    NotNull<Scope> scope
)
{
    if (subString.isNever())
        return {true};

    if (subString.isCofinite)
    {
        SubtypingResult result;
        for (const auto& superTable : superTables)
        {
            result.orElse(isCovariantWith(env, builtinTypes->stringType, superTable, scope));
            if (result.isSubtype)
                return result;
        }
        return result;
    }

    // Finite case
    // S = s1 | s2 | s3 ... sn <: t1 | t2 | ... | tn
    // iff for some ti, S <: ti
    // iff for all sj, sj <: ti
    for (const auto& superTable : superTables)
    {
        SubtypingResult result{true};
        for (const auto& [_, subString] : subString.singletons)
        {
            result.andAlso(isCovariantWith(env, subString, superTable, scope));
            if (!result.isSubtype)
                break;
        }

        if (!result.isSubtype)
            continue;
        else
            return result;
    }

    return {false};
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const NormalizedFunctionType& subFunction,
    const NormalizedFunctionType& superFunction,
    NotNull<Scope> scope
)
{
    if (subFunction.isNever())
        return {true};
    else if (superFunction.isTop)
        return {true};
    else
        return isCovariantWith(env, subFunction.parts, superFunction.parts, scope);
}

SubtypingResult Subtyping::isCovariantWith(SubtypingEnvironment& env, const TypeIds& subTypes, const TypeIds& superTypes, NotNull<Scope> scope)
{
    auto result = std::make_unique<SubtypingResult>();
    result->isSubtype = true;

    for (TypeId subTy : subTypes)
    {
        auto innerResult = std::make_unique<SubtypingResult>();

        for (TypeId superTy : superTypes)
        {
            innerResult->orElse(isCovariantWith(env, subTy, superTy, scope));

            if (innerResult->normalizationTooComplex)
                return SubtypingResult{false, /* normalizationTooComplex */ true};
        }

        result->andAlso(*innerResult);
    }

    return *result;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const VariadicTypePack* subVariadic,
    const VariadicTypePack* superVariadic,
    NotNull<Scope> scope
)
{
    return isCovariantWith(env, subVariadic->ty, superVariadic->ty, scope).withBothComponent(TypePath::TypeField::Variadic);
}

bool Subtyping::bindGeneric(SubtypingEnvironment& env, TypeId subTy, TypeId superTy) const
{
    if (FFlag::LuauReworkSubtypingSubstitutions2)
    {
        env.bindGeneric(subTy, superTy);
        return true;
    }

    subTy = follow(subTy);
    superTy = follow(superTy);
    std::optional<SubtypingEnvironment::GenericBounds> originalSubTyBounds = std::nullopt;

    if (const auto subBounds = env.DEPRECATED_mappedGenerics.find(subTy); subBounds && !subBounds->empty())
    {
        LUAU_ASSERT(get<GenericType>(subTy));

        originalSubTyBounds = SubtypingEnvironment::GenericBounds{subBounds->back()};

        auto& [lowerSubBounds, upperSubBounds, _fresh, _instantiated] = subBounds->back();

        if (const auto superBounds = env.DEPRECATED_mappedGenerics.find(superTy); superBounds && !superBounds->empty())
        {
            LUAU_ASSERT(get<GenericType>(superTy));

            const auto& [lowerSuperBounds, upperSuperBounds, _fresh, _instantiated] = superBounds->back();

            maybeUpdateBounds(subTy, superTy, upperSubBounds, lowerSuperBounds, upperSuperBounds);
        }
        else
            upperSubBounds.insert(superTy);
    }

    if (const auto superBounds = env.DEPRECATED_mappedGenerics.find(superTy); superBounds && !superBounds->empty())
    {
        LUAU_ASSERT(get<GenericType>(superTy));

        auto& [lowerSuperBounds, upperSuperBounds, _fresh, _instantiated] = superBounds->back();

        if (originalSubTyBounds)
        {
            LUAU_ASSERT(get<GenericType>(subTy));

            const auto& [originalLowerSubBound, originalUpperSubBound, _fresh, _instantiated] = *originalSubTyBounds;

            maybeUpdateBounds(superTy, subTy, lowerSuperBounds, originalUpperSubBound, originalLowerSubBound);
        }
        else
            lowerSuperBounds.insert(subTy);
    }

    return true;
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const TypeFunctionInstanceType* subFunctionInstance,
    const TypeId superTy,
    NotNull<Scope> scope
)
{
    // Reduce the type function instance
    auto [ty, errors] = handleTypeFunctionReductionResult(subFunctionInstance, scope);

    // If we return optional, that means the type function was irreducible - we can reduce that to never
    return isCovariantWith(env, ty, superTy, scope).withErrors(errors).withSubComponent(TypePath::Reduction{ty});
}

SubtypingResult Subtyping::isCovariantWith(
    SubtypingEnvironment& env,
    const TypeId subTy,
    const TypeFunctionInstanceType* superFunctionInstance,
    NotNull<Scope> scope
)
{
    // Reduce the type function instance
    auto [ty, errors] = handleTypeFunctionReductionResult(superFunctionInstance, scope);
    return isCovariantWith(env, subTy, ty, scope).withErrors(errors).withSuperComponent(TypePath::Reduction{ty});
}

template<typename T, typename Container>
TypeId Subtyping::makeAggregateType(const Container& container, TypeId orElse)
{
    if (container.empty())
        return orElse;
    else if (container.size() == 1)
        return *begin(container);
    else
        return arena->addType(T{std::vector<TypeId>(begin(container), end(container))});
}

std::pair<TypeId, ErrorVec> Subtyping::handleTypeFunctionReductionResult(const TypeFunctionInstanceType* functionInstance, NotNull<Scope> scope)
{
    TypeFunctionContext context{arena, builtinTypes, scope, normalizer, typeFunctionRuntime, iceReporter, NotNull{&limits}, NotNull{this}};

    TypeId function = arena->addType(*functionInstance);
    FunctionGraphReductionResult result = reduceTypeFunctions(function, {}, NotNull{&context}, true);
    ErrorVec errors;
    if (result.blockedTypes.size() != 0 || result.blockedPacks.size() != 0)
    {
        errors.emplace_back(Location{}, UninhabitedTypeFunction{function});
        return {builtinTypes->neverType, errors};
    }
    if (result.reducedTypes.contains(function))
        return {function, errors};
    return {builtinTypes->neverType, errors};
}

SubtypingResult Subtyping::trySemanticSubtyping(
    SubtypingEnvironment& env,
    TypeId subTy,
    TypeId superTy,
    NotNull<Scope> scope,
    SubtypingResult& original
)
{
    const auto normalize = [&](TypeId ty) -> std::shared_ptr<const NormalizedType>
    {
        if (env.tooComplexToNormalize.contains(ty))
            return nullptr;

        std::shared_ptr<const NormalizedType> normal = normalizer->normalize(ty);
        if (!normal && FFlag::LuauFixRecursiveExternSubtyping)
            env.tooComplexToNormalize.insert(ty);
        return normal;
    };

    SubtypingResult semantic = isCovariantWith(env, normalize(subTy), normalize(superTy), scope);

    if (semantic.normalizationTooComplex)
    {
        return semantic;
    }
    else if (semantic.isSubtype)
    {
        semantic.reasoning.clear();
        return semantic;
    }

    return original;
}


SubtypingResult Subtyping::finalizeFrame(SubtypingEnvironment& env, NotNull<Scope> scope)
{
    SubtypingResult result{true};
    using TypePair = std::pair<TypeId, TypeId>;
    DenseHashSet<TypePair, TypePairHash> seen;
    struct PendingBoundRelation
    {
        TypeId generic;
        TypeId lower;
        TypeId upper;
    };
    std::vector<PendingBoundRelation> work;

    while (true)
    {
        work.clear();

        // 1) Collect lower-upper pairs that need relating
        env.forEachLocalGeneric([&](TypeId generic)
        {
            const auto bounds = env.getBounds(generic);
            LUAU_ASSERT(bounds);
            for (TypeId lower : bounds->lowerBound)
            {
                for (TypeId upper : bounds->upperBound)
                {
                    if (lower != upper && seen.try_insert({lower, upper}))
                        work.push_back({generic, lower, upper});
                }
            }
        });

        if (work.empty())
            break;

        // 2) Relate
        for (const auto& [generic, lower, upper] : work)
        {
            auto relation = isCovariantWith(env, lower, upper, scope);
            // These paths are relative to the bounds, not the original signature.
            relation.reasoning.clear();
            if (!relation.isSubtype && !relation.normalizationTooComplex)
            {
                const auto bounds = env.getBounds(generic);
                const auto gen = get<GenericType>(generic);
                if (bounds && gen)
                    relation.genericBoundsMismatches.emplace_back(gen->name, bounds->lowerBound, bounds->upperBound);
            }
            result.andAlso(std::move(relation));
            if (!result.isSubtype || result.normalizationTooComplex)
                return result;
        }

        // Relating the bounds can add new ones, so keep going until they stabilize.
    }

    env.forEachLocalGeneric([&](TypeId generic)
    {
        if (const auto* gen = get<GenericType>(generic))
        {
            const auto bounds = env.getBounds(generic);
            LUAU_ASSERT(bounds);
            result.andAlso(checkGenericBounds(*bounds, env, scope, gen->name));
        }
    });

    return result;
}

SubtypingResult Subtyping::checkGenericBounds(
    const SubtypingEnvironment::GenericBounds& bounds,
    SubtypingEnvironment& env,
    NotNull<Scope> scope,
    std::string_view genericName
)
{
    SubtypingResult result{true};

    const auto& [lb, ub, _fresh, _instantiated] = bounds;

    UnionBuilder aggregateLowerBound{arena, builtinTypes};
    aggregateLowerBound.reserve(lb.size());
    for (TypeId t : lb)
    {
        if (FFlag::LuauReworkSubtypingSubstitutions2)
        {
            if (env.wasMappedType(t) && !env.isBound(t))
                continue;
        }
        else
        {
            if (const auto mappedBounds = env.DEPRECATED_mappedGenerics.find(t); mappedBounds && mappedBounds->empty())
                continue;
        }
        aggregateLowerBound.add(t);
    }
    TypeId lowerBound = aggregateLowerBound.build();

    IntersectionBuilder aggregateUpperBound{arena, builtinTypes};
    aggregateUpperBound.reserve(ub.size());
    for (TypeId t : ub)
    {
        if (FFlag::LuauReworkSubtypingSubstitutions2)
        {
            if (env.wasMappedType(t) && !env.isBound(t))
                continue;
        }
        else
        {
            if (const auto mappedBounds = env.DEPRECATED_mappedGenerics.find(t); mappedBounds && mappedBounds->empty())
                continue;
        }
        aggregateUpperBound.add(t);
    }
    TypeId upperBound = aggregateUpperBound.build();

    if (auto substLowerBound = env.applyMappedGenerics(builtinTypes, arena, lowerBound, iceReporter))
        lowerBound = *substLowerBound;

    if (auto substUpperBound = env.applyMappedGenerics(builtinTypes, arena, upperBound, iceReporter))
        upperBound = *substUpperBound;

    std::shared_ptr<const NormalizedType> nt = normalizer->normalize(upperBound);
    // we say that the result is true if normalization failed because complex types are likely to be inhabited.
    NormalizationResult res = nt ? normalizer->isInhabited(nt.get()) : NormalizationResult::True;

    if (!nt || res == NormalizationResult::HitLimits)
        result.normalizationTooComplex = true;
    else if (res == NormalizationResult::False)
    {
        /* If the normalized upper bound we're mapping to a generic is
         * uninhabited, then we must consider the subtyping relation not to
         * hold.
         *
         * This happens eg in <T>() -> (T, T) <: () -> (string, number)
         *
         * T appears in covariant position and would have to be both string
         * and number at once.
         *
         * No actual value is both a string and a number, so the test fails.
         *
         * TODO: We'll need to add explanatory context here.
         */
        result.isSubtype = false;
    }

    SubtypingEnvironment boundsEnv;
    boundsEnv.parent = &env;
    if (FFlag::LuauSubtypingSharedIterationCount)
        boundsEnv.iterationCount = env.iterationCount;
    SubtypingResult boundsResult = isCovariantWith(boundsEnv, lowerBound, upperBound, scope);
    boundsResult.reasoning.clear();

    if (res == NormalizationResult::False)
        result.genericBoundsMismatches.emplace_back(std::string(genericName), bounds.lowerBound, bounds.upperBound);
    else if (!boundsResult.isSubtype)
    {
        // Check if the bounds are error suppressing before reporting a mismatch
        switch (shouldSuppressErrors(normalizer, lowerBound).orElse(shouldSuppressErrors(normalizer, upperBound)))
        {
        case ErrorSuppression::Suppress:
            break;
        case ErrorSuppression::NormalizationFailed:
            // intentionally fallthrough here since we couldn't prove this was error-suppressing
            [[fallthrough]];
        case ErrorSuppression::DoNotSuppress:
            result.genericBoundsMismatches.emplace_back(std::string(genericName), bounds.lowerBound, bounds.upperBound);
            break;
        default:
            LUAU_ASSERT(0);
            break;
        }
    }

    result.andAlso(boundsResult);

    return result;
}

} // namespace Luau
