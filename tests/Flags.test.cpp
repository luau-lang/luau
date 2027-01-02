// This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details
#include "Luau/Common.h"
#include "Luau/Flags.h"

#include "ScopedFlags.h"

#include "doctest.h"

LUAU_FASTFLAGVARIABLE(DebugLuauTestFlagBool)
LUAU_FASTFLAGVARIABLE(DebugLuauTestFlagVersioned)
LUAU_FASTINTVARIABLE(DebugLuauTestFlagInt, 42)
LUAU_FASTINTVARIABLE(DebugLuauTestFlagVersionedInt, 7)
LUAU_FLAGVERSION(DebugLuauTestFlagVersioned, 2)
LUAU_FLAGVERSION(DebugLuauTestFlagVersionedInt, 3)

TEST_SUITE_BEGIN("Flags");

TEST_CASE("boolean_flags_can_be_set")
{
    ScopedFastFlag boolFlag{FFlag::DebugLuauTestFlagBool, false};
    ScopedFastFlag versionedFlag{FFlag::DebugLuauTestFlagVersioned, false};

    setLuauFlags("DebugLuauTestFlagBool");
    CHECK(FFlag::DebugLuauTestFlagBool.value);

    setLuauFlags("DebugLuauTestFlagBool=false");
    CHECK(!FFlag::DebugLuauTestFlagBool.value);

    setLuauFlags("DebugLuauTestFlagBool=true");
    CHECK(FFlag::DebugLuauTestFlagBool.value);

    setLuauFlags("DebugLuauTestFlagVersioned2=true");
    CHECK(FFlag::DebugLuauTestFlagVersioned.value);

    setLuauFlags("DebugLuauTestFlagVersioned2=false");
    CHECK(!FFlag::DebugLuauTestFlagVersioned.value);
}

TEST_CASE("integer_flags_can_be_set")
{
    ScopedFastInt intFlag{FInt::DebugLuauTestFlagInt, 42};
    ScopedFastInt versionedFlag{FInt::DebugLuauTestFlagVersionedInt, 7};

    setLuauFlags("DebugLuauTestFlagInt=5000");
    CHECK(FInt::DebugLuauTestFlagInt.value == 5000);

    setLuauFlags("DebugLuauTestFlagInt=-25");
    CHECK(FInt::DebugLuauTestFlagInt.value == -25);

    setLuauFlags("DebugLuauTestFlagInt=0");
    CHECK(FInt::DebugLuauTestFlagInt.value == 0);

    setLuauFlags("DebugLuauTestFlagVersionedInt3=123");
    CHECK(FInt::DebugLuauTestFlagVersionedInt.value == 123);
}

TEST_CASE("multiple_flags_can_be_set_in_one_list")
{
    ScopedFastFlag boolFlag{FFlag::DebugLuauTestFlagBool, false};
    ScopedFastInt intFlag{FInt::DebugLuauTestFlagInt, 42};

    setLuauFlags("DebugLuauTestFlagBool=true,DebugLuauTestFlagInt=123,DebugLuauTestFlagBool=false");
    CHECK(!FFlag::DebugLuauTestFlagBool.value);
    CHECK(FInt::DebugLuauTestFlagInt.value == 123);
}

TEST_CASE("invalid_integer_values_are_ignored")
{
    ScopedFastInt intFlag{FInt::DebugLuauTestFlagInt, 42};

    setLuauFlags("DebugLuauTestFlagInt=notanumber");
    CHECK(FInt::DebugLuauTestFlagInt.value == 42);

    setLuauFlags("DebugLuauTestFlagInt=12abc");
    CHECK(FInt::DebugLuauTestFlagInt.value == 42);

    setLuauFlags("DebugLuauTestFlagInt=1.5");
    CHECK(FInt::DebugLuauTestFlagInt.value == 42);

    setLuauFlags("DebugLuauTestFlagInt=99999999999999999999");
    CHECK(FInt::DebugLuauTestFlagInt.value == 42);
}

TEST_SUITE_END();
