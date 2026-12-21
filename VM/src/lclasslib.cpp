#include "lapi.h"
#include "lclass.h"
#include "lgc.h"
#include "lmem.h"
#include "lobject.h"
#include "lua.h"
#include "lualib.h"
#include "lstate.h"
#include "lstring.h"
#include "ltable.h"
#include "ltm.h"

/**
 * class.isa(obj: any, class: class): boolean
 */
static int class_isa(lua_State* L)
{
    luaL_checkany(L, 1);
    luaL_checktype(L, 2, LUA_TCLASS);

    const TValue* obj = luaA_toobject(L, 1);

    if (!ttisobject(obj))
    {
        lua_pushboolean(L, false);
        return 1;
    }

    const TValue* cls = luaA_toobject(L, 2);

    const LuauClass* lclass = classvalue(cls);

    lua_pushboolean(L, luaR_isinstance(objectvalue(obj), lclass));

    return 1;
}

static int class_classof(lua_State* L)
{
    luaL_checkany(L, 1);
    if (!lua_isobject(L, 1))
    {
        lua_pushnil(L);
        return 1;
    }
    const TValue* inst = luaA_toobject(L, 1);
    const LuauObject* ci = objectvalue(inst);
    luaA_pushclass(L, ci->lclass);
    return 1;
}

// Returns whether a class may define the given metamethod. Must accept the same names as kAllowedMetamethods in Parser.cpp
static bool isclassmetamethod(lua_State* L, const TString* name)
{
    for (int i = 0; i < TM_N; i++)
    {
        if (name != L->global->tmname[i])
            continue;

        switch (i)
        {
        case TM_INDEX:
        case TM_NEWINDEX:
        case TM_MODE:
        case TM_NAMECALL:
        case TM_TYPE:
        case TM_METATABLE:
            return false;
        default:
            return true;
        }
    }

    return name == luaS_newliteral(L, "__init") || name == luaS_newliteral(L, "__tostring");
}

// Assigns the next offset to a new public member, applying the same naming rules as the parser does for class declarations
static void addmember(lua_State* L, LuaTable* memberstooffset, TString* name, uint32_t offset, bool ismethod)
{
    const char* str = getstr(name);

    if (str[0] == '_' && str[1] != '_')
        luaL_error(L, "public class member '%s' cannot begin with '_'", str);

    if (str[0] == '_' && str[1] == '_')
    {
        if (!ismethod)
            luaL_error(L, "class field '%s' cannot start with '__'", str);
        if (!isclassmetamethod(L, name))
            luaL_error(L, "cannot use '%s' as a class method name: names starting with '__' are reserved", str);
    }

    if (!ttisnil(luaH_getstr(memberstooffset, name)))
        luaL_error(L, "duplicate class member '%s'", str);

    TValue* slot = luaH_setstr(L, memberstooffset, name);
    setnvalue(slot, offset);
}

/**
 * class.create(
 *     name: string,
 *     fields: {string}?,
 *     methods: {[string]: (...any) -> (...any)}?,
 *     extends: class?,
 *     open: boolean?
 * ): class
 */
static int class_create(lua_State* L)
{
    const int nameidx = 1, fieldsidx = 2, methodsidx = 3, extendsidx = 4, openidx = 5;

    bool hasfields = !lua_isnoneornil(L, fieldsidx);
    bool hasmethods = !lua_isnoneornil(L, methodsidx);
    bool hassuper = !lua_isnoneornil(L, extendsidx);

    luaL_checktype(L, nameidx, LUA_TSTRING);
    if (hasfields)
        luaL_checktype(L, fieldsidx, LUA_TTABLE);
    if (hasmethods)
        luaL_checktype(L, methodsidx, LUA_TTABLE);
    if (hassuper)
        luaL_checktype(L, extendsidx, LUA_TCLASS);
    bool isopen = luaL_optboolean(L, openidx, false) != 0;

    lua_settop(L, openidx);
    luaC_checkGC(L);

    // Keep the table on the stack until the class takes ownership of it
    lua_newtable(L);

    LuaTable* memberstooffset = hvalue(luaA_toobject(L, -1));

    uint32_t numfields = 0;
    uint32_t nummethods = 0;

    if (hasfields)
    {
        int length = lua_objlen(L, fieldsidx);

        for (int i = 1; i <= length; i++)
        {
            if (lua_rawgeti(L, fieldsidx, i) != LUA_TSTRING)
                luaL_error(L, "class field names must be strings, got %s", luaL_typename(L, -1));

            addmember(L, memberstooffset, tsvalue(luaA_toobject(L, -1)), numfields++, /* ismethod= */ false);
            lua_pop(L, 1);
        }

        int entries = 0;
        lua_pushnil(L);
        while (lua_next(L, fieldsidx))
        {
            entries++;
            lua_pop(L, 1);
        }

        if (entries != length)
            luaL_error(L, "class fields must be an array of field names");
    }

    if (hasmethods)
    {
        lua_pushnil(L);
        while (lua_next(L, methodsidx))
        {
            if (lua_type(L, -2) != LUA_TSTRING)
                luaL_error(L, "class method names must be strings, got %s", luaL_typename(L, -2));
            if (lua_type(L, -1) != LUA_TFUNCTION)
                luaL_error(L, "class method '%s' must be a function, got %s", lua_tostring(L, -2), luaL_typename(L, -1));

            addmember(L, memberstooffset, tsvalue(luaA_toobject(L, -2)), numfields + nummethods++, /* ismethod= */ true);
            lua_pop(L, 1);
        }
    }

    TString* initname = luaS_newliteral(L, "__init");
    if (ttisnil(luaH_getstr(memberstooffset, initname)))
        addmember(L, memberstooffset, initname, numfields + nummethods++, /* ismethod= */ true);

    memberstooffset->readonly = true;

    LuauClass* classobject = NULL;

    {
        ScopedDisableGC disablegc{L->global};

        // Ownership of this array is transferred to the class later
        TString** offsettomember = luaM_newarray(L, numfields + nummethods, TString*, L->activememcat);

        for (int i = 0; i < sizenode(memberstooffset); i++)
        {
            LuaNode* node = gnode(memberstooffset, i);

            if (!ttisnil(gval(node)))
                offsettomember[uint32_t(nvalue(gval(node)))] = tsvalue(gkey(node));
        }

        TString* name = tsvalue(luaA_toobject(L, nameidx));
        classobject = luaR_newclass(L, name, memberstooffset, offsettomember, numfields, nummethods, 0, 0, getcurrenv(L));
        classobject->isopen = isopen;

        // Inheritance has to happen before methods are added
        if (hassuper)
            classobject = luaR_inheritclass(L, classobject, classvalue(luaA_toobject(L, extendsidx)));
    }

    luaC_threadbarrier(L);
    luaA_pushclass(L, classobject);

    if (hasmethods)
    {
        lua_pushnil(L);
        while (lua_next(L, methodsidx))
        {
            TValue method = *luaA_toobject(L, -1);
            luaR_addpublicstaticmember(L, classobject, tsvalue(luaA_toobject(L, -2)), &method);
            lua_pop(L, 1);
        }
    }

    return 1;
}

static const luaL_Reg classlib[] = {
    {"isa", class_isa},
    {"classof", class_classof},
    {"create", class_create},
    {nullptr, nullptr},
};

/*
** Open class library
*/
int luaopen_class(lua_State* L)
{
    luaL_register(L, LUA_CLASSLIBNAME, classlib);
    return 1;
}