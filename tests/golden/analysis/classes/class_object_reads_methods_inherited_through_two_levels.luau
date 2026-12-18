--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class A
    function aStatic(): string
        return "a"
    end

    function aMethod(self): number
        return 1
    end

    function shadowed(): string | number
        return 0
    end
end

open class B extends A
    function bStatic(): boolean
        return true
    end

    function shadowed(): string
        return "b"
    end
end

class C extends B
end

local c = C {}
local s = C.aStatic()
local m = C.aMethod(c)
local b = C.bStatic()
local sh = C.shadowed()

local _s: _luau_print<typeof(s)>
local _m: _luau_print<typeof(m)>
local _b: _luau_print<typeof(b)>
local _sh: _luau_print<typeof(sh)>

print(s, m, b, sh)
