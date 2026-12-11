--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class Base
    function baseMethod(self): number
        return 1
    end

    function baseStatic(): string
        return "base"
    end

    function shadowed(): string | number
        return 0
    end
end

class Derived extends Base
    function shadowed(): string
        return "derived"
    end
end

local d = Derived {}
local a = Derived.baseStatic()
local b = Derived.baseMethod(d)
local c = Derived.shadowed()

local _a: _luau_print<typeof(a)>
local _b: _luau_print<typeof(b)>
local _c: _luau_print<typeof(c)>

print(a, b, c)
