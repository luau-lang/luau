--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class Base
    public baseField: number

    function baseStatic(): string
        return "base"
    end

    function shadowed(): string | number
        return 0
    end
end

class Derived extends Base
    function derivedStatic(): boolean
        return true
    end

    function shadowed(): string
        return "derived"
    end
end

local _own: _luau_print<index<typeof(Derived), "derivedStatic">>
local _inherited: _luau_print<index<typeof(Derived), "baseStatic">>
local _shadowed: _luau_print<index<typeof(Derived), "shadowed">>
local _field: _luau_print<index<typeof(Derived), "baseField">>
