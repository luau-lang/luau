--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class Base
    public baseField: number

    function baseStatic(): string
        return "base"
    end

    function baseMethod(self): number
        return self.baseField
    end
end

class Derived extends Base
    function derivedStatic(): boolean
        return true
    end
end

local _base: _luau_print<keyof<typeof(Base)>>
local _derived: _luau_print<keyof<typeof(Derived)>>
