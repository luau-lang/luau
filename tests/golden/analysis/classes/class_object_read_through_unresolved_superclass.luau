--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

class Dog extends nope_not_defined
    function bark(): string
        return "woof"
    end
end

local own = Dog.bark()
local missing = Dog.missing

local _own: _luau_print<typeof(own)>
local _missing: _luau_print<typeof(missing)>
