--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class Base
    private _baseValue: number

    function __init(self, value: number)
        self._baseValue = value
    end

    function inspect(self)
        local class Derived extends Base
            function __init(self, value: number)
                Base.__init(self, value)
            end
        end

        local derived = Derived(2)

        local _fromSelf = self._baseValue
        local _fromDerived = derived._baseValue

        local _: _luau_print<typeof(self._baseValue)>
        local _: _luau_print<typeof(derived._baseValue)>

        derived._baseValue = "not a number"
    end
end

Base(1):inspect()
