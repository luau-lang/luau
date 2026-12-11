--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class Base
    private _value: number

    function __init(self, value: number)
        self._value = value
    end

    function inspect(self)
        local class Derived extends Base
            private _value: string

            function __init(self, value: number)
                Base.__init(self, value)
                self._value = tostring(value)
            end
        end

        local derived = Derived(2)

        local _fromSelf = self._value
        local _fromDerived = derived._value

        local _: _luau_print<typeof(self._value)>
        local _: _luau_print<typeof(derived._value)>

        derived._value = "not a number"
    end
end

Base(1):inspect()
