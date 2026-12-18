--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

open class Base
    private function _helper(self): number
        return 1
    end

    function inspect(self)
        local class Derived extends Base
            private function _helper(self): string
                return "one"
            end

            private function _differentHelper(self)
            end
        end

        local derived = Derived {}

        derived._helper = nil :: any

        local _: _luau_print<typeof(self._helper)>
        local _: _luau_print<typeof(derived._helper)>

        derived:_differentHelper()
    end
end

(Base {}):inspect()
