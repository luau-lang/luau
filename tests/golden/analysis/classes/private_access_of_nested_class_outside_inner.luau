--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true

local class Alpha
    function run(self)
        local class Beta
            private _field: number

            function __init(self)
                self._field = 42
            end
        end

        local b = Beta()
        print(b._field)
    end
end

Alpha({}):run()