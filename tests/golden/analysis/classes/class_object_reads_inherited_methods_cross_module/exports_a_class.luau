--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true,LuauExportValueSyntax=true

export open class Base
    function baseStatic(): string
        return "base"
    end

    function baseMethod(self): number
        return 1
    end
end
