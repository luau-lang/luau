--!golden fflags=DebugLuauUserDefinedClasses=true,DebugLuauUserDefinedClassesRuntime=true,LuauExportValueSyntax=true,LuauExportValueTypecheck=true

const M = require("@self/exports_a_class")

class Derived extends M.Base
end

const d = Derived {}
const s = Derived.baseStatic()
const m = Derived.baseMethod(d)

local _s: _luau_print<typeof(s)>
local _m: _luau_print<typeof(m)>

print(s, m)

const _missing = Derived.missing
