-- This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details
print('testing native atomic calls')

-- Each read lowers to one atomic call op
local function readAll(v: vec2)
	assert(is_native_if_supported(), "readAll must run natively")
	assert(v.NoGcNum == 1003, "CALL_ATOMIC_NOGC_NUM")               -- x(3) + bound ctx(1000)
	assert(v.NoGcInt == true, "CALL_ATOMIC_NOGC_INT")            -- x(3) > 0
	local lv = v.NoGcVec
	assert(lv.X == 3 and lv.Y == 4 and lv.Z == 7, "CALL_ATOMIC_NOGC_VEC") -- (x, y, x + y)
	local b = v.NoGcBoxed
	assert(b.X == 6 and b.Y == 8, "CALL_ATOMIC_NOGC_BOXED")       -- (x * 2, y * 2)
	assert(v.GcStr == "vec2!", "CALL_ATOMIC_GC")
	assert(v.GcGated == 3, "CALL_ATOMIC_GC_GATED permitted")     -- permitted gate -> x
end

readAll(vec2(3, 4))

-- A declined gate exits to the VM, which raises because vec2 has no such member
local deniedRanNative = false
local function readDenied(v: vec2)
	deniedRanNative = is_native_if_supported()
	return v.GcGatedDenied
end
assert(not pcall(readDenied, vec2(3, 4)), "CALL_ATOMIC_GC_GATED decline must exit to the VM")
assert(deniedRanNative, "readDenied must run natively")

return 'OK'
