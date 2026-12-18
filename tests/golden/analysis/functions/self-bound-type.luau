--!golden fflags=LuauTypeFunctionRejectSelfReduction=true

local data = { A = 0 }

local function id<T>(x: T): T
	return x
end

local get = function<K>(k: K): index<typeof(data), K>
	return id(data[k])
end

local function set(v: number) end

set(get("A"))
