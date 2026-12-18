--!golden fflags=LuauTypeFunctionRejectSelfReduction=true

-- Assigning `v` adds the indexer `[K]: index<typeof(data), K>` to `data`.
-- That instance's table argument is `data` itself, so it reduces to itself.

local data = { A = 0 }

local set = function<K>(k: K, v: index<typeof(data), K>)
	data[k] = v
end

set("A", 1)
