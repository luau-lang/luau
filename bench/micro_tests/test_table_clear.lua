local function prequire(name) local success, result = pcall(require, name); return success and result end
local bench = script and require(script.Parent.bench_support) or prequire("bench_support") or require("../bench_support")

bench.runCode(function()
	local t = table.create(5)
	for i = 1, 1000000 do
		table.clear(t)
		table.clear(t)
		table.clear(t)
		table.clear(t)
		table.clear(t)
	end
end, "table: clear (small array)")

bench.runCode(function()
	local t = table.create(10000)
	for i = 1, 50000 do
		table.clear(t)
	end
end, "table: clear (large array)")

local hashtable = {}
for i = 1, 2000 do
	hashtable["h" .. i] = true
end

bench.runCode(function()
	for i = 1, 50000 do
		table.clear(hashtable)
	end
end, "table: clear (hash)")
