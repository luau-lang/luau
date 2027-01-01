local function prequire(name) local success, result = pcall(require, name); return success and result end
local bench = script and require(script.Parent.bench_support) or prequire("bench_support") or require("../bench_support")

local function append(total, size)
    local chunk = table.create(size, 1)

    return function()
        local t = {}

        for i = 1, total / size do
            table.move(chunk, 1, size, #t + 1, t)
        end

        assert(#t == total)
    end
end

bench.runCode(append(16384, 4), "TableMove: append 4")
bench.runCode(append(16384, 64), "TableMove: append 64")
bench.runCode(append(16384, 1024), "TableMove: append 1024")
