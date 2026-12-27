-- This file is part of the Luau programming language and is licensed under MIT License; see LICENSE.txt for details
print("testing coverage")

function foo()
	local x = 1
	local y = 2
	assert(x + y)
end

function bar()
	local function one(x)
		return x
	end

	local two = function(x)
		return x
	end

	one(1)
end

function validate(stats, hits, misses)
	local checked = {}

	for _,l in ipairs(hits) do
		if not (stats[l] and stats[l] > 0) then
			return false, string.format("expected line %d to be hit", l)
		end
		checked[l] = true
	end

	for _,l in ipairs(misses) do
		if not (stats[l] and stats[l] == 0) then
			return false, string.format("expected line %d to be missed", l)
		end
		checked[l] = true
	end

	for k,v in pairs(stats) do
		if type(k) == "number" and not checked[k] then
			return false, string.format("expected line %d to be absent", k)
		end
	end

	return true
end

foo()
c = getcoverage(foo)
assert(#c == 1)
assert(c[1].name == "foo")
assert(c[1].linedefined == 4)
assert(c[1].depth == 0)
assert(validate(c[1], {5, 6, 7}, {}))

bar()
c = getcoverage(bar)
assert(#c == 3)
assert(c[1].name == "bar")
assert(c[1].linedefined == 10)
assert(c[1].depth == 0)
assert(validate(c[1], {11, 15, 19}, {}))
assert(c[2].name == "one")
assert(c[2].linedefined == 11)
assert(c[2].depth == 1)
assert(validate(c[2], {12}, {}))
assert(c[3].name == nil)
assert(c[3].linedefined == 15)
assert(c[3].depth == 1)
assert(validate(c[3], {}, {16}))

-- Pad the parameters so FASTCALL3 stores R69 and R70 in AUX, which looks like COVERAGE with 70 hits.
local function write(flag, data,
	p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20,
	p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32, p33, p34, p35, p36, p37, p38, p39, p40,
	p41, p42, p43, p44, p45, p46, p47, p48, p49, p50, p51, p52, p53, p54, p55, p56, p57, p58, p59, p60,
	p61, p62, p63, p64, p65)
	if flag then
		buffer.writeu32(data, 0, 0)
	end
end

write(false, buffer.create(4))
assert(validate(getcoverage(write)[1], {78}, {79}))

return 'OK'
