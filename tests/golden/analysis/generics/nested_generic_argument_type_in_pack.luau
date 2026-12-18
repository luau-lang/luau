type Foo = <B>((B) -> number, B) -> number

local function wrapper<A...>(f: (A...) -> number, ...: A...): number
	return f(...)
end

-- Both occurrences of B in A... must refer to the same instantiation after its frame is popped.
local _good: (Foo, (number) -> number, number) -> number = wrapper
local _bad: (Foo, (number) -> number, string) -> number = wrapper
