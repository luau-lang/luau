type Foo = <B>((B) -> B) -> number

local function wrapper<A>(f: (A) -> number, a: A): number
	return f(a)
end

-- Matching Foo adds A <: (B) -> B before wrapper's second argument constrains A.
local _good: (Foo, (number) -> number) -> number = wrapper
local _bad: (Foo, (number) -> string) -> number = wrapper
