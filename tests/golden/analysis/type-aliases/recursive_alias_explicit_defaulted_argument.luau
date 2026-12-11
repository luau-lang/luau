type T<A, B = A> = { x: T<A, number>, b: B }
local v: T<string> = (nil :: any)
local _n: number = v.x.b
