type T<A, B = A> = { x: T<A>, b: B }
local v: T<number> = (nil :: any)
local _n: number = v.x.b
