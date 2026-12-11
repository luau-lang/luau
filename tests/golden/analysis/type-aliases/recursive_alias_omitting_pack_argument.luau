type T<A, E...> = { m: () -> T<A>, n: () -> T<A> }
local x: T<number> = (nil :: any)
local _y: string = x.m().n()
