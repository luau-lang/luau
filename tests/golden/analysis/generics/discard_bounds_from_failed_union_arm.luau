local function makeIdentity<T>(_: T): (T) -> (T, "ok")
	return function(value: T): (T, "ok")
		return value, "ok"
	end
end

type Rejected = (string) -> (string, "bad")
type Accepted = (number) -> (number, "ok")

-- Rejected can constrain T to string before its second return type fails.
-- Only the number bounds from Accepted should survive.
local _good: (number) -> (Rejected | Accepted) = makeIdentity
local _bad: (boolean) -> (Rejected | Accepted) = makeIdentity
