type Input = { read next: Input, read value: number }
type Rejected = { read next: Rejected, read value: string }
type Wrapped = { read next: Rejected }

local function makeCallback<T>(value: T): (Input) -> (Input, T)
	return function(input: Input): (Input, T)
		return input, value
	end
end

type First = (Input) -> (Rejected, number)
type Second = (Input) -> (Wrapped, string)
type Third = (Input) -> (Input, number)

-- First revisits Input <: Rejected through next before failing on value.
-- If Second reuses that provisional success, it incorrectly wins and binds T
-- to string. Third is the valid arm for a number input.
local _good: (number) -> (First | Second | Third) = makeCallback
