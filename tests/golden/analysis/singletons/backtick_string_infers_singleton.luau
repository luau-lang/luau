local greeting = `hello`
local empty = ``
local quoted = "hello"

local _matching: "hello" = greeting
local _empty: "" = empty
local _mismatch: "goodbye" = greeting
local _mismatchedEmpty: "nonempty" = empty
local _quotedMatching: "hello" = quoted
local _quotedMismatch: "goodbye" = quoted
local _directMismatch: "goodbye" = `hello`
