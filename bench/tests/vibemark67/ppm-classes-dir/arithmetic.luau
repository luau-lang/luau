-- Arithmetic coder for PPM compression

local PRECISION = 30
local TOP_VALUE = bit32.lshift(1, PRECISION) - 1
local FIRST_QUARTER = bit32.lshift(1, PRECISION - 2)
local HALF = bit32.lshift(1, PRECISION - 1)
local THIRD_QUARTER = FIRST_QUARTER + HALF

-- `self` is unannotated because a class type is not in scope before its declaration.
local function encoderOutputBit(self, bit: number)
    self.bitBuf = bit32.bor(self.bitBuf, bit32.lshift(bit, self.bitCount))
    self.bitCount += 1
    if self.bitCount == 8 then
        table.insert(self.output, self.bitBuf)
        self.bitBuf = 0
        self.bitCount = 0
    end
end

local class Encoder
    public low: number
    public high: number
    public pending: number
    public output: {number}
    public bitBuf: number
    public bitCount: number

    function __init(self)
        self.low = 0
        self.high = TOP_VALUE
        self.pending = 0
        self.output = {}
        self.bitBuf = 0
        self.bitCount = 0
    end

    function encode(self, cumLow: number, cumHigh: number, total: number)
        local range = self.high - self.low + 1
        self.high = self.low + math.floor(range * cumHigh / total) - 1
        self.low = self.low + math.floor(range * cumLow / total)

        while true do
            if self.high < HALF then
                encoderOutputBit(self, 0)
                for i = 1, self.pending do
                    encoderOutputBit(self, 1)
                end
                self.pending = 0
            elseif self.low >= HALF then
                encoderOutputBit(self, 1)
                for i = 1, self.pending do
                    encoderOutputBit(self, 0)
                end
                self.pending = 0
                self.low -= HALF
                self.high -= HALF
            elseif self.low >= FIRST_QUARTER and self.high < THIRD_QUARTER then
                self.pending += 1
                self.low -= FIRST_QUARTER
                self.high -= FIRST_QUARTER
            else
                break
            end
            self.low = bit32.band(self.low * 2, TOP_VALUE)
            self.high = bit32.band(self.high * 2 + 1, TOP_VALUE)
        end
    end

    function finish(self)
        self.pending += 1
        if self.low < FIRST_QUARTER then
            encoderOutputBit(self, 0)
            for i = 1, self.pending do
                encoderOutputBit(self, 1)
            end
        else
            encoderOutputBit(self, 1)
            for i = 1, self.pending do
                encoderOutputBit(self, 0)
            end
        end
        if self.bitCount > 0 then
            table.insert(self.output, self.bitBuf)
        end
    end

    function getBytes(self): {number}
        return self.output
    end
end

local class Decoder
    public low: number
    public high: number
    public value: number
    public input: {number}
    public bytePos: number
    public bitPos: number

    function __init(self, data: {number})
        self.low = 0
        self.high = TOP_VALUE
        self.value = 0
        self.input = data
        self.bytePos = 1
        self.bitPos = 0
        for i = 1, PRECISION do
            self.value = bit32.band(self.value * 2 + self:readBit(), TOP_VALUE)
        end
    end

    function readBit(self): number
        if self.bytePos > #self.input then return 0 end
        local bit = bit32.band(bit32.rshift(self.input[self.bytePos], self.bitPos), 1)
        self.bitPos += 1
        if self.bitPos == 8 then
            self.bitPos = 0
            self.bytePos += 1
        end
        return bit
    end

    function getTarget(self, total: number): number
        local range = self.high - self.low + 1
        local offset = self.value - self.low
        return math.floor(((offset + 1) * total - 1) / range)
    end

    function decode(self, cumLow: number, cumHigh: number, total: number)
        local range = self.high - self.low + 1
        self.high = self.low + math.floor(range * cumHigh / total) - 1
        self.low = self.low + math.floor(range * cumLow / total)

        while true do
            if self.high < HALF then
                -- nothing
            elseif self.low >= HALF then
                self.value -= HALF
                self.low -= HALF
                self.high -= HALF
            elseif self.low >= FIRST_QUARTER and self.high < THIRD_QUARTER then
                self.value -= FIRST_QUARTER
                self.low -= FIRST_QUARTER
                self.high -= FIRST_QUARTER
            else
                break
            end
            self.low = bit32.band(self.low * 2, TOP_VALUE)
            self.high = bit32.band(self.high * 2 + 1, TOP_VALUE)
            self.value = bit32.band(self.value * 2 + self:readBit(), TOP_VALUE)
        end
    end
end

return {
    Encoder = Encoder,
    Decoder = Decoder,
}
