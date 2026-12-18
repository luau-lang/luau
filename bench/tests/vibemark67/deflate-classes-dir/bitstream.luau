-- Bit-level I/O for DEFLATE compression, using Luau user-defined classes

export class BitWriter
    public buffer: {number}
    public bitBuf: number
    public bitCount: number

    function __init(self)
        self.buffer = {}
        self.bitBuf = 0
        self.bitCount = 0
    end

    function writeBits(self, value: number, numBits: number)
        self.bitBuf = bit32.bor(self.bitBuf, bit32.lshift(value, self.bitCount))
        self.bitCount += numBits
        while self.bitCount >= 8 do
            table.insert(self.buffer, bit32.band(self.bitBuf, 0xFF))
            self.bitBuf = bit32.rshift(self.bitBuf, 8)
            self.bitCount -= 8
        end
    end

    function writeByte(self, byte: number)
        self:writeBits(byte, 8)
    end

    function flush(self)
        if self.bitCount > 0 then
            table.insert(self.buffer, bit32.band(self.bitBuf, 0xFF))
            self.bitBuf = 0
            self.bitCount = 0
        end
    end

    function getBytes(self): {number}
        self:flush()
        return self.buffer
    end

    function size(self): number
        return #self.buffer
    end
end

export class BitReader
    public data: {number}
    public pos: number
    public bitBuf: number
    public bitCount: number

    function __init(self, data: {number})
        self.data = data
        self.pos = 1
        self.bitBuf = 0
        self.bitCount = 0
    end

    function readBits(self, numBits: number): number
        while self.bitCount < numBits do
            if self.pos > #self.data then
                self.bitCount += 8
            else
                self.bitBuf = bit32.bor(self.bitBuf, bit32.lshift(self.data[self.pos], self.bitCount))
                self.pos += 1
                self.bitCount += 8
            end
        end
        local value = bit32.band(self.bitBuf, bit32.lshift(1, numBits) - 1)
        self.bitBuf = bit32.rshift(self.bitBuf, numBits)
        self.bitCount -= numBits
        return value
    end

    function readByte(self): number
        return self:readBits(8)
    end
end
