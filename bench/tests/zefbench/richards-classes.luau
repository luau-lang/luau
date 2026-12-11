-- --bench-args: --fflags=DebugLuauUserDefinedClasses,DebugLuauUserDefinedClassesRuntime
local function prequire(name) local success, result = pcall(require, name); return success and result end
local bench = script and require(script.Parent.bench_support) or prequire("bench_support") or require("../../bench_support")

-- Richards' benchmark using Luau user-defined classes
-- Derived from C version

local COUNT = 10000*50
local QPKTCOUNT = 1163156
local HOLDCOUNT = 465262
local MAXINT = 32767
local I_IDLE = 1
local I_WORK = 2
local I_HANDLERA = 3
local I_HANDLERB = 4
local I_DEVA = 5
local I_DEVB = 6

local BUFSIZE = 4
local layout = 0
local tracing
local tasktab = {}
local ascii_0 = 48

local tab = {  -- tab[i][j] = xor(i-1, j-1)
  {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, },
  {1, 0, 3, 2, 5, 4, 7, 6, 9, 8, 11, 10, 13, 12, 15, 14, },
  {2, 3, 0, 1, 6, 7, 4, 5, 10, 11, 8, 9, 14, 15, 12, 13, },
  {3, 2, 1, 0, 7, 6, 5, 4, 11, 10, 9, 8, 15, 14, 13, 12, },
  {4, 5, 6, 7, 0, 1, 2, 3, 12, 13, 14, 15, 8, 9, 10, 11, },
  {5, 4, 7, 6, 1, 0, 3, 2, 13, 12, 15, 14, 9, 8, 11, 10, },
  {6, 7, 4, 5, 2, 3, 0, 1, 14, 15, 12, 13, 10, 11, 8, 9, },
  {7, 6, 5, 4, 3, 2, 1, 0, 15, 14, 13, 12, 11, 10, 9, 8, },
  {8, 9, 10, 11, 12, 13, 14, 15, 0, 1, 2, 3, 4, 5, 6, 7, },
  {9, 8, 11, 10, 13, 12, 15, 14, 1, 0, 3, 2, 5, 4, 7, 6, },
  {10, 11, 8, 9, 14, 15, 12, 13, 2, 3, 0, 1, 6, 7, 4, 5, },
  {11, 10, 9, 8, 15, 14, 13, 12, 3, 2, 1, 0, 7, 6, 5, 4, },
  {12, 13, 14, 15, 8, 9, 10, 11, 4, 5, 6, 7, 0, 1, 2, 3, },
  {13, 12, 15, 14, 9, 8, 11, 10, 5, 4, 7, 6, 1, 0, 3, 2, },
  {14, 15, 12, 13, 10, 11, 8, 9, 6, 7, 4, 5, 2, 3, 0, 1, },
  {15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0, },
}

local function bxor (a,b)
  local res, c = 0, 1
  while a > 0 and b > 0 do
    local a2, b2 = a % 16, b % 16
    res = res + tab[a2+1][b2+1]*c
    a = (a-a2)/16
    b = (b-b2)/16
    c = c*16
  end
  res = res + a*c + b*c
  return res
end

local function append(pkt, list)
  pkt.link = nil
  if not list then return pkt end
  local l = list
  while l.link do l = l.link end
  l.link = pkt
  return list
end

class Packet
  public id: number
  public link: Packet?
  public kind: string
  public a1: (number | string)?
  public a2: {string}

  function __init(self, link, id, kind)
    self.id = id
    self.link = link
    self.kind = kind
    self.a1 = nil
    self.a2 = {}
  end
end

local function trace(a)
  layout = layout - 1
  if layout <= 0 then
    io.write("\n")
    layout = 50
  end
  io.write(a)
end

local holdcount = 0
local qpktcount = 0

local suspend_table = {
  run = "wait",
  runpkt = "waitpkt",
  hold = "holdwait",
  holdpkt = "holdwaitpkt"
}

local hold_table = {
  run = "hold",
  runpkt = "holdpkt",
  wait = "holdwait",
  waitpkt = "holdwaitpkt"
}

local release_table = {
  hold = "run",
  holdpkt = "runpkt",
  holdwait = "wait",
  holdwaitpkt = "waitpkt"
}

local queue_table = {
  run = "runpkt",
  hold = "holdpkt",
  wait = "waitpkt",
  holdwait = "holdwaitpkt"
}

local function find_task(id)
  local t = tasktab[id]
  if not t then error("\nBad task id " .. id) end
  return t
end

class QuitTask
  function __init(self)
  end

  function tick(self)
    return nil
  end
end

class Task
  public link: Task?
  public id: number
  public pri: number
  public wkq: Packet?
  public state: string
  public fn
  public v1
  public v2

  function __init(self, id, link, pri, wkq, state, fn, v1, v2)
    self.link = link
    self.id = id
    self.pri = pri
    self.wkq = wkq
    self.state = state
    self.fn = fn
    self.v1 = v1
    self.v2 = v2
    tasktab[id] = self
  end

  function tick(self, pkt)
    return self[self.state](self, pkt)
  end

  function waitpkt(self)
    local pkt = self.wkq
    self.wkq = pkt.link
    self.state = (self.wkq and "runpkt") or "run"
    return self:tick(pkt)
  end

  function run(self, pkt)
    local task = self:fn(pkt)
    return task
  end

  function runpkt(self, pkt)
    local task = self:fn(pkt)
    return task
  end

  function wait(self)
    return self.link
  end

  function hold(self)
    return self.link
  end

  function holdpkt(self)
    return self.link
  end

  function holdwait(self)
    return self.link
  end

  function holdwaitpkt(self)
    return self.link
  end

  function quit(self)
    return nil
  end

  function suspend(self)
    self.state = suspend_table[self.state] or self.state
    return self
  end

  function hold_self(self)
    holdcount = holdcount + 1
    local state = self.state
    self.state = hold_table[state] or state
    return self.link or QuitTask()
  end

  function release(self, id)
    local t = find_task(id)
    local state = t.state
    t.state = release_table[state] or state
    if t.pri > self.pri then
      return t
    else
      return self
    end
  end

  function qpkt(self, pkt)
    local t = find_task(pkt.id)
    qpktcount = qpktcount + 1
    pkt.link = nil
    pkt.id = self.id
    local wkq = t.wkq
    if not wkq then
      t.wkq = pkt
      local state = t.state
      t.state = queue_table[state] or state
      if t.pri > self.pri then return t end
    else
      append(pkt, wkq)
    end
    return self
  end
end

local floor = math.floor

local function fn_idle(self, pkt)
  self.v2 = self.v2 - 1
  if self.v2 == 0 then return self:hold_self() end
  local v1 = self.v1
  if (v1 % 2) == 0 then
    self.v1 = floor(v1 / 2)
    return self:release(I_DEVA)
  else
    self.v1 = bxor(floor(v1 / 2), 0xD008)
    return self:release(I_DEVB)
  end
end

local alphabet = { 'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I',
		   'J', 'K', 'L', 'M', 'N', 'O', 'P', 'Q', 'R',
		   'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z' }

local function fn_work(self, pkt)
  if not pkt then return self:suspend() end
  self.v1 = I_HANDLERA + I_HANDLERB - self.v1
  pkt.id = self.v1
  pkt.a1 = 1
  for i = 1, BUFSIZE do
    local v2 = self.v2 + 1
    if v2 > 26 then v2 = 1 end
    pkt.a2[i] = alphabet[v2]
    self.v2 = v2
  end
  return self:qpkt(pkt)
end

local function fn_handler(self, pkt)
  local v1 = self.v1
  local v2 = self.v2
  if pkt then
    if pkt.kind == "work" then
      if v1 then append(pkt, v1) else
	v1 = append(pkt, v1)
	self.v1 = v1
      end
    else
      if v2 then append(pkt, v2) else
	v2 = append(pkt, v2)
	self.v2 = v2
      end
    end
  end

  if v1 then
    local workpkt = v1
    local count = workpkt.a1
    if count > BUFSIZE then
      self.v1 = workpkt.link
      return self:qpkt(workpkt)
    end

    if v2 then
      local devpkt = v2
      self.v2 = devpkt.link
      devpkt.a1 = workpkt.a2[count]
      workpkt.a1 = count + 1
      return self:qpkt(devpkt)
    end
  end

  return self:suspend()
end

local function fn_dev(self, pkt)
  if not pkt then
    pkt = self.v1
    if not pkt then return self:suspend() end
    self.v1 = nil
    return self:qpkt(pkt)
  else
    self.v1 = pkt
    return self:hold_self()
  end
end

local function runRichards()
  tasktab = {}
  qpktcount = 0
  holdcount = 0
  local wkq
  local idle = Task(I_IDLE, nil, 0, wkq, "run", fn_idle, 1, COUNT)
  wkq = Packet(nil, 0, "work")
  wkq = Packet(wkq, 0, "work")
  local work = Task(I_WORK, idle, 1000, wkq, "waitpkt", fn_work, I_HANDLERA, 0)
  wkq = Packet(nil, I_DEVA, "dev")
  wkq = Packet(wkq, I_DEVA, "dev")
  wkq = Packet(wkq, I_DEVA, "dev")
  local handlera = Task(I_HANDLERA, work,  2000, wkq, "waitpkt", fn_handler, nil, nil)
  wkq = Packet(nil, I_DEVB, "dev")
  wkq = Packet(wkq, I_DEVB, "dev")
  wkq = Packet(wkq, I_DEVB, "dev")
  local handlerb = Task(I_HANDLERB, handlera, 3000, wkq, "waitpkt", fn_handler, nil, nil)
  wkq = nil
  local deva = Task(I_DEVA, handlerb, 4000, wkq, "wait", fn_dev, nil, nil)
  local devb = Task(I_DEVB, deva, 5000, wkq, "wait", fn_dev, nil, nil)
  while devb do
    devb = devb:tick()
  end
  print("queue count = " .. qpktcount)
  print("hold count = " .. holdcount)
  assert(qpktcount == QPKTCOUNT, "Unexpected queue count: " .. qpktcount)
  assert(holdcount == HOLDCOUNT, "Unexpected hold count: " .. holdcount)
  print("SUCCESS")
end


bench.runCode(runRichards, "richards classes")
