--!native
local Surface = require("./surface")
local Path = require("./path")
local Matrix = require("./matrix")
local Color = require("./color")
local Paint = require("./paint")
local Rasterizer = require("./rasterizer")
local Blend = require("./blend")
local Stroker = require("./stroker")

local function createState()
    return {
        matrix = Matrix.identity(),
        color = Color.BLACK,
        paint = nil,
        fillRule = "nonzero",
        operator = "src-over",
        opacity = 1,
        lineWidth = 1,
        lineCap = "butt",
        lineJoin = "miter",
        miterLimit = 10,
        dashOffset = 0,
        dashArray = nil,
        clipSpans = nil,
        clipping = false,
    }
end

local function copyState(state)
    local new = {}
    for k, v in pairs(state) do
        new[k] = v
    end
    if state.dashArray then
        local arr = {}
        for i, v in ipairs(state.dashArray) do
            arr[i] = v
        end
        new.dashArray = arr
    end
    return new
end

local class Canvas
    private _surface
    private _path
    private _state
    private _stateStack
    private _clipRect

    function __init(self, surface)
        self._surface = surface
        self._path = Path.create()
        self._state = createState()
        self._stateStack = {}
        self._clipRect = { x = 0, y = 0, w = surface:getWidth(), h = surface:getHeight() }
    end

    function create(surface)
        return Canvas(surface)
    end

    -- State management

    function save(self)
        self._stateStack[#self._stateStack + 1] = copyState(self._state)
    end

    function restore(self)
        local n = #self._stateStack
        if n > 0 then
            self._state = self._stateStack[n]
            self._stateStack[n] = nil
        end
    end

    -- Paint

    function setRgb(self, r, g, b)
        self._state.color = Color.rgba(r, g, b, 1)
        self._state.paint = nil
    end

    function setRgba(self, r, g, b, a)
        self._state.color = Color.rgba(r, g, b, a)
        self._state.paint = nil
    end

    function setColor(self, color)
        self._state.color = color
        self._state.paint = nil
    end

    function setLinearGradient(self, x1, y1, x2, y2, spread, stops, matrix)
        self._state.paint = Paint.linearGradient(x1, y1, x2, y2, spread, stops, matrix)
    end

    function setRadialGradient(self, cx, cy, cr, fx, fy, fr, spread, stops, matrix)
        self._state.paint = Paint.radialGradient(cx, cy, cr, fx, fy, fr, spread, stops, matrix)
    end

    function setPaint(self, paint)
        self._state.paint = paint
    end

    function getPaint(self)
        return self._state.paint, self._state.color
    end

    -- Stroke style

    function setLineWidth(self, width)
        self._state.lineWidth = width
    end

    function getLineWidth(self)
        return self._state.lineWidth
    end

    function setLineCap(self, cap)
        self._state.lineCap = cap
    end

    function getLineCap(self)
        return self._state.lineCap
    end

    function setLineJoin(self, join)
        self._state.lineJoin = join
    end

    function getLineJoin(self)
        return self._state.lineJoin
    end

    function setMiterLimit(self, limit)
        self._state.miterLimit = limit
    end

    function getMiterLimit(self)
        return self._state.miterLimit
    end

    function setDash(self, offset, dashes)
        self._state.dashOffset = offset
        self._state.dashArray = dashes
    end

    function setDashOffset(self, offset)
        self._state.dashOffset = offset
    end

    function getDashOffset(self)
        return self._state.dashOffset
    end

    function setDashArray(self, dashes)
        self._state.dashArray = dashes
    end

    function getDashArray(self)
        return self._state.dashArray
    end

    -- Fill rule & compositing

    function setFillRule(self, rule)
        self._state.fillRule = rule
    end

    function getFillRule(self)
        return self._state.fillRule
    end

    function setOperator(self, op)
        self._state.operator = op
    end

    function getOperator(self)
        return self._state.operator
    end

    function setOpacity(self, opacity)
        self._state.opacity = opacity
    end

    function getOpacity(self)
        return self._state.opacity
    end

    -- Transform

    function translate(self, tx, ty)
        self._state.matrix = Matrix.translate(tx, ty):multiply(self._state.matrix)
    end

    function scale(self, sx, sy)
        self._state.matrix = Matrix.scale(sx, sy):multiply(self._state.matrix)
    end

    function rotate(self, angle)
        self._state.matrix = Matrix.rotate(angle):multiply(self._state.matrix)
    end

    function shear(self, shx, shy)
        self._state.matrix = Matrix.shear(shx, shy):multiply(self._state.matrix)
    end

    function transform(self, matrix)
        self._state.matrix = matrix:multiply(self._state.matrix)
    end

    function setMatrix(self, matrix)
        self._state.matrix = matrix
    end

    function getMatrix(self)
        return self._state.matrix
    end

    function resetMatrix(self)
        self._state.matrix = Matrix.identity()
    end

    function map(self, x, y)
        return self._state.matrix:mapPoint(x, y)
    end

    -- Path building

    function moveTo(self, x, y)
        self._path:moveTo(x, y)
    end

    function lineTo(self, x, y)
        self._path:lineTo(x, y)
    end

    function quadTo(self, x1, y1, x2, y2)
        self._path:quadTo(x1, y1, x2, y2)
    end

    function cubicTo(self, x1, y1, x2, y2, x3, y3)
        self._path:cubicTo(x1, y1, x2, y2, x3, y3)
    end

    function arcTo(self, rx, ry, angle, largeArc, sweep, x, y)
        self._path:arcTo(rx, ry, angle, largeArc, sweep, x, y)
    end

    function rect(self, x, y, w, h)
        self._path:addRect(x, y, w, h)
    end

    function roundRect(self, x, y, w, h, rx, ry)
        self._path:addRoundRect(x, y, w, h, rx, ry)
    end

    function ellipse(self, cx, cy, rx, ry)
        self._path:addEllipse(cx, cy, rx, ry)
    end

    function circle(self, cx, cy, r)
        self._path:addCircle(cx, cy, r)
    end

    function arc(self, cx, cy, r, a0, a1, ccw)
        self._path:addArc(cx, cy, r, a0, a1, ccw)
    end

    function addPath(self, path)
        self._path:addPath(path)
    end

    function newPath(self)
        self._path:reset()
    end

    function closePath(self)
        self._path:close()
    end

    function getCurrentPoint(self)
        return self._path:getCurrentPoint()
    end

    function getPath(self)
        return self._path
    end

    -- Internal rendering helpers

    private function _blendSpans(self, spans)
        local state = self._state
        local opacity = state.opacity

        if state.paint then
            Blend.paintSrcOver(self._surface, spans, state.paint, opacity)
        else
            Blend.solid(self._surface, spans, state.color, opacity, state.operator)
        end
    end

    private function _rasterizeFill(self, path)
        local state = self._state
        local spans = Rasterizer.rasterize(path, state.matrix, self._clipRect, state.fillRule)
        if state.clipping and state.clipSpans then
            spans = Rasterizer.intersectSpans(spans, state.clipSpans)
        end
        return spans
    end

    private function _rasterizeStroke(self, path)
        local state = self._state
        local strokePath = path
        if state.dashArray and #state.dashArray > 0 then
            strokePath = path:cloneDashed(state.dashOffset, state.dashArray)
        end
        local stroked = Stroker.stroke(strokePath, state.lineWidth, state.lineCap, state.lineJoin, state.miterLimit)
        local spans = Rasterizer.rasterize(stroked, state.matrix, self._clipRect, "nonzero")
        if state.clipping and state.clipSpans then
            spans = Rasterizer.intersectSpans(spans, state.clipSpans)
        end
        return spans
    end

    -- Drawing operations

    function fillPreserve(self)
        local spans = self:_rasterizeFill(self._path)
        self:_blendSpans(spans)
    end

    function strokePreserve(self)
        local spans = self:_rasterizeStroke(self._path)
        self:_blendSpans(spans)
    end

    function clipPreserve(self)
        local spans = self:_rasterizeFill(self._path)
        local state = self._state
        if state.clipping and state.clipSpans then
            spans = Rasterizer.intersectSpans(spans, state.clipSpans)
        end
        state.clipSpans = spans
        state.clipping = true
    end

    function fill(self)
        self:fillPreserve()
        self._path:reset()
    end

    function stroke(self)
        self:strokePreserve()
        self._path:reset()
    end

    function clip(self)
        self:clipPreserve()
        self._path:reset()
    end

    function paint(self)
        local state = self._state
        local w = self._surface:getWidth()
        local h = self._surface:getHeight()
        local spans = {}
        for y = 0, h - 1 do
            spans[#spans + 1] = { x = 0, y = y, len = w, coverage = 255 }
        end
        if state.clipping and state.clipSpans then
            spans = Rasterizer.intersectSpans(spans, state.clipSpans)
        end
        self:_blendSpans(spans)
    end

    -- Convenience drawing

    function fillRect(self, x, y, w, h)
        self._path:reset()
        self._path:addRect(x, y, w, h)
        self:fill()
    end

    function strokeRect(self, x, y, w, h)
        self._path:reset()
        self._path:addRect(x, y, w, h)
        self:stroke()
    end

    function clipRect(self, x, y, w, h)
        self._path:reset()
        self._path:addRect(x, y, w, h)
        self:clip()
    end

    function fillPath(self, path)
        self._path:reset()
        self._path:addPath(path)
        self:fill()
    end

    function strokePath(self, path)
        self._path:reset()
        self._path:addPath(path)
        self:stroke()
    end

    function clipPath(self, path)
        self._path:reset()
        self._path:addPath(path)
        self:clip()
    end

    -- Hit testing

    function fillContains(self, x, y)
        local spans = self:_rasterizeFill(self._path)
        local ix = math.floor(x)
        local iy = math.floor(y)
        for _, span in ipairs(spans) do
            if span.y == iy and ix >= span.x and ix < span.x + span.len then
                return true
            end
        end
        return false
    end

    function strokeContains(self, x, y)
        local spans = self:_rasterizeStroke(self._path)
        local ix = math.floor(x)
        local iy = math.floor(y)
        for _, span in ipairs(spans) do
            if span.y == iy and ix >= span.x and ix < span.x + span.len then
                return true
            end
        end
        return false
    end

    -- Extents

    function fillExtents(self)
        local spans = self:_rasterizeFill(self._path)
        if #spans == 0 then
            return { x = 0, y = 0, w = 0, h = 0 }
        end
        local minX, minY = math.huge, spans[1].y
        local maxX, maxY = -math.huge, spans[#spans].y
        for _, s in ipairs(spans) do
            if s.x < minX then
                minX = s.x
            end
            if s.x + s.len > maxX then
                maxX = s.x + s.len
            end
        end
        return { x = minX, y = minY, w = maxX - minX, h = maxY - minY + 1 }
    end

    function strokeExtents(self)
        local spans = self:_rasterizeStroke(self._path)
        if #spans == 0 then
            return { x = 0, y = 0, w = 0, h = 0 }
        end
        local minX, minY = math.huge, spans[1].y
        local maxX, maxY = -math.huge, spans[#spans].y
        for _, s in ipairs(spans) do
            if s.x < minX then
                minX = s.x
            end
            if s.x + s.len > maxX then
                maxX = s.x + s.len
            end
        end
        return { x = minX, y = minY, w = maxX - minX, h = maxY - minY + 1 }
    end

    -- Surface access

    function getSurface(self)
        return self._surface
    end
end

return Canvas
