local tiled = require "tiled"
-- pico8

sqrt = math.sqrt
abs = math.abs
min, max = math.min, math.max
flr, ceil = math.floor, math.ceil

love.graphics.setNewFont(8)

local MAP
local MAPLAYER
local TILES
local TILESET

local DATA = {}
for i = 0, 63 do
    DATA[i] = 0
end

function mid(...)
    local t = {...}
    table.sort(t)
    return t[ceil(#t/2)]
end

function add(t, v, i)
    return i and table.insert(t, i, v) or table.insert(t, v)
end

function rnd(i)
    return math.random()*(i or 1)
end

function all(t)
    local i = 0
    return function()
        i = i + 1
        return t[i]
    end
end

function cartdata(...) end --print("cartdata NYI") end
function dget(i) return DATA[i] end
function dset(i, v) DATA[i] = v end
function pal(...) end --print("pal NYI") end
function palt(...) end --print("palt NYI") end
function pset(...) end --print("pset NYI") end
function mget(x, y) return tiled.renderer.query.chunk.gid(MAPLAYER, x, y) - 1 end
function mset(x, y, t) tiled.renderer.edit.chunk.gid(MAPLAYER, x, y, t+1) end
function fget(t, f)
    if type(t) == "number" then t = TILES[t] end
    local flags = t and t.properties and t.properties.flags
    if type(flags) ~= "number" then flags = 0 end
    if f then
        return bit.band(flags, bit.lshift(1, f)) ~= 0
    end
    return flags
end

local MUS = nil ---@type love.Source?

---@param mus love.Source
function music(mus)
    if MUS then
        MUS:stop()
    end
    if mus ~= -1 then
        mus:play()
        MUS = mus
    else
        MUS = nil
    end
end

---@param snd love.Source
function sfx(snd)
    if snd == -1 then
        for _, s in pairs(snds) do
            s:stop()
        end
    else
        snd:play()
    end
end

local spr_quad = love.graphics.newQuad(0, 0, 1, 1, 1, 1)
function spr(n, x, y, w, h, flipx, flipy)
    local sx = (n % 16)*8
    local sy = flr(n/16)*8
    x = x or 0
    y = y or 0
    w, h = (w or 1)*8, (h or 1)*8
    spr_quad:setViewport(sx, sy, w, h,
        TILESET.imagewidth, TILESET.imageheight)
    love.graphics.draw(TILESET.image, spr_quad,
        x+w/2, y+h/2,
        0, flipx and -1 or 1, flipy and -1 or 1,
        w/2, h/2)
end
function sspr(sx, sy, sw, sh, dx, dy, dw, dh, flipx, flipy)
    dw = dw or sw
    dh = dh or sh
    spr_quad:setViewport(sx, sy, sw, sh,
        TILESET.imagewidth, TILESET.imageheight)
    local scalex = (flipx and -1 or 1) * dw/sw
    local scaley = (flipy and -1 or 1) * dh/sh
    love.graphics.draw(TILESET.image, spr_quad,
        dx+(dw/2), dy+(dh/2),
        0, scalex, scaley,
        sw/2, sh/2)
end

function fillp() end
function rectfill(x, y, x2, y2, c)
    love.graphics.rectangle("fill", x, y, x2-x, y2-y)
end
function circfill(x, y, r, c)
    love.graphics.circle("fill", x, y, r or 4)
end
function circ(x, y, r, c)
    love.graphics.circle("line", x, y, r or 4)
end
function map(sx, sy, dx, dy, sw, sh, layer)
    love.graphics.push()
    love.graphics.translate(dx, dy)
    tiled.renderer.draw.chunkRect(MAPLAYER, sx, sy, sx+sw-1, sy+sh-1)
    love.graphics.pop()
end
function oval(x0, y0, x1, y1, c)
    local halfw, halfh = (x1-x0)/2, (y1-y0)/2
    love.graphics.ellipse("line", x0+halfw, y0+halfh, halfw, halfh)
end
function cls() love.graphics.clear() end

local camx, camy = 0, 0
function camera(x, y)
    x = x or 0
    y = y or 0
    love.graphics.translate(camx-x, camy-y)
    camx, camy = x, y
end

function poke(...) end --print("poke NYI") end
function reload()
    MAP = tiled.load.map("map.lua", {})
    MAPLAYER = MAP.layers[1]
    TILES = tiled.index.mapTiles(MAP, "id")
    TILESET = MAP.tilesets[1]
    tiled.renderer.init.map(MAP)
end
function txt(s, x, y, c)
    love.graphics.print(s, x, y)
end

⬅️ = "left"
➡️ = "right"
⬆️ = "up"
⬇️ = "down"
🅾️ = "z"
❎ = "x"

local btnspressed = {
    left = 0,
    right = 0,
    up = 0,
    down = 0,
    z = 0,
    x = 0
}

function btn(k)
    if k then
        return love.keyboard.isDown(k)
    end
    return
        (btn(⬅️) and 1 or 0) +
        (btn(➡️) and 2 or 0) +
        (btn(⬆️) and 4 or 0) +
        (btn(⬇️) and 8 or 0) +
        (btn(🅾️) and 16 or 0) +
        (btn(❎) and 32 or 0)
end

function btnp(k)
    if k then
        local t = btnspressed[k] or 0
        return t == 1
    end

    return
        (btnp(⬅️) and 1 or 0) +
        (btnp(➡️) and 2 or 0) +
        (btnp(⬆️) and 4 or 0) +
        (btnp(⬇️) and 8 or 0) +
        (btnp(🅾️) and 16 or 0) +
        (btnp(❎) and 32 or 0)
end

local updatetimer = 0
local updateperiod = 1/60

function _init() end
function _update60() end
function _draw() end

local canvas

local pico8 = {
    load = function ()
        love.graphics.setDefaultFilter("nearest", "nearest")
        canvas = love.graphics.newCanvas(128, 128)
        reload()
        _init()
    end,

    keypressed = function(k)
        if btnspressed[k] then
            btnspressed[k] = 1
        end
    end,

    keyreleased = function(k)
        if btnspressed[k] then
            btnspressed[k] = 0
        end
    end,

    update = function(dt)
        updatetimer = updatetimer + dt
        while updatetimer >= updateperiod do
            updatetimer = updatetimer - updateperiod

            if _update60 then _update60() end

            for k in pairs(btnspressed) do
                btnspressed[k] = 0
            end
        end
    end,

    draw = function()
        if _draw then
            love.graphics.setCanvas(canvas)
            love.graphics.clear()
            _draw()
            love.graphics.setCanvas()
        end
        local w, h = love.graphics.getDimensions()
        local halfw, halfh = w/2, h/2
        local scale = min(w/128, h/128)
        love.graphics.origin()
        love.graphics.draw(canvas, halfw, halfh, 0, scale, scale, 64, 64)
    end
}

return pico8