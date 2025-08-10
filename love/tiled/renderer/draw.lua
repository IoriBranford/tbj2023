local hasaseprite, aseprite = pcall(require, "aseprite")
local animate               = require("tiled.renderer.animate")

local draw = {}

function draw.object(object)
    if not object.visible then return end

    love.graphics.push()
    love.graphics.translate(object.x, object.y)
    love.graphics.rotate(object.rotation)

    if object.tile then
        local tile = object.tile
        love.graphics.rotate(object.tilerotation)
        love.graphics.translate(tile.objectoffsetx, tile.objectoffsety)
        if tile.image then
            local sx = object.width/tile.width
            local sy = object.height/tile.height
            love.graphics.scale(
                object.tileflipx * sx,
                object.tileflipy * sy)
            if tile.imagetype == "aseprite" then
                assert(hasaseprite, aseprite)
                aseprite.draw(tile.image, 1)
            else
                tile = animate.getAnimationFrameTile(
                    tile.animation,
                    object.animationframe) or tile
                love.graphics.draw(tile.image, tile.quad)
            end
        else
            love.graphics.rectangle("line", 0, 0, object.width, object.height)
        end
    elseif object.text then
        love.graphics.setFont(object.font)
        local width = object.wrap and object.width or 0x10000000
        love.graphics.printf(object.text, 0, 0, width, object.halign or "left")
    else
        if object.points then
            local triangles = object.triangles
            if triangles then
                local r, g, b, a = love.graphics.getColor()
                love.graphics.setColor(r, g, b, a/2)
                for i = 6, #triangles, 6 do
                    love.graphics.polygon("fill",
                        triangles[i-5], triangles[i-4], triangles[i-3],
                        triangles[i-2], triangles[i-1], triangles[i])
                end
                love.graphics.setColor(r, g, b, a)
            end
            love.graphics.line(object.points)
        elseif object.shape == "ellipse" then
            local halfw = object.width/2
            local halfh = object.height/2

            local r, g, b, a = love.graphics.getColor()
            love.graphics.setColor(r, g, b, a/2)
            love.graphics.ellipse("fill",
                halfw, halfh, halfw, halfh)
            love.graphics.setColor(r, g, b, a)
            love.graphics.ellipse("line",
                halfw, halfh, halfw, halfh)
        elseif object.shape == "rectangle" then
            local r, g, b, a = love.graphics.getColor()
            love.graphics.setColor(r, g, b, a/2)
            love.graphics.rectangle("fill",
                0, 0, object.width, object.height)
            love.graphics.setColor(r, g, b, a)
            love.graphics.rectangle("line",
                0, 0, object.width, object.height)
        else
            love.graphics.circle("fill", 0, 0, 1)
        end
    end
    love.graphics.pop()
end

function draw.chunk(chunk, c0, r0, c1, r1)
    local cellw = chunk.cellwidth
    local cellh = chunk.cellheight

    c0 = c0 and math.max(0, c0) or 0
    r0 = r0 and math.max(0, r0) or 0

    love.graphics.push()
    love.graphics.translate(
        (chunk.x+c0)*cellw,
        (chunk.y+r0)*cellh)
    draw.chunkRect(chunk, c0, r0, c1, r1)
    love.graphics.pop()
end

function draw.chunkRect(chunk, c0, r0, c1, r1)
    local tiles = chunk.tiles
    local animatedtiles = chunk.animatedtiles
    local w = chunk.width
    local h = chunk.height
    local cellw = chunk.cellwidth
    local cellh = chunk.cellheight
    c0 = c0 and math.max(0, c0) or 0
    r0 = r0 and math.max(0, r0) or 0
    c1 = c1 and math.min(c1, w-1) or (w-1)
    r1 = r1 and math.min(r1, h-1) or (h-1)
    local y = cellh
    for r = r0, r1 do
        local i = r*w + c0 + 1
        local x = 0
        for c = c0, c1 do
            local ti = 4*i
            local tile = tiles[ti-3]
            if tile then
                local sx, sy, rot = tiles[ti-2], tiles[ti-1], tiles[ti]
                local halfw, halfh = tile.width/2, tile.height/2
                tile = animate.getAnimationFrameTile(
                    tile.animation,
                    animatedtiles[2*i-1]) or tile
                love.graphics.draw(tile.image, tile.quad,
                    x + halfw + tile.offsetx,
                    y - halfh + tile.offsety,
                    rot, sx, sy,
                    halfw, halfh)
            end
            i = i + 1
            x = x + cellw
        end
        y = y + cellh
    end
end

local drawLayer = {}

function drawLayer.group(layer)
    for _, l in ipairs(layer.layers) do
        draw.layer(l)
    end
end

function drawLayer.tilelayer(layer)
    if layer.chunks then
        for _, chunk in ipairs(layer.chunks) do
            draw.chunk(chunk)
        end
    else
        draw.chunk(layer)
    end
end

function drawLayer.objectgroup(layer)
    for _, object in ipairs(layer.objects) do
        draw.object(object)
    end
end

function drawLayer.imagelayer(layer)
    love.graphics.draw(layer.image)
end

function draw.layer(layer)
    if not layer.visible then return end

    love.graphics.push()
    love.graphics.translate(layer.offsetx, layer.offsety)
    local f = drawLayer[layer.type]
    if f then
        f(layer)
    end
    love.graphics.pop()
end

function draw.map(map)
    local backgroundcolor = map.backgroundcolor
    if backgroundcolor then
        love.graphics.clear(backgroundcolor[1]/256, backgroundcolor[2]/256, backgroundcolor[3]/256, 1)
    end
    for _, layer in ipairs(map.layers) do
        draw.layer(layer)
    end
end


return draw