local Gid = require "tiled.Gid"
local hasaseprite, aseprite = pcall(require, "aseprite")
local animate               = require("tiled.renderer.animate")
local edit                  = require("tiled.renderer.edit")
local draw                  = require("tiled.renderer.draw")
local query                 = require("tiled.renderer.query")
local init = {}

local renderer = {
    animate = animate,
    edit = edit,
    draw = draw,
    init = init,
    query = query
}

function init.chunk(chunk, encoding, compression, map)
    local gids = Gid.decode(chunk.data, encoding, compression)
    local tiles = {}
    chunk.gids = gids
    chunk.tiles = tiles
    chunk.cellwidth = map.tilewidth
    chunk.cellheight = map.tileheight
    chunk.orientation = map.orientation
    chunk.maptiles = map.tiles
    chunk.animatedtiles = {}
    local i = 1
    for y = 0, chunk.height-1 do
        for x = 0, chunk.width-1 do
            edit.chunk.gid(chunk, x, y, gids[i])
            i = i + 1
        end
    end
end

function init.layer(layer, map)
    if layer.type == "group" then
        for _, l in ipairs(layer.layers) do
            init.layer(l, map)
        end
    elseif layer.type == "objectgroup" then
        for _, object in ipairs(layer.objects) do
            init.object(object, map)
        end
    elseif layer.type == "tilelayer" then
        local compression, encoding = layer.compression, layer.encoding
        if layer.chunks then
            for _, chunk in ipairs(layer.chunks) do
                init.chunk(chunk, encoding, compression, map)
            end
        else
            init.chunk(layer, encoding, compression, map)
        end
    end
end

function init.tileset(tileset)
    if #tileset > 0 then return end

    local ObjectPivots = {
        topleft     = {0.0, 0.0},
        top         = {0.5, 0.0},
        topright    = {1.0, 0.0},
        left        = {0.0, 0.5},
        center      = {0.5, 0.5},
        right       = {1.0, 0.5},
        bottomleft  = {0.0, 1.0},
        bottom      = {0.5, 1.0},
        bottomright = {1.0, 1.0},
        unspecified  = {0.0, 1.0},
    }

    local iw, ih = tileset.imagewidth, tileset.imageheight
    local tw, th = tileset.tilewidth, tileset.tileheight
    local n = tileset.tilecount
    local cols = tileset.columns
    local rows = math.floor(n / cols)
    local margin = tileset.margin
    local spacing = tileset.spacing
    local dx = tw + spacing
    local dy = th + spacing
    local x2 = margin + dx*(cols-1)
    local y2 = margin + dy*(rows-1)
    local objectalignment = tileset.objectalignment or "unspecified"
    local objectpivot = ObjectPivots[objectalignment]
    local pivotx = objectpivot[1]*tw
    local pivoty = objectpivot[2]*th
    local offsetx = tileset.tileoffset.x
    local offsety = tileset.tileoffset.y
    local image = tileset.image
    local imagetype = tileset.imagetype
    if imagetype == "aseprite" then
        assert(hasaseprite, aseprite)
        aseprite.prepareDraw(tileset.image)
    end

    for y = margin, y2, dy do
        for x = margin, x2, dx do
            tileset[#tileset+1] = {
                tileset = tileset,
                image = image,
                imagetype = imagetype,
                width = tw,
                height = th,
                quad = love.graphics.newQuad(x, y, tw, th, iw, ih),
                pivotx = pivotx,
                pivoty = pivoty,
                offsetx = offsetx,
                offsety = offsety,
                objectoffsetx = offsetx - pivotx,
                objectoffsety = offsety - pivoty
            }
        end
    end

    for _, tiledata in ipairs(tileset.tiles) do
        local tile = tileset[tiledata.id + 1]
        for k, v in pairs(tiledata) do
            tile[k] = v
        end
        if tile.animation then
            for _, f in ipairs(tile.animation) do
                f.tile = tileset[f.tileid + 1]
            end
        end
    end
end

function init.object(object, map)
    object.rotation = math.rad(object.rotation)
    if object.gid then
        object.maptiles = map.tiles
        object.maporientation = map.orientation
        edit.object.gid(object, object.gid)
        return
    end
    local polypoints = object.polygon or object.polyline
    if polypoints then
        local points = {}
        object.points = points
        for _, polypoint in ipairs(polypoints) do
            points[#points+1] = polypoint.x
            points[#points+1] = polypoint.y
        end
        if object.shape == "polygon" then
            local ok, triangles = pcall(love.math.triangulate, points)
            if ok then
                local trilist = {}
                object.triangles = trilist
                for _, triangle in ipairs(triangles) do
                    for i = 1, #triangle do
                        trilist[#trilist+1] = triangle[i]
                    end
                end
            else
                print("object", object.id, triangles)
            end
            points[#points+1] = points[1]
            points[#points+1] = points[2]
        end
    end
end

function init.map(map)
    local maptiles = {}
    for _, tileset in ipairs(map.tilesets) do
        init.tileset(tileset)
        for i = 1, #tileset do
            maptiles[#maptiles+1] = tileset[i]
        end
    end

    map.tiles = maptiles

    for _, layer in ipairs(map.layers) do
        init.layer(layer, map)
    end
end

return renderer