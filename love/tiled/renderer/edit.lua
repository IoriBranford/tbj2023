local animate = require "tiled.renderer.animate"
local Gid     = require "tiled.Gid"

local edit = {
    chunk = {},
    object = {}
}

function edit.chunk.gid(chunk, x, y, gid)
    chunk.gids[y*chunk.width + x + 1] = gid
    local tn, fx, fy, rot = Gid.parse(gid, chunk.maporientation)
    edit.chunk.tileN(chunk, x, y, tn, fx, fy, rot)
end

function edit.chunk.tileN(chunk, x, y, tn, fx, fy, rot)
    local tile = chunk.maptiles[tn] or false
    edit.chunk.tile(chunk, x, y, tile, fx, fy, rot)
end

function edit.chunk.tile(chunk, x, y, tile, fx, fy, rot)
    local i = (y*chunk.width + x + 1)
    local ti = 4 * i

    local tiles = chunk.tiles
    tiles[ti-3] = tile or false
    tiles[ti-2] = fx and -1 or 1
    tiles[ti-1] = fy and -1 or 1
    tiles[ti] = rot
    animate.initChunkTile(chunk, x, y)
end

function edit.object.gid(object, gid)
    object.gid = gid
    local tn, fx, fy, rot = Gid.parse(gid, object.maporientation)
    edit.object.tileN(object, tn, fx, fy, rot)
end

function edit.object.tileN(object, tn, fx, fy, rot)
    edit.object.tile(object, object.maptiles[tn], fx, fy, rot)
end

function edit.object.tile(object, tile, fx, fy, rot)
    object.tile = tile
    object.tileflipx = fx and -1 or 1
    object.tileflipy = fy and -1 or 1
    object.tilerotation = rot
    animate.initObject(object)
end

return edit