
local Gid = {}

function Gid.parse(gid, orientation)
    local tile, hori, vert, r1, r2 = gid, false, false, false, false
    if tile >= 0x080000000 then
        hori = true
        tile = tile - 0x080000000
    end
    if tile >= 0x040000000 then
        vert = true
        tile = tile - 0x040000000
    end
    if tile >= 0x020000000 then
        r1 = true
        tile = tile - 0x020000000
    end
    if tile >= 0x010000000 then
        r2 = true
        tile = tile - 0x010000000
    end
    local rot = 0
    if orientation == "hexagonal" then
        if r1 then rot = rot + math.pi/3 end
        if r2 then rot = rot + math.pi*2/3 end
    else
        if r1 then rot = rot + math.pi end
    end
    return tile, hori, vert, rot
end

function Gid.decode(data, encoding, compression)
    if encoding == "lua" then
        return data
    end

    if encoding == "base64" then
        data = love.data.decode("data", encoding, data)
        if compression then
            data = love.data.decompress("data", compression, data)
        end
    end

    local gids = {}
    local i, n = 1, data:getSize()
    while i <= n do
        gids[#gids + 1], i = love.data.unpack("I4", data, i)
    end
    return gids
end

return Gid