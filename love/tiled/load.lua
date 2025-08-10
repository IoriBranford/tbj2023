local pathlite = require "tiled.pathlite"
local hasaseprite, aseprite = pcall(require, "aseprite")

local load = {}

load.image = love.graphics.newImage
load.aseprite = hasaseprite and aseprite.load
load.font = love.graphics.newFont

function load.map(path, cache)
    local map = love.filesystem.load(path)()
    map.directory = pathlite.normdir(path)
    if cache then
        cache = load.mapImages(map, cache)
    end
    return map, cache
end

local function cacheImage(cache, dir, file)
    local path = pathlite.normjoin(dir, file)
    local image = cache[path]
    if not image then
        local ok
        local ext = pathlite.extension(path)
        if ext == ".ase" or ext == ".aseprite" then
            assert(hasaseprite, aseprite)
            ok, image = pcall(load.aseprite, path)
        else
            ok, image = pcall(load.image, path)
        end
        if ok then
        else
            print(image)
            image = nil
        end
        cache[path] = image
    end
    return image, path
end

local function loadTTF(dir, fullname, size)
    local path = pathlite.normjoin(dir, fullname..".ttf")
    return pcall(load.font, path, size)
end

local function loadOTF(dir, fullname, size)
    local path = pathlite.normjoin(dir, fullname..".otf")
    return pcall(load.font, path, size)
end

local function loadBMFont(dir, id)
    local path = pathlite.normjoin(dir, id..".fnt")
    return pcall(load.font, path)
end

local function cacheFont(cache, dir, family, size, b, i, u, ext)
    local fullname = string.format("%s%s%s%s",
        family,
        b and " Bold" or "",
        i and " Italic" or "",
        u and " Underlined" or "")
    local id = string.format("%s %d", fullname, size)
    local font = cache[id]
    if not font then
        local ok
        if ext == ".fnt" then
            ok, font = loadBMFont(dir, id)
            if not ok then
                print(font)
                ok, font = loadOTF(dir, fullname, size)
            end
            if not ok then
                print(font)
                ok, font = loadTTF(dir, fullname, size)
            end
        elseif ext == ".otf" then
            ok, font = loadOTF(dir, fullname, size)
            if not ok then
                print(font)
                ok, font = loadTTF(dir, fullname, size)
            end
            if not ok then
                print(font)
                ok, font = loadBMFont(dir, id)
            end
        else
            ok, font = loadTTF(dir, fullname, size)
            if not ok then
                print(font)
                ok, font = loadOTF(dir, fullname, size)
            end
            if not ok then
                print(font)
                ok, font = loadBMFont(dir, id)
            end
        end
        if ok then
        else
            print(font)
            font = load.font(size)
        end
        cache[id] = font
    end
    return font, id
end

function load.layerImages(layer, dir, cache)
    if layer.type == "group" then
        for _, l in ipairs(layer.layers) do
            load.layerImages(l, dir, cache)
        end
    elseif layer.type == "imagelayer" then
        layer.image, layer.imagepath =
            cacheImage(cache, dir, layer.image)
    elseif layer.type == "objectgroup" then
        for _, o in ipairs(layer.objects) do
            if o.shape == "text" then
                o.font = cacheFont(cache, dir,
                    o.fontfamily, o.pixelsize or 16,
                    o.bold, o.italic, o.underline)
            end
        end
    end
end

function load.mapImages(map, cache)
    cache = cache or {}
    local dir = map.directory
    for _, tileset in ipairs(map.tilesets) do
        tileset.image, tileset.imagepath =
            cacheImage(cache, dir, tileset.image)

        local ext = pathlite.extension(tileset.imagepath)
        if ext == ".ase" or ext == ".aseprite" then
            tileset.imagetype = "aseprite"
        else
            tileset.imagetype = "image"
        end
    end
    for _, layer in ipairs(map.layers) do
        load.layerImages(layer, dir, cache)
    end
    return cache
end

return load