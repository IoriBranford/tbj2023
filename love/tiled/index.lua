local index = {}

---@alias tiled.IndexKey string|number|table
---@alias tiled.Index<T> {[tiled.IndexKey]: T}
---@alias tiled.IndexKeyFunc<T> fun(e: T, a: T[], i: integer):tiled.IndexKey

---@generic T
---@param key tiled.IndexKey|tiled.IndexKeyFunc<T>
---@return tiled.IndexKeyFunc<T>
local function keyFunction(key)
    local t = type(key)
    if t == "function" then
        return key
    end
    if t == "string" or t == "number" then
        return function(e, _, _)
            return e[key]
        end
    end
    error("invalid key, must be function or string or number")
end

---@generic T
---@param a T[]
---@param key tiled.IndexKey|tiled.IndexKeyFunc<T>
---@param idx tiled.Index<T>?
---@return tiled.Index<T>
function index.array(a, key, idx)
    idx = idx or {}
    key = keyFunction(key)
    for i, e in ipairs(a) do
        local k = key(e, a, i)
        idx[k] = e
    end
    return idx
end

---@param layer tiled.Layer
---@param key tiled.IndexKey|tiled.IndexKeyFunc<tiled.Object>
---@param idx tiled.Index<tiled.Object>?
---@param maxdepth integer?
---@param depth integer?
---@return tiled.Index<tiled.Object>
function index.layerObjects(layer, key, idx, maxdepth, depth)
    key = keyFunction(key)
    idx = idx or {}

    ---@cast layer tiled.ObjectGroup
    if layer.objects then
        return index.array(layer.objects, key, idx)
    end

    if maxdepth then
        depth = depth or 1
        if depth >= maxdepth then
            return idx
        end
        depth = depth + 1
    end

    ---@cast layer tiled.LayerGroup
    if layer.layers then
        for _, l in ipairs(layer.layers) do
            index.layerObjects(l, key, idx, maxdepth, depth)
        end
    end
    return idx
end

---@param map tiled.Map
---@param key tiled.IndexKey|tiled.IndexKeyFunc<tiled.Object>
---@param idx tiled.Index<tiled.Object>?
---@param maxdepth integer?
---@return tiled.Index<tiled.Object>
function index.mapObjects(map, key, idx, maxdepth)
    key = keyFunction(key)
    idx = idx or {}
    for _, layer in ipairs(map.layers) do
        index.layerObjects(layer, key, idx, maxdepth)
    end
    return idx
end

---@param layers tiled.Layer[]
---@param key tiled.IndexKey|tiled.IndexKeyFunc<tiled.Layer>
---@param idx tiled.Index<tiled.Layer>?
---@param maxdepth integer?
---@param depth integer?
---@return tiled.Index<tiled.Layer>
function index.layers(layers, key, idx, maxdepth, depth)
    idx = idx or {}
    key = keyFunction(key)
    index.array(layers, key, idx)

    if maxdepth then
        depth = depth or 1
        if depth >= maxdepth then
            return idx
        end
        depth = depth + 1
    end

    for _, layer in ipairs(layers) do
        ---@cast layer tiled.LayerGroup
        if layer.layers then
            index.layers(layer.layers, key, idx, maxdepth, depth)
        end
    end

    return idx
end

---@param map tiled.Map
---@param key tiled.IndexKey|tiled.IndexKeyFunc<tiled.Layer>
---@param idx tiled.Index<tiled.Layer>?
---@param maxdepth integer?
---@return tiled.Index<tiled.Layer>
function index.mapLayers(map, key, idx, maxdepth)
    return index.layers(map.layers, key, idx, maxdepth)
end

---@param map tiled.Map
---@param key tiled.IndexKey|tiled.IndexKeyFunc<tiled.Tileset>
---@param idx tiled.Index<tiled.Tileset>?
---@return tiled.Index<tiled.Tileset>
function index.mapTiles(map, key, idx)
    idx = idx or {}
    key = keyFunction(key)
    for _, tileset in ipairs(map.tilesets) do
        index.array(tileset.tiles, key, idx)
    end
    return idx
end

return index