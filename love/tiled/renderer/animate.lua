local animate = {}

function animate.getAnimationFrameTile(animation, f)
    if animation then
        local frame = animation[f or 1]
        if frame then
            return frame.tile
        end
    end
end

function animate.updateAnimationFrame(animation, f, time, loopstart, loopend)
    local frame = animation[f]
    while frame and time >= frame.duration do
        time = time - frame.duration
        loopend = loopend or #animation
        if f == loopend then
            loopstart = loopstart or 1
            if f == loopstart then
                break
            end
            f = loopstart
        else
            f = f + 1
        end
        frame = animation[f]
    end
    return f, time
end

function animate.group(layer, dt)
    for _, l in ipairs(layer.layers) do
        animate.layer(l, dt)
    end
end

function animate.objectgroup(layer, dt)
    for _, o in ipairs(layer.objects) do
        local animation = o.tile and o.tile.animation
        if animation then
            local f, t = o.animationframe, o.animationtime
            o.animationframe, o.animationtime
                = animate.updateAnimationFrame(animation, f, t+dt)
        end
    end
end

function animate.chunk(chunk, dt)
    local tiles = chunk.tiles
    local animatedtiles = chunk.animatedtiles
    for ai, t in pairs(animatedtiles) do
        if ai % 2 == 0 then
            local f = animatedtiles[ai-1]
            local ti = ai * 4 / 2
            local tile = tiles[ti-3]
            local animation = tile and tile.animation
            if animation then
                animatedtiles[ai-1], animatedtiles[ai] =
                    animate.updateAnimationFrame(animation, f, t+dt)
            end
        end
    end
end

function animate.tilelayer(layer, dt)
    if layer.chunks then
        for _, chunk in ipairs(layer.chunks) do
            animate.chunk(chunk, dt)
        end
    else
        animate.chunk(layer, dt)
    end
end

function animate.layer(layer, dt)
    local f = animate[layer.type]
    if f then
        f(layer, dt)
    end
end

function animate.map(map, dt)
    for _, layer in ipairs(map.layers) do
        animate.layer(layer, dt)
    end
end

function animate.initObject(object)
    if object.tile and object.tile.animation then
        object.animationframe = 1
        object.animationtime = 0
    end
end

function animate.initChunkTile(chunk, x, y)
    local i = (y*chunk.width + x + 1)
    local ti = 4 * i
    local tile = chunk.tiles[ti-3]
    local animation = tile and tile.animation
    local ai = 2 * i
    if animation then
        chunk.animatedtiles[ai-1] = 1
        chunk.animatedtiles[ai] = 0
    else
        chunk.animatedtiles[ai-1] = nil
        chunk.animatedtiles[ai] = nil
    end
end

function animate.initChunk(chunk)
    chunk.animatedtiles = {}
    for y = 0, chunk.height-1 do
        for x = 0, chunk.width-1 do
            animate.initChunkTile(chunk, x, y)
        end
    end
end

return animate