local query = {
    chunk = {}
}

function query.chunk.gid(chunk, x, y)
    return chunk.gids[y*chunk.width + x + 1]
end

return query