// The CPU supplies gravity-packed columns and shared line / position tables.
struct Leaf {
    columns: array<u32, 7>,
    player: u32,
}

@group(0) @binding(0) var<storage, read> leaves: array<Leaf>;
@group(0) @binding(1) var<storage, read> tables: array<u32>;
@group(0) @binding(2) var<storage, read_write> totals: array<vec4<u32>>;
@group(0) @binding(3) var<uniform> leaf_count: u32;

fn piece_at(column: u32, row: u32) -> u32 {
    return (column >> (2u * row)) & 3u;
}

fn line_score(pieces: u32, imminent: bool) -> u32 {
    if pieces == 3u {
        return select(9u, 97u, imminent);
    }
    return select(0u, 3u, pieces == 2u && imminent);
}

fn strategy(odd: u32, even: u32, standard: u32) -> u32 {
    if odd > even + 3u {
        return odd;
    }
    if even > odd + 3u {
        return even;
    }
    return standard;
}

@compute @workgroup_size(64)
fn evaluate(@builtin(global_invocation_id) id: vec3<u32>) {
    let index = id.x;
    if index >= leaf_count {
        return;
    }
    let columns = leaves[index].columns;

    var line_points = vec2<u32>(0u);
    for (var start = 0u; start < 276u; start += 4u) {
        var pieces = vec2<u32>(0u);
        var imminent = false;
        for (var i = start; i < start + 4u; i++) {
            let cell = tables[i];
            let column = columns[cell / 6u];
            let row = cell % 6u;
            let piece = piece_at(column, row);
            pieces += vec2<u32>(u32(piece == 1u), u32(piece == 2u));
            imminent = imminent || row == (column >> 12u);
        }
        if pieces.y == 0u {
            line_points.x += line_score(pieces.x, imminent);
        }
        if pieces.x == 0u {
            line_points.y += line_score(pieces.y, imminent);
        }
    }

    var odd = vec2<u32>(0u);
    var even = vec2<u32>(0u);
    var standard = vec2<u32>(0u);
    for (var col = 0u; col < 7u; col++) {
        let column = columns[col];
        for (var row = 0u; row < (column >> 12u); row++) {
            let side = piece_at(column, row) - 1u;
            let parity = (col + row) % 2u;
            odd[side] += parity;
            even[side] += 1u - parity;
            standard[side] += tables[276u + col * 6u + row];
        }
    }
    totals[index] = vec4<u32>(line_points,
        strategy(odd.x, even.x, standard.x),
        strategy(odd.y, even.y, standard.y));
}
