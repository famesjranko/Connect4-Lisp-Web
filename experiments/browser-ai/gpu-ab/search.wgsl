alias Board = array<u32, 7>;

struct Position {
    columns: Board,
    side: u32,
    played: u32,
    depth: u32,
}

struct Frame {
    alpha: i32,
    beta: i32,
    next: u32,
    column: u32,
    previous_column: u32,
    won: u32,
}

// Kept between dispatches when a root branch runs out of steps.
struct Branch {
    columns: Board,
    level: u32,
    path: array<Frame, 8>,
}

struct Result {
    status: u32,
    evaluations: u32,
    score: i32,
}

@group(0) @binding(0) var<storage, read> position: Position;
@group(0) @binding(1) var<storage, read> tables: array<u32>;
@group(0) @binding(2) var<storage, read_write> branches: array<Branch>;
@group(0) @binding(3) var<storage, read_write> results: array<Result>;

const MOVE_ORDER = array<u32, 7>(3u, 2u, 4u, 1u, 5u, 0u, 6u);
const LINE_CELLS = 276u;
const CELL_LINE_STARTS = 318u;
const CELL_LINE_INDICES = 361u;
const ACTIVE = 1u;
const COMPLETE = 2u;
const FULL = 3u;
const STEPS_PER_DISPATCH = 8192u;

// Scores are signed magnitudes of positive f32 bit patterns. Integer order
// preserves score order, including when a score changes sign in negamax.
const MATE = 0x47435000;
const LIMIT = 0x7fffffff;
const FRACTION_MASK = 0x7fffffu;

fn piece_at(column: u32, row: u32) -> u32 {
    return (column >> (2u * row)) & 3u;
}

fn play(column: u32, side: u32) -> u32 {
    let row = column >> 12u;
    return (column + (1u << 12u)) | (side << (2u * row));
}

fn won_at(columns: ptr<function, Board>, cell: u32, side: u32) -> bool {
    let end = tables[CELL_LINE_STARTS + cell + 1u];
    for (var i = tables[CELL_LINE_STARTS + cell]; i < end; i++) {
        let start = tables[CELL_LINE_INDICES + i];
        var matches = true;
        for (var j = start; j < start + 4u; j++) {
            let index = tables[j];
            if piece_at((*columns)[index / 6u], index % 6u) != side {
                matches = false;
                break;
            }
        }
        if matches {
            return true;
        }
    }
    return false;
}

fn line_score(pieces: u32, playable: bool) -> u32 {
    if pieces == 3u {
        return select(9u, 97u, playable);
    }
    return select(0u, 3u, pieces == 2u && playable);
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

fn round_binary32(whole: u32, fraction: u32) -> vec2<u32> {
    // Fraction units are 2^-23. A whole part below 2 needs no rounding.
    let shift = firstLeadingBit(whole | 1u);
    let step = 1u << shift;
    let offset = fraction & (step - 1u);
    let lower = fraction - offset;
    let up = 2u * offset > step || (2u * offset == step && (lower & step) != 0u);
    let rounded = lower + select(0u, step, up);
    return vec2<u32>(whole + (rounded >> 23u), rounded & FRACTION_MASK);
}

fn encode_magnitude(parts: vec2<u32>) -> i32 {
    if parts.x != 0u {
        let bit = firstLeadingBit(parts.x);
        let fraction = (parts.x << (23u - bit)) | (parts.y >> bit);
        return i32(((bit + 127u) << 23u) | (fraction & FRACTION_MASK));
    }
    if parts.y == 0u {
        return 0;
    }
    let bit = firstLeadingBit(parts.y);
    return i32(((bit + 104u) << 23u) | ((parts.y << (23u - bit)) & FRACTION_MASK));
}

fn score_totals(own: u32, own_strategy: u32, opponent: u32) -> i32 {
    // The f32 defensive weight is 0xf47ae2 * 2^-23. Split the product
    // at 12 bits to fit both partial products in u32 (own <= 69 * 97).
    // Round each CPU operation explicitly so the backend cannot fuse them.
    let high = own * 0xf47u;
    let low = own * 0xae2u + ((high & 0x7ffu) << 12u);
    let weighted = round_binary32((high >> 11u) + (low >> 23u), low & FRACTION_MASK);
    let total = round_binary32(weighted.x + own_strategy, weighted.y);
    if total.x >= opponent {
        return encode_magnitude(round_binary32(total.x - opponent, total.y));
    }
    if total.y == 0u {
        return -encode_magnitude(round_binary32(opponent - total.x, 0u));
    }
    return -encode_magnitude(round_binary32(opponent - total.x - 1u, (1u << 23u) - total.y));
}

fn heuristic(columns: ptr<function, Board>, side: u32) -> i32 {
    var line_points = vec2<u32>(0u);
    for (var start = 0u; start < LINE_CELLS; start += 4u) {
        var pieces = vec2<u32>(0u);
        var playable = false;
        for (var j = start; j < start + 4u; j++) {
            let cell = tables[j];
            let column = (*columns)[cell / 6u];
            let row = cell % 6u;
            let piece = piece_at(column, row);
            pieces += vec2<u32>(u32(piece == 1u), u32(piece == 2u));
            playable = playable || row == (column >> 12u);
        }
        if pieces.y == 0u {
            line_points.x += line_score(pieces.x, playable);
        }
        if pieces.x == 0u {
            line_points.y += line_score(pieces.y, playable);
        }
    }

    var odd = vec2<u32>(0u);
    var even = vec2<u32>(0u);
    var standard = vec2<u32>(0u);
    for (var col = 0u; col < 7u; col++) {
        let column = (*columns)[col];
        for (var row = 0u; row < (column >> 12u); row++) {
            let owner = piece_at(column, row) - 1u;
            let parity = (col + row) % 2u;
            odd[owner] += parity;
            even[owner] += 1u - parity;
            standard[owner] += tables[LINE_CELLS + col * 6u + row];
        }
    }

    let own = side - 1u;
    let other = 1u - own;
    return score_totals(line_points[own], strategy(odd[own], even[own], standard[own]),
        line_points[other] + strategy(odd[other], even[other], standard[other]));
}

@compute @workgroup_size(1)
fn search_branch(@builtin(global_invocation_id) id: vec3<u32>) {
    let index = id.x;
    var result = results[index];
    if result.status == COMPLETE || result.status == FULL {
        return;
    }

    var branch: Branch;
    if result.status == ACTIVE {
        branch = branches[index];
    } else {
        branch.columns = position.columns;
        let column = MOVE_ORDER[index];
        let before = branch.columns[column];
        let row = before >> 12u;
        if row == 6u {
            results[index].status = FULL;
            return;
        }
        branch.columns[column] = play(before, position.side);
        let won = won_at(&branch.columns, 6u * column + row, position.side);
        branch.path[0] = Frame(-LIMIT, LIMIT, 0u, column, before, u32(won));
    }

    for (var step = 0u; step < STEPS_PER_DISPATCH; step++) {
        let level = branch.level;
        let ply = level + 1u;
        let frame = branch.path[level];
        let side = select(position.side, 3u - position.side, (ply & 1u) != 0u);

        var score: i32;
        if frame.won != 0u {
            score = -MATE;
            result.evaluations++;
        } else if position.played + ply == 42u {
            score = 0;
            result.evaluations++;
        } else if ply == position.depth {
            score = heuristic(&branch.columns, side);
            result.evaluations++;
        } else if frame.next < 7u && frame.alpha < frame.beta {
            let column = MOVE_ORDER[frame.next];
            branch.path[level].next++;
            let before = branch.columns[column];
            let row = before >> 12u;
            if row < 6u {
                branch.columns[column] = play(before, side);
                let won = won_at(&branch.columns, 6u * column + row, side);
                branch.level++;
                branch.path[branch.level] = Frame(-frame.beta, -frame.alpha, 0u,
                    column, before, u32(won));
            }
            continue;
        } else {
            score = frame.alpha;
        }

        if level == 0u {
            results[index] = Result(COMPLETE, result.evaluations, -score);
            return;
        }
        branch.columns[frame.column] = frame.previous_column;
        branch.level--;
        branch.path[branch.level].alpha = max(branch.path[branch.level].alpha, -score);
    }

    branches[index] = branch;
    results[index] = Result(ACTIVE, result.evaluations, 0);
}
