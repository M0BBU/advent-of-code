use std::{fs, iter};

#[derive(Debug, Eq, PartialEq, Clone)]
struct Coord {
    x: isize,
    y: isize,
}

pub fn solve() {
    let input = fs::read_to_string("inputs/9.txt").expect("invalid file");
    let coords = input
        .trim_end()
        .split('\n')
        .collect::<Vec<&str>>()
        .iter()
        .map(|s| {
            let (a, b) = s.split_once(",").expect("invalid range");
            Coord {
                x: a.parse::<isize>().unwrap_or_else(|_| panic!("invalid num")),
                y: b.parse::<isize>().unwrap_or_else(|_| panic!("invalid num")),
            }
        })
        .collect::<Vec<Coord>>();

    let part1 = solve_part1(&coords);
    let part2 = solve_part2(&coords);
    println!("{}", part1);
    println!("{}", part2);
}

fn solve_part1(coords: &[Coord]) -> isize {
    let mut max = 0;
    for c in coords.iter() {
        for c1 in coords.iter() {
            let area = get_area(c, c1);
            if max < area {
                max = area;
            }
        }
    }
    max
}

fn solve_part2(coords: &[Coord]) -> isize {
    let edges = coords
        .iter()
        .zip(coords.iter().skip(1))
        .chain(iter::once((&coords[coords.len() - 1], &coords[0])))
        .collect::<Vec<(&Coord, &Coord)>>();

    let mut max = 0;
    for (i, a) in coords.iter().enumerate() {
        for b in coords.iter().skip(i + 1) {
            let c = &Coord { x: a.x, y: b.y };
            let d = &Coord { x: b.x, y: a.y };
            if !check_point(c, &edges) || !check_point(d, &edges) {
                continue;
            }

            let rectangle = [(a, c), (c, b), (b, d), (d, a)];
            if !check_edges(&rectangle, &edges) {
                continue;
            }

            let area = get_area(a, b);
            if max < area {
                max = area;
            }
        }
    }

    max
}

fn get_area(a: &Coord, b: &Coord) -> isize {
    let w = (a.x - b.x).abs() + 1;
    let l = (a.y - b.y).abs() + 1;
    w * l
}

fn check_point(point: &Coord, polygon: &[(&Coord, &Coord)]) -> bool {
    let mut inside = false;
    for (a, b) in polygon {
        // Check if the point is on the edge.
        if area2(a, b, point) == 0
            && point.x >= isize::min(a.x, b.x)
            && point.x <= isize::max(a.x, b.x)
            && point.y >= isize::min(a.y, b.y)
            && point.y <= isize::max(a.y, b.y)
        {
            return true;
        }

        // 2. Optimized Ray Casting (Jordan Curve Theorem)
        // Check if the point is vertically between the edge's endpoints
        if (a.y > point.y) != (b.y > point.y) {
            // Calculate the x-coordinate where the edge crosses the horizontal line at point.y
            let intersect_x = (b.x - a.x) * (point.y - a.y) / (b.y - a.y) + a.x;

            // If the intersection is to the left of our point, toggle 'inside'
            if point.x < intersect_x {
                inside = !inside;
            }
        }
    }
    inside
}

// check_edges checks whether the edges given intersect with any edges in the
// polygon.
fn check_edges(
    edges: &[(&Coord, &Coord)],
    polygon: &[(&Coord, &Coord)],
) -> bool {
    for e in edges {
        for e1 in polygon {
            if intersects(e, e1) {
                return false;
            }
        }
    }
    true
}

fn intersects(e: &(&Coord, &Coord), e1: &(&Coord, &Coord)) -> bool {
    let (a, b) = e;
    let (c, d) = e1;

    // To figure out whether these two lines intersect we can find the area
    // of the two triangles (a, b, c) and (a, b, d).
    // If the two areas are of opposite signs, then the two lines intersect.
    // We repeat the process to ensure this is actually true.
    // Note that this does not account for colinearity at all. That should be
    // covered by our point check.
    let a1 = area2(a, b, c);
    let a2 = area2(a, b, d);
    let a3 = area2(c, d, a);
    let a4 = area2(c, d, b);

    let opposite1 = (a1 > 0 && a2 < 0) || (a1 < 0 && a2 > 0);
    let opposite2 = (a3 > 0 && a4 < 0) || (a3 < 0 && a4 > 0);

    opposite1 && opposite2
}

fn area2(a: &Coord, b: &Coord, c: &Coord) -> isize {
    (b.x - a.x) * (c.y - a.y) - (c.x - a.x) * (b.y - a.y)
}
