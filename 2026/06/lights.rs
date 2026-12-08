use std::{
    io::{self, BufRead},
};

type LightId = u16;

#[derive(Debug)]
struct LightConnections {
    from: LightId,
    to: Vec<LightId>,
}

type DistanceMatrix = Vec<Vec<usize>>;

fn parse_light(line: &str) -> Option<LightConnections> {
    let mut parts = line.split("-");
    let from = parts.next()?.parse().ok()?;
    let to = parts.next()?.split(",");
    let to: Option<Vec<_>> = to.map(|l| l.parse().ok()).collect();
    let to = to?;
    Some(LightConnections { from, to })
}

fn read_lights() -> Option<Vec<LightConnections>> {
    let mut specs = Vec::new();
    for line in io::stdin().lock().lines() {
        specs.push(parse_light(&line.ok()?)?);
    }
    Some(specs)
}

fn num_lights(specs: &[LightConnections]) -> usize {
    let max_id = specs.iter().map(|s| &s.from)
      .chain(specs.iter().flat_map(|s| s.to.iter()))
      .max()
      .unwrap_or(&0);
    *max_id as usize
}

// the Warshall Plan
// https://en.wikipedia.org/wiki/Floyd%E2%80%93Warshall_algorithm
fn distance_matrix(specs: &[LightConnections]) -> DistanceMatrix {
    let size = num_lights(specs);
    let mut matrix = vec![vec![usize::MAX; size]; size];

    for i in 0..size {
        matrix[i][i] = 0;
    }

    for spec in specs {
        for to in &spec.to {
            matrix[(spec.from - 1) as usize][(to - 1) as usize] = 1; 
            matrix[(to - 1) as usize][(spec.from - 1) as usize] = 1; 
        }
    }

    for k in 0..size {
        for i in 0..size {
            for j in 0..size {
                if matrix[i][k] == usize::MAX || matrix[k][j] == usize::MAX {
                    continue;
                }
                if matrix[i][j] > matrix[i][k] + matrix[k][j] {
                    matrix[i][j] = matrix[i][k] + matrix[k][j];
                }
            }
        }
    }

    matrix
}

fn connections(matrix: &DistanceMatrix, ix: usize) -> usize {
    matrix[ix].iter().filter(|d| **d == 1).count()
}

fn corners(matrix: &DistanceMatrix) -> Option<(usize, usize, usize, usize)> {
    let mut conn2 = (0..matrix.len()).filter(|i| connections(matrix, *i) == 2);
    let ret = (
        conn2.next()?,
        conn2.next()?,
        conn2.next()?,
        conn2.next()?,
    );
    if conn2.next().is_some() {
        None
    } else {
        Some(ret)
    }
}

fn center(matrix: &DistanceMatrix) -> Option<usize> {
    let crs = corners(matrix)?;
    for i in 0..matrix.len() {
        let d = matrix[i][crs.0];
        if matrix[i][crs.1] == d && matrix[i][crs.2] == d && matrix[i][crs.3] == d {
            return Some(i);
        }
    }
    None
}

fn main() {
    let lights = match read_lights() {
        Some(lights) => lights,
        _ => { eprintln!("bad input"); return; },
    };

    let matrix = distance_matrix(&lights);
    if let Some(ix) = center(&matrix) {
        println!("{}", ix + 1);
    } else {
        eprintln!("no findy the corners or no findy the center");
    }
}
