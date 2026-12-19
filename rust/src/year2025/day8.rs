use std::collections::BinaryHeap;

use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
};

type Input = Vec<JunctionBox>;

fn parse_input(fname: &str) -> Result<Input, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    if lines.len() == 0 {
        return Err(InputError::InvalidContents(String::from("missing content")));
    }

    let coords = lines
        .into_iter()
        .enumerate()
        .map(|(idx, line)| {
            let mut split = line.split(",");
            let coord = Coords::new(
                split.next().unwrap().parse().unwrap(),
                split.next().unwrap().parse().unwrap(),
                split.next().unwrap().parse().unwrap(),
            );
            (idx, coord)
        })
        .collect();

    Ok(coords)
}

#[derive(Clone, Copy, Debug, PartialEq)]
struct Coords {
    x: i64,
    y: i64,
    z: i64,
}

impl Coords {
    fn new(x: i64, y: i64, z: i64) -> Coords {
        Coords { x, y, z }
    }

    fn dist(&self, other: Coords) -> f32 {
        let dx = (self.x - other.x).pow(2);
        let dy = (self.y - other.y).pow(2);
        let dz = (self.z - other.z).pow(2);

        (dx as f32 + dy as f32 + dz as f32).sqrt()
    }
}

type Id = usize;
type JunctionBox = (Id, Coords);

struct Circuits {
    n_circuits: usize,
    node_to_circuit: Vec<Id>,
    circuit_to_nodes: Vec<Vec<Id>>,
}

/// Circuits is a single struct owning 3 variables. These variables are updated hand-in-hand so it would be best to have
///  them be represented by a single thing.
impl Circuits {
    fn new(coords: &Vec<JunctionBox>) -> Circuits {
        let node_to_circuit: Vec<Id> = coords.iter().map(|(id, _)| *id).collect();
        let circuit_to_nodes = coords.iter().enumerate().map(|(id, _)| vec![id]).collect();

        Circuits {
            n_circuits: node_to_circuit.len(),
            node_to_circuit: node_to_circuit,
            circuit_to_nodes: circuit_to_nodes,
        }
    }

    fn connect(&mut self, a: Id, b: Id) {
        let a_circuit_id = self.node_to_circuit.get(a).unwrap();
        let b_circuit_id = self.node_to_circuit.get(b).unwrap();

        if a_circuit_id == b_circuit_id {
            return;
        }

        self.n_circuits -= 1;
        if a_circuit_id < b_circuit_id {
            self.merge_group_into(*a_circuit_id, *b_circuit_id);
        } else {
            self.merge_group_into(*b_circuit_id, *a_circuit_id);
        }
    }

    fn merge_group_into(&mut self, dst: Id, src: Id) {
        let mut box_ids = std::mem::replace(&mut self.circuit_to_nodes[src], vec![]);

        for id in box_ids.iter() {
            self.node_to_circuit[*id] = dst;
        }

        self.circuit_to_nodes
            .get_mut(dst)
            .unwrap()
            .append(&mut box_ids);
    }
}

#[derive(PartialEq)]
/// HeapItem stores the Ids of the coordinates, along with the calculated distance between them.
struct HeapItem {
    dist: f32,
    a: Id,
    b: Id,
}

impl HeapItem {
    fn new(a: &JunctionBox, b: &JunctionBox) -> HeapItem {
        let dist = a.1.dist(b.1);
        HeapItem {
            a: a.0,
            b: b.0,
            dist,
        }
    }
}

impl Eq for HeapItem {}

impl PartialOrd for HeapItem {
    fn partial_cmp(&self, other: &HeapItem) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for HeapItem {
    fn cmp(&self, other: &HeapItem) -> std::cmp::Ordering {
        // Here we are inverting the comparison because we want a min heap, instead of a max heap.
        if self.dist < other.dist {
            std::cmp::Ordering::Greater
        } else if self.dist > other.dist {
            std::cmp::Ordering::Less
        } else {
            std::cmp::Ordering::Equal
        }
    }
}

fn construct_min_heap(boxes: &Vec<JunctionBox>) -> BinaryHeap<HeapItem> {
    let mut heap = BinaryHeap::<HeapItem>::new();

    for idx in 0..(boxes.len() - 1) {
        for jdx in (idx + 1)..boxes.len() {
            heap.push(HeapItem::new(&boxes[idx], &boxes[jdx]));
        }
    }

    heap
}

fn take_n_best<T: Eq + Ord>(values: Vec<T>, n: usize) -> Vec<T> {
    let mut heap = BinaryHeap::<T>::new();

    for value in values {
        heap.push(value);
    }

    (0..n).map(|_| heap.pop().unwrap()).collect()
}

/// Use a heap to order the n closest junction boxes. Also assign ids to individual boxes (which are their indices within
///  the relevant vectors). When two boxes from different circuits are connected, all boxes from the circuit with the
///  higher Id value are moved over to the other circuit.
fn part1(boxes: &Vec<JunctionBox>, n: usize) -> u64 {
    let mut circuits = Circuits::new(boxes);
    let mut heap = construct_min_heap(boxes);

    for _ in 0..n {
        let pair = heap.pop().unwrap();
        circuits.connect(pair.a, pair.b);
    }

    let sizes = circuits
        .circuit_to_nodes
        .into_iter()
        .map(|ns| ns.len() as u64)
        .collect();
    take_n_best(sizes, 3)
        .into_iter()
        .fold(1, |acc, cur| acc * cur)
}

fn part2(boxes: &Vec<JunctionBox>) -> u64 {
    let mut circuits = Circuits::new(boxes);
    let mut heap = construct_min_heap(boxes);

    while !heap.is_empty() {
        let pair = heap.pop().unwrap();
        circuits.connect(pair.a, pair.b);

        if circuits.n_circuits == 1 {
            let box_a = boxes[pair.a];
            let box_b = boxes[pair.b];
            return (box_a.1.x * box_b.1.x) as u64;
        }
    }

    panic!("Should have returned from within the loop");
}

pub fn day8() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_08.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 8: Playground",
        benchmark(|| part1(&input, 1000)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day8() {
    let input = parse_input("input/2025_08_test.txt").unwrap();

    assert_eq!(40, part1(&input, 10));
    assert_eq!(25272, part2(&input));
}
