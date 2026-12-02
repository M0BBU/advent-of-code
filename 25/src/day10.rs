use good_lp::{
    Expression, ProblemVariables, Solution, SolverModel, Variable,
    VariableDefinition, default_solver, variable,
};
use std::{collections, fs};

#[derive(Debug)]
struct Machine {
    lights: usize,
    button_vars: Vec<VariableDefinition>,
    buttons_map: collections::HashMap<usize, Vec<usize>>,
}

pub fn solve() {
    let input = fs::read_to_string("inputs/10.txt").expect("invalid file");
    let machines = input.trim_end().split('\n').map(|s| {
        let machine = s.split(' ').collect::<Vec<&str>>();

        let lights = parse_lights(machine[0]);

        let mut buttons_map = collections::HashMap::new();
        let mut button_vars = Vec::new();
        for (i, b) in machine[1..machine.len() - 1].iter().enumerate() {
            button_vars.push(variable().integer().min(0).max(1));

            let trim_b = b.trim_matches(|c| c == '(' || c == ')');
            let nums = trim_b
                .split(',')
                .map(|s| {
                    s.parse::<usize>().unwrap_or_else(|_| panic!("invalid num"))
                })
                .collect::<Vec<usize>>();

            for n in nums {
                let vec = buttons_map.entry(n).or_insert(Vec::new());
                vec.push(i);
            }
        }

        Machine {
            lights,
            button_vars,
            buttons_map,
        }
    });

    let part1: usize = machines.map(|m| solve_machine(&m)).sum();
    println!("{}", part1);
}

fn parse_lights(input: &str) -> usize {
    let trim_input = input.trim_matches(|c| c == '[' || c == ']');
    let mut res = 0;
    for (i, c) in trim_input.chars().enumerate() {
        if c == '#' {
            res |= 1 << i;
        }
    }
    res
}

fn solve_machine(m: &Machine) -> usize {
    let mut problem = ProblemVariables::new();
    let min_vars: Vec<Variable> = problem.add_all(m.button_vars.clone());
    // println!("{:?}", m.buttons_map);

    let mut light_constraint: Expression = Expression::from_other_affine(0);
    let mut button_constraints = Vec::new();
    for (num, vars) in m.buttons_map.iter() {
        let v: Expression = vars.iter().map(|i| min_vars[*i]).sum();
        let q = problem.add(variable().integer().min(0));
        let x = problem.add(variable().integer().min(0).max(1));

        button_constraints.push(v.eq(2 * q + x));

        let n: u32 = 2usize.pow(*num as u32) as u32;
        light_constraint.add_mul(n, x);
    }
    println!("{:?}", light_constraint);
    // println!("{}", m.lights);

    let objective: Expression = min_vars.iter().sum();
    let mut model = problem.minimise(objective.clone()).using(default_solver);

    model = model.with(light_constraint.eq(m.lights as u32));
    for c in button_constraints {
        // println!("{:?}", c);
        model = model.with(c);
    }

    let solution = model.solve().expect("invalid solution");

    // for v in min_vars {
    //     println!("{:?}={}", v, solution.eval(v));
    // }
    solution.eval(&objective) as usize
    // println!("RESULT {}", res);
    // res
}
