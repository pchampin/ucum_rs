use std::error::Error;
use std::process::exit;
/// Example usage:
///   convert 1A         # display a quantity in standard units
///   convert 1m/s km/h  # display a quanyity in another (compatible) unit
use ucum::prelude::*;

fn main() -> Result<(), Box<dyn Error>> {
    let system = UnitSystem::<f64>::default();

    let args: Vec<_> = std::env::args().skip(1).collect();
    if !(1..=2).contains(&args.len()) {
        eprintln!("Expecting exactly 1 or 2 arguments");
        exit(-1)
    }
    let q = match system.parse(&args[0]) {
        Ok(q) => q,
        Err(e) => {
            eprintln!("PARSE ERROR {}", e);
            exit(-2);
        }
    };
    if args.len() == 1 {
        println!("{:#}", q);
    } else {
        match system.convert(&q, &args[1]) {
            Ok(v) => println!("{} {}", v, args[1]),
            Err(e) => {
                eprintln!("CONVERSION ERROR {}", e);
                exit(-3);
            }
        }
    }
    Ok(())
}
