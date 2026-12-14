// A generic impl at the crate root whose spec breaks the trait's spec: must be rejected.
trait Digit {
    unsafe fn small_digit() -> u8;
    //@ req true;
    //@ ens result < 10;
}

struct Wrap<T> {
    x: T,
}

impl<T> Digit for Wrap<T> {
    unsafe fn small_digit() -> u8
    //@ req true;
    //@ ens result == 12;
    {
        12
    }
}

fn main() {}
