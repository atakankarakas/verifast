// A generic impl inside a module whose spec breaks the trait's spec: must be rejected.
mod digits {
    pub trait Digit {
        unsafe fn small_digit() -> u8;
        //@ req true;
        //@ ens result < 10;
    }

    pub struct Wrap<T> {
        pub x: T,
    }

    impl<T> Digit for Wrap<T> {
        unsafe fn small_digit() -> u8
        //@ req true;
        //@ ens result == 12;
        {
            12
        }
    }
}

fn main() {}
