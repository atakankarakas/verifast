// A generic impl with a `&self` method and a method type parameter, whose spec matches the trait's: must verify.
trait Small {
    unsafe fn small<U>(&self) -> u8;
    //@ req true;
    //@ ens result < 10;
}

struct Wrap<T> {
    x: T,
}

impl<T> Small for Wrap<T> {
    unsafe fn small<U>(&self) -> u8
    //@ req true;
    //@ ens result == 7;
    {
        7
    }
}

fn main() {}
