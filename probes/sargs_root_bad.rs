trait Digit {
    unsafe fn small_digit() -> u8;
    //@ req true;
    //@ ens result < 10;
}

struct Pair<T> {
    x: T,
}

impl Digit for Pair<u8> {
    unsafe fn small_digit() -> u8
    //@ req true;
    //@ ens result == 12;
    {
        12
    }
}

unsafe fn get<T: Digit>() -> u8
//@ req true;
//@ ens result < 10;
{
    T::small_digit()
}

fn main() {
    unsafe {
        let x = get::<Pair<u8>>();
        //@ assert x < 10;
    }
}
