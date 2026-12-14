mod digits {
    pub trait Digit {
        unsafe fn small_digit() -> u8;
        //@ req true;
        //@ ens result < 10;
    }

    pub struct Duo<T> {
        pub x: T,
    }

    impl Digit for Duo<u16> {
        unsafe fn small_digit() -> u8
        //@ req true;
        //@ ens result == 12;
        {
            12
        }
    }
}

unsafe fn get<T: digits::Digit>() -> u8
//@ req true;
//@ ens result < 10;
{
    T::small_digit()
}

fn main() {
    unsafe {
        let x = get::<digits::Duo<u16>>();
        //@ assert x < 10;
    }
}
