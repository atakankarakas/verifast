mod digits {
    pub trait Small {
        unsafe fn small_of(&self) -> u8;
        //@ req true;
        //@ ens result < 10;
    }

    pub struct Duo<T> {
        pub x: T,
    }

    impl Small for Duo<usize> {
        unsafe fn small_of(&self) -> u8
        //@ req true;
        //@ ens result == 12;
        {
            12
        }
    }
}

fn main() {}
