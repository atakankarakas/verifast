mod m {
    pub trait Small {
        unsafe fn small() -> u8;
        //@ req true;
        //@ ens result < 10;
    }

    impl Small for u8 {
        unsafe fn small() -> u8
        //@ req true;
        //@ ens result == 12;
        {
            12
        }
    }
}

fn main() {}
