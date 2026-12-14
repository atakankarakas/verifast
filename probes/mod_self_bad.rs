mod m {
    pub trait Digit {
        unsafe fn d(&self) -> u8;
        //@ req true;
        //@ ens result < 10;
    }

    pub struct Twelve;

    impl Digit for Twelve {
        unsafe fn d(&self) -> u8
        //@ req true;
        //@ ens result == 12;
        {
            12
        }
    }
}

fn main() {}
