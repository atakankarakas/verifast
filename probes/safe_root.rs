trait Digit {
    fn d() -> u8;
    //@ req true;
    //@ ens result < 10;
}

struct Seven;

impl Digit for Seven {
    fn d() -> u8
    //@ req true;
    //@ ens result == 7;
    {
        7
    }
}

fn main() {}
