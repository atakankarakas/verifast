trait Small {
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

unsafe fn get<T: Small>() -> u8
//@ req true;
//@ ens result < 10;
{
    T::small()
}

fn main() {
    unsafe {
        let x = get::<u8>();
        //@ assert x < 10;
    }
}
