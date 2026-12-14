// verifast_options{disable_overflow_check ignore_unwind_paths}

// The lifetimes of the MIR locals below (the temporaries and `r`) are erased, so VeriFast infers them. Their
// placeholder typeids are created at function entry, where 'a is not yet in scope; the call of `pass` resolves them
// to 'a, which is in scope there (let_lft). The call of `id` then infers T = &'a mut i32 from them.

unsafe fn pass<'b>(r: &'b mut i32) -> &'b mut i32
//@ req thread_token(?t) &*& <&'b mut i32>.own(t, r);
//@ ens thread_token(t) &*& <&'b mut i32>.own(t, result);
{
    r
}

unsafe fn id<T>(v: T) -> T
//@ req thread_token(?t) &*& <T>.own(t, v);
//@ ens thread_token(t) &*& <T>.own(t, result);
{
    v
}

unsafe fn let_lft_block()
//@ req thread_token(?t);
//@ ens thread_token(t);
{
    let mut x = 83;
    //@ let k = begin_lifetime();
    //@ close i32_full_borrow_content(t, &x)();
    //@ borrow(k, i32_full_borrow_content(t, &x));
    {
        //@ let_lft 'a = k;
        //@ close_ref_mut_own::<'a, i32>(t, &x);
        let r = unsafe { pass/*@::<'a>@*/(&mut x) };
        let r2 = unsafe { id(r) };
        //@ leak <&'a mut i32>.own(t, r2);
    }
    //@ end_lifetime(k);
    //@ borrow_end(k, i32_full_borrow_content(t, &x));
    //@ open i32_full_borrow_content(t, &x)();
    x -= 42;
}
