// verifast_options{disable_overflow_check ignore_unwind_paths}

// `w` is an address-taken local of type W<&'_ mut i32>. VeriFast produces its field chunks at function entry, so the
// placeholder typeid of its inferred lifetime is created there, where 'a is not yet in scope. Storing the result of
// `pass::<'a>` into `w.v` resolves that lifetime to 'a, which is in scope at that statement (let_lft). The call of
// `touch` then infers Self = W<&'a mut i32> from `&mut w`.

struct W<T> {
    v: T,
}

impl<T> W<T> {
    unsafe fn touch(&mut self)
    //@ req thread_token(?t) &*& (*self).v |-> ?v &*& <T>.own(t, v);
    //@ ens thread_token(t) &*& (*self).v |-> v &*& <T>.own(t, v);
    {
    }
}

unsafe fn pass<'b>(r: &'b mut i32) -> &'b mut i32
//@ req thread_token(?t) &*& <&'b mut i32>.own(t, r);
//@ ens thread_token(t) &*& <&'b mut i32>.own(t, result);
{
    r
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
        let mut w = W { v: pass/*@::<'a>@*/(&mut x) };
        w.touch();
        //@ leak <&'a mut i32>.own(t, _);
    }
    //@ end_lifetime(k);
    //@ borrow_end(k, i32_full_borrow_content(t, &x));
    //@ open i32_full_borrow_content(t, &x)();
    x -= 42;
}
