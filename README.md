# ALEXEUM: A _tiny_ subset of Alexandria and Serapeum

This may be fit for no purpose other than mine. I have a number of packages
that use Alexandria and Serapeum, but looking back on my use of them across
some years of projects, I find that I require only a really tiny subset of either
package. Alexeum is that subset, but it may only be useful for me. YMMV.

# What is the true cost of large dependency trees?

TL;DR: NOT MUCH. Once the code is compiled. It may be silly to worry about
it.

My opinions (based only on SBCL usage and monitoring of `ROOM` output after
full GC's):

* If you've _previously compiled_ the dependencies, the loads
  are fast and the memory impact is small, even for Serapeum.
  No sweat. Compiled good is good code even if there's a lot of it,
  it shouldn't crowd your memory. Yay Common Lisp!

* The full impact of the dependencies is felt only when you have to _compile_
  them all. Normally this happens rarely, like when you upgrade your lisp.
  Yay Common Lisp! (for the sometimes forgotten benefits of a compiled lisp).

* If you were shipping a lisp app to a customer, you're not going to be
  compiling code in the customer's environment, you'd ship a precompiled image.
  So dependencies shouldn't be a worry.  Yay Common Lisp!
  (Caveat, I haven't shipped any lisp apps in over 20 years
  so I'm talking through my hat here in terms of recent experience).

* Some lisps with crippled memory (cough _LispWorks Personal Edition_
  cough) may choke compiling Serapeum and its dependencies, depending on
  what else has happened in your loads/session. It was this experience led
  me to create this subset in Alexeum. Though it was also this experience
  that led me to skip any further testing on lispworks, so that issue is now moot.

# FYI: Package counts of dependency trees

- Alexium: 2 packages.
- Alexandria: 2 packages.
- Serapeum: 47 packages.

Sounds horrible, but only the compilation is horrible IMO as per previous 
points. Heck, even the lisp compilation is tolerable, it isn't like we're compiling
1990's C++ without precompiled headers using ClearCase VOBs.  _That_ was
(unimaginably, for most of you) horrible. Yay modern hardware! 

# LICENSE

Code is licensed according to their respective authors as detailed in
LICENSE.txt.  The Alexandria and Alexeum-specific/rewritten bits are public domain. 
The Serapeum bits are free to use with notice preservation restrictions,
duly noted in the various license files.

# Loading

This module is hosted in ultralisp.
If you didn't get this via quickload using a quicklisp/ultralisp repo, add it to
your `~/quicklisp/localprojects/` directory and update/wipe the
`system-index.txt` file accordingly, and then you can quickload it.

    ;; To use the utility package
    (ql:quickload :alexeum)

Alexeum should be safe to :USE with :CL.

# Testing

No tests are provided, this stuff is mostly copied verbatim from
source libraries which have many years of production use and their own tests.
I tested my down-stream libraries that used to use Alexandria and Serapeum
and now use Alexeum, and their tests pass.

I suppose `partial` and `plist-hash-table` could use tests since I modified
them to prune dependencies, they were only tested by hand.

# Upward compatibility

In the very unlikely event someone else finds Alexeum useful, my plan is to export
only a subset of those symbols you'd find in the Alexandria or Serapeum
packages. That means that at any time you can drop use of Alexeum in favor
of Alexandria and Serapeum if/when you need to, and it should "just work",
other than changing package qualifiers where necessary.

So as much as I would like to rename `clear-queue` as
`qclear` and `front` as `qfront`, I have resisted the temptation
so that the Alexeum is a fully compatible subset. ;-)

