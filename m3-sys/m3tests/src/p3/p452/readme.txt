This test compares RTAllocStats using RTStack vs. RTUnwind
and the low level hook GetSiteFrame to ensure they
behave the same (RTStack internally is either slow
or sped up with a cache, RTUnwind is expected
to be relatively simple and performant. The difference
is that RTStack's 'step' function is external, which
can be convenient, and RTUnwind holds the loop, requiring
callbacks for the user.)
