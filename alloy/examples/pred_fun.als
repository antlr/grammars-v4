sig Person { friends: set Person }

pred symmetric { all p, q: Person | p in q.friends => q in p.friends }

fun numFriends[p: Person]: Int { #p.friends }

pred hasFriend[p: Person] { some p.friends }

run hasFriend for 3
