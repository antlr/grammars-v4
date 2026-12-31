head	1.2;
branch	1.1.1.1;
access	tom alice;
symbols	v1_0:1.1 RELEASE:1.2;
locks	tom; strict;
comment	@// @;


1.2
date	2024.05.01.12.00.00;	author tom;	state Exp;
branches;
next	1.1;


1.1
date	2024.04.01.12.00.00;	author tom;	state Exp;
branches	1.1.1.1;
next	;


desc
@Branching example.
@


1.2
log
@Merged branch.
@
text
@int main() { return 0; }
@
1.1
log
@Initial.
@
text
@int main() {}
@
