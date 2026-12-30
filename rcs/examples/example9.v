head	1.4;
access	alice bob carol;
symbols	REL1_0:1.2 REL1_1:1.4;
locks;
strict;
comment	@# @;


1.4
date	2024.11.11.11.11.11;	author carol;	state Exp;
branches;
next	1.3;


1.3
date	2024.11.01.00.00.00;	author bob;	state Exp;
branches;
next	1.2;


1.2
date	2024.10.15.00.00.00;	author alice;	state Exp;
branches;
next	1.1;


1.1
date	2024.10.01.00.00.00;	author alice;	state Exp;
branches;
next	;


desc
@A file with four revisions and multiple symbols.
@


1.4
log
@Fourth revision by carol.
@
text
@version four
@
1.3
log
@Third revision by bob.
@
text
@version three
@
1.2
log
@Second revision by alice.
@
text
@version two
@
1.1
log
@Initial revision
@
text
@version one
@
