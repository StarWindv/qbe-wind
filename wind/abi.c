#include "all.h"

/*
 * RISC-Wind LP64 ABI.
 *
 * Scalar values occupy one 64-bit slot.  The first six GPR slots are
 * NR1..NR6 and further arguments live on the stack at entry TPR + 8*n.
 * Variadic functions (and calls to them) pass every argument on the stack.
 * Aggregates are always passed by pointer and returned through a hidden
 * NR1 result pointer.  The environment argument uses the reserved NR7.
 */

enum {
	Cstk = 1, /* passed on the stack */
	Cptr = 2, /* replaced by a pointer */
};

typedef struct Class Class;
typedef struct Insl Insl;
typedef struct Params Params;

struct Class {
	char class;
	Typ *type;
	int reg;
	int cls;
	Ref ext; /* sign-extended Kl copy for word call arguments */
	uint64_t size;
	uint64_t align;
	uint64_t off;
};

struct Insl {
	Ins i;
	Insl *link;
};

struct Params {
	uint64_t named; /* bytes of named parameter slots (for va_start) */
};

static int gpreg[6] = {
	RNR1, RNR2, RNR3, RNR4, RNR5, RNR6
};

/* layout of a call's second argument (RCall)
 *
 *  12   8    4    2  0
 *  |x|xxxx|xxxx|xxx|xx|
 *   |    |    |    |  ` gp return regs (0..1)
 *   |    |    |    ` fp return regs (unused)
 *   |    |    ` gp argument regs passed (0..6)
 *   |    ` fp argument regs passed (unused)
 *   ` env pointer passed in NR7 (0..1)
 */

static int
mkcty(int nret, int narg, int envc)
{
	return (nret & 3) | ((narg & 15) << 4) | ((envc & 1) << 12);
}

bits
wind_retregs(Ref r, int p[2])
{
	bits b;
	int ngp, nfp;

	assert(rtype(r) == RCall);
	ngp = r.val & 3;
	nfp = (r.val >> 2) & 3;
	if (p) {
		p[0] = ngp;
		p[1] = nfp;
	}
	b = 0;
	while (ngp--)
		b |= BIT(RNR1 + ngp);
	return b;
}

bits
wind_argregs(Ref r, int p[2])
{
	bits b;
	int ngp, nfp, env, i;

	assert(rtype(r) == RCall);
	ngp = (r.val >> 4) & 15;
	nfp = (r.val >> 8) & 15;
	env = (r.val >> 12) & 1;
	if (p) {
		p[0] = ngp + env;
		p[1] = nfp;
	}
	b = 0;
	for (i = 0; i < ngp && i < 6; i++)
		b |= BIT(RNR1 + i);
	if (env)
		b |= BIT(RMR);
	return b;
}

static int
negslot(uint64_t off)
{
	assert((off & 7) == 0);
	if (off / 8 + 1 > 0x0fffffff)
		err("stack argument offset too large");
	return -(int)(off / 8 + 1);
}

static void
stkblob(Ref r, Typ *t, Fn *fn, Insl **ilp)
{
	Insl *il;
	int al;
	uint64_t sz;

	il = alloc(sizeof *il);
	al = t->align - 2; /* NAlign == 3 */
	if (al < 0)
		al = 0;
	if (al > 2)
		al = 2;
	sz = (t->size + 7) & ~7ULL;
	if (sz == 0)
		sz = 8;
	il->i = (Ins){Oalloc + al, Kl, r, {getcon(sz, fn), R}};
	il->link = *ilp;
	*ilp = il;
}

static int
argsclass(Ins *i0, Ins *i1, Class *carg, int retptr, int allstk, Fn *fn)
{
	Class *c;
	Ins *i;
	Typ *t;
	int envc, ngp, nstack;
	uint64_t stkoff;

	(void)fn;
	envc = 0;
	ngp = retptr ? 1 : 0;
	nstack = 0;
	stkoff = 0;
	for (i = i0, c = carg; i < i1; i++, c++) {
		c->class = 0;
		c->type = 0;
		c->reg = -1;
		c->cls = Kl;
		c->ext = R;
		c->size = 8;
		c->align = 8;
		c->off = 0;
		switch (i->op) {
		case Oarg:
		case Opar:
			c->cls = i->cls;
			goto Scalar;
		case Oargc:
		case Oparc:
			t = &typ[i->arg[0].val];
			c->class |= Cptr;
			c->type = t;
			c->cls = Kl;
		Scalar:
			if (!allstk && ngp < 6) {
				c->reg = gpreg[ngp++];
				break;
			}
			c->class |= Cstk;
			c->off = stkoff;
			stkoff += 8;
			nstack++;
			break;
		case Oarge:
		case Opare:
			c->reg = RMR;
			c->cls = Kl;
			envc = 1;
			break;
		case Oargv:
			break;
		default:
			die("unreachable argument op %d", i->op);
		}
	}
	(void)nstack;
	return mkcty(0, ngp, envc);
}

static void
selret(Blk *b, Fn *fn)
{
	int j, k, cty;
	Ref r;

	j = b->jmp.type;
	if (!isret(j) || j == Jret0)
		return;

	r = b->jmp.arg;
	b->jmp.type = Jret0;

	if (j == Jretc) {
		int64_t sz;

		assert(rtype(fn->retr) == RTmp);
		sz = typ[fn->retty].size;
		if (sz < 0 || sz >= (1LL << 28))
			err("return aggregate too large");
		emit(Oblit1, 0, R, INT(sz), R);
		emit(Oblit0, 0, R, r, fn->retr);
		cty = 0;
	} else {
		k = j - Jretw;
		if (k == Kw) {
			/* QBE word temporaries are kept zero-extended,
			 * while the Wind C ABI sign-extends word values
			 * in registers. */
			Ref t, x;
			int copy;

			t = newtmp("abi", Kl, fn);
			x = r;
			copy = rtype(r) != RTmp || fn->tmp[r.val].cls != Kw;
			if (copy)
				x = newtmp("abi", Kw, fn);
			emit(Ocopy, Kl, TMP(RNR1), t, R);
			emit(Oextsw, Kl, t, x, R);
			if (copy)
				emit(Ocopy, Kw, x, r, R);
		} else
			emit(Ocopy, k, TMP(RNR1), r, R);
		cty = 1;
	}

	b->jmp.arg = CALL(mkcty(cty, 0, 0));
}

static void
selcall(Fn *fn, Ins *i0, Ins *i1, Insl **ilp)
{
	Ins *i;
	Class *ca, *c;
	Typ *rt;
	Ref r, target, base, src, blob;
	int allstk, cty, retn, hasretc;
	uint64_t stk, off;
	Insl *blits;

	allstk = 0;
	for (i = i0; i < i1; i++)
		if (i->op == Oargv)
			allstk = 1;

	hasretc = !req(i1->arg[1], R);
	rt = hasretc ? &typ[i1->arg[1].val] : 0;

	ca = alloc((i1 - i0) * sizeof ca[0]);
	cty = argsclass(i0, i1, ca, hasretc, allstk, fn);

	stk = 0;
	for (i = i0, c = ca; i < i1; i++, c++)
		if (c->class & Cstk) {
			assert(c->off + 8 <= 0x0fffffffULL);
			if (c->off + 8 > stk)
				stk = c->off + 8;
		}
	stk = (stk + 15) & ~15ULL;

	/* Turn aggregate arguments into pointers to caller-side copies. */
	blits = 0;
	for (i = i0, c = ca; i < i1; i++, c++) {
		if (i->op != Oargc)
			continue;
		assert(c->type != 0);
		src = i->arg[1];
		blob = newtmp("abi", Kl, fn);
		stkblob(blob, c->type, fn, ilp);
		i->op = Oarg;
		i->cls = Kl;
		i->arg[0] = blob;
		i->arg[1] = R;
		{
			/* list iteration must emit Oblit1 before Oblit0 so
			 * that prepending leaves Oblit0 followed by Oblit1 */
			Insl *il = alloc(sizeof *il);
			il->i = (Ins){Oblit0, 0, R, {src, blob}};
			il->link = blits;
			blits = il;
			il = alloc(sizeof *il);
			il->i = (Ins){Oblit1, 0, R, {INT(c->type->size), R}};
			il->link = blits;
			blits = il;
		}
	}

	retn = 0;
	if (hasretc) {
		stkblob(i1->to, rt, fn, ilp);
	} else if (!req(i1->to, R)) {
		retn = 1;
	}
	/* Word arguments are sign-extended on the Wind ABI boundary. */
	for (i = i0, c = ca; i < i1; i++, c++)
		if (i->op == Oarg && c->cls == Kw)
			c->ext = newtmp("abi", Kl, fn);
	/* Every call is followed by a copy from RNR1, including the dummy
	 * copy used when there is no scalar result.  Mark RNR1 as a return
	 * register so liveness, spill and rega treat the call as defining it.
	 */
	cty = (cty & ~3) | 1;

	target = i1->arg[0];
	base = R;
	if (stk)
		base = newtmp("abi", Kl, fn);

	/* Emission order is the reverse of the final instruction order:
	 * blits, Osalloc(base, stk), stack stores, arg regs, sret copy,
	 * call, return copy, Osalloc(restore).
	 */
	if (stk)
		emit(Osalloc, Kl, R, getcon(-(int64_t)stk, fn), R);
	if (retn) {
		if (i1->cls == Kw) {
			/* Callees may return sign-extended words; restore
			 * the zero-extended canonical QBE word form. */
			Ref rv;

			rv = newtmp("abi", Kw, fn);
			emit(Oand, Kw, i1->to, rv,
				getcon(0xffffffffLL, fn));
			emit(Ocopy, Kw, rv, TMP(RNR1), R);
		} else
			emit(Ocopy, i1->cls, i1->to, TMP(RNR1), R);
	} else
		/* spill & rega expect calls to be followed by a copy
		 * from a return register, even when the result is unused */
		emit(Ocopy, Kw, R, TMP(RNR1), R);
	emit(Ocall, 0, R, target, CALL(cty));

	if (hasretc)
		emit(Ocopy, Kl, TMP(RNR1), i1->to, R);

	for (i = i0, c = ca; i < i1; i++, c++) {
		switch (i->op) {
		case Oargv:
			break;
		case Oarge:
			emit(Ocopy, Kl, TMP(RMR), i->arg[0], R);
			break;
		case Oarg:
			if ((c->class & Cstk) == 0) {
				if (!req(c->ext, R))
					emit(Ocopy, Kl, TMP(c->reg),
						c->ext, R);
				else
					emit(Ocopy, c->cls, TMP(c->reg),
						i->arg[0], R);
			}
			break;
		case Oargc:
			die("unreachable");
		default:
			die("unreachable");
		}
	}

	off = 0;
	for (i = i0, c = ca; i < i1; i++, c++) {
		if (i->op == Oargv || i->op == Oarge)
			continue;
		if ((c->class & Cstk) == 0)
			continue;
		off = c->off;
		r = newtmp("abi", Kl, fn);
		emit(Ostorel, Kl, R,
			req(c->ext, R) ? i->arg[0] : c->ext, r);
		emit(Oadd, Kl, r, base, getcon(off, fn));
	}

	if (stk)
		emit(Osalloc, Kl, base, getcon(stk, fn), R);

	for (; blits; blits = blits->link)
		emiti(blits->i);

	for (i = i0, c = ca; i < i1; i++, c++)
		if (!req(c->ext, R))
			emit(Oextsw, Kl, c->ext, i->arg[0], R);
}

static Params
selpar(Fn *fn, Ins *i0, Ins *i1)
{
	Class *ca, *c;
	Ins *i;
	int cty, hasretc, named;
	uint64_t namedbytes;

	hasretc = fn->retty >= 0;
	curi = &insb[NIns];

	if (hasretc) {
		fn->retr = newtmp("abi", Kl, fn);
		emit(Ocopy, Kl, fn->retr, TMP(RNR1), R);
	}

	ca = alloc((i1 - i0) * sizeof ca[0]);
	cty = argsclass(i0, i1, ca, hasretc, fn->vararg, fn);
	fn->reg = wind_argregs(CALL(cty), 0);

	named = 0;
	for (i = i0, c = ca; i < i1; i++, c++) {
		if (i->op == Oargv)
			continue;
		if (i->op == Opare) {
			emit(Ocopy, Kl, i->to, TMP(RMR), R);
			continue;
		}
		if (i->op != Opar && i->op != Oparc)
			die("unreachable parameter op");
		if (i->op == Oparc) {
			if (c->class & Cstk)
				emit(Oload, Kl, i->to, SLOT(negslot(c->off)), R);
			else
				emit(Ocopy, Kl, i->to, TMP(c->reg), R);
		} else if (c->cls == Kw) {
			/* Normalize incoming sign-extended word arguments
			 * to the zero-extended QBE word representation. */
			Ref t;

			t = newtmp("abi", Kw, fn);
			emit(Oand, Kw, i->to, t, getcon(0xffffffffLL, fn));
			if (c->class & Cstk)
				emit(Oload, Kw, t,
					SLOT(negslot(c->off)), R);
			else
				emit(Ocopy, Kw, t, TMP(c->reg), R);
		} else {
			if (c->class & Cstk)
				emit(Oload, c->cls, i->to,
					SLOT(negslot(c->off)), R);
			else
				emit(Ocopy, c->cls, i->to, TMP(c->reg), R);
		}
		if (!(c->class & Cptr) || i->op == Oparc)
			named++;
	}
	namedbytes = (uint64_t)named * 8;

	if (debug['A']) {
		fprintf(stderr, "\n> After Wind ABI lowering:\n");
		printfn(fn, stderr);
	}
	return (Params){.named = namedbytes};
}

static void
selvastart(Fn *fn, Params p, Ref ap)
{
	Ref r;

	r = newtmp("abi", Kl, fn);
	emit(Ostorel, Kl, R, r, ap);
	emit(Oaddr, Kl, r, SLOT(negslot(p.named)), R);
}

static void
selvaarg(Fn *fn, Ins *i)
{
	Ref loc, newloc;

	loc = newtmp("abi", Kl, fn);
	newloc = newtmp("abi", Kl, fn);
	emit(Ostorel, Kl, R, newloc, i->arg[0]);
	emit(Oadd, Kl, newloc, loc, getcon(8, fn));
	emit(Oload, i->cls, i->to, loc, R);
	emit(Oload, Kl, loc, i->arg[0], R);
}

void
wind_abi(Fn *fn)
{
	Blk *b;
	Ins *i, *i0;
	Insl *il;
	int n0, n1, ioff;
	Params p;

	for (b = fn->start; b; b = b->link)
		b->visit = 0;

	/* lower parameters */
	for (b = fn->start, i = b->ins; i < &b->ins[b->nins]; i++)
		if (!ispar(i->op))
			break;
	p = selpar(fn, b->ins, i);
	n0 = &insb[NIns] - curi;
	ioff = i - b->ins;
	n1 = b->nins - ioff;
	vgrow(&b->ins, n0 + n1);
	icpy(b->ins + n0, b->ins + ioff, n1);
	icpy(b->ins, curi, n0);
	b->nins = n0 + n1;

	/* lower calls, returns, and variadic instructions */
	il = 0;
	b = fn->start;
	do {
		if (!(b = b->link))
			b = fn->start;
		if (b->visit)
			continue;
		curi = &insb[NIns];
		selret(b, fn);
		for (i = &b->ins[b->nins]; i != b->ins;) {
			switch ((--i)->op) {
			default:
				emiti(*i);
				break;
			case Ocall:
				for (i0 = i; i0 > b->ins; i0--)
					if (!isarg((i0 - 1)->op))
						break;
				selcall(fn, i0, i, &il);
				i = i0;
				break;
			case Ovastart:
				selvastart(fn, p, i->arg[0]);
				break;
			case Ovaarg:
				selvaarg(fn, i);
				break;
			case Oarg:
			case Oargc:
				die("unreachable arg");
			}
		}
		if (b == fn->start)
			for (; il; il = il->link)
				emiti(il->i);
		idup(b, curi, &insb[NIns] - curi);
	} while (b != fn->start);
}
