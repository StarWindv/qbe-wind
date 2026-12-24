#include "all.h"

/*
 * Wind instruction selection.
 *
 * Most lowering is done here so the emitter only handles a small set of
 * primitive operations: integer add/sub/and/or/xor/shifts, unsigned
 * comparisons, 8-byte loads/stores, 4-byte spill slot access, copies,
 * frame addresses, stack allocation and calls.
 *
 * Sub-word loads/stores, signed comparisons, integer mul/div/rem,
 * arithmetic shifts, extensions, conversions and floating point are
 * expanded here (soft-float helper calls for the latter).
 */

#define ISEQ_MAX 128

typedef struct ISeq ISeq;
struct ISeq {
	Ins v[ISEQ_MAX];
	int n;
};

static void
S(ISeq *s, int op, int k, Ref to, Ref a0, Ref a1)
{
	if (s->n >= ISEQ_MAX)
		die("wind isel sequence overflow");
	s->v[s->n++] = (Ins){.op = op, .cls = k, .to = to, .arg = {a0, a1}};
}

static void fixarg(Ref *, int, Ins *, Fn *);

static void
flush(ISeq *s, Fn *fn)
{
	Ins *i0;
	int i;

	for (i = s->n - 1; i >= 0; i--) {
		emiti(s->v[i]);
		i0 = curi;
		if (i0->op == Ocall)
			continue;
		fixarg(&i0->arg[0], argcls(i0, 0), i0, fn);
		fixarg(&i0->arg[1], argcls(i0, 1), i0, fn);
	}
	s->n = 0;
}

static Ref
seq_addr(ISeq *s, Fn *fn, Ref r)
{
	Ref t;

	if (rtype(r) == RTmp) {
		if (!isreg(r) && fn->tmp[r.val].slot != -1) {
			t = newtmp("isel", Kl, fn);
			S(s, Oaddr, Kl, t, SLOT(fn->tmp[r.val].slot), R);
			return t;
		}
		return r;
	}
	if (rtype(r) == RSlot) {
		t = newtmp("isel", Kl, fn);
		S(s, Oaddr, Kl, t, r, R);
		return t;
	}
	if (rtype(r) == RCon) {
		t = newtmp("isel", Kl, fn);
		S(s, Ocopy, Kl, t, r, R);
		return t;
	}
	die("invalid address reference");
	return R;
}

static void
fixarg(Ref *pr, int k, Ins *i, Fn *fn)
{
	Ref r0, r1, tw;
	Con *c;
	int cls;

	(void)i;
	r0 = *pr;
	if (rtype(r0) == RTmp) {
		if (isreg(r0))
			return;
		if (fn->tmp[r0.val].slot != -1) {
			r1 = newtmp("isel", Kl, fn);
			emit(Oaddr, Kl, r1, SLOT(fn->tmp[r0.val].slot), R);
			*pr = r1;
			r0 = r1;
		}
		if (k < Kw || k > Kd)
			return;
		cls = fn->tmp[r0.val].cls;
		if (k == Kw) {
			if (cls == Kl) {
				r1 = newtmp("isel", Kl, fn);
				emit(Oextuw, Kl, r1, r0, R);
				*pr = r1;
			} else if (cls == Ks) {
				r1 = newtmp("isel", Kw, fn);
				emit(Ocast, Kw, r1, r0, R);
				*pr = r1;
			}
		} else if (k == Kl) {
			if (cls == Kw) {
				r1 = newtmp("isel", Kl, fn);
				emit(Oextuw, Kl, r1, r0, R);
				*pr = r1;
			} else if (cls == Ks) {
				tw = newtmp("isel", Kw, fn);
				r1 = newtmp("isel", Kl, fn);
				emit(Oextuw, Kl, r1, tw, R);
				emit(Ocast, Kw, tw, r0, R);
				*pr = r1;
			} else if (cls == Kd) {
				r1 = newtmp("isel", Kl, fn);
				emit(Ocast, Kl, r1, r0, R);
				*pr = r1;
			}
		} else if (k == Ks) {
			if (cls == Kw) {
				r1 = newtmp("isel", Ks, fn);
				emit(Ocast, Ks, r1, r0, R);
				*pr = r1;
			}
		} else if (k == Kd) {
			if (cls == Kl) {
				r1 = newtmp("isel", Kd, fn);
				emit(Ocast, Kd, r1, r0, R);
				*pr = r1;
			}
		}
		return;
	}
	if (rtype(r0) == RCon) {
		c = &fn->con[r0.val];
		if (k < Kw || k > Kd)
			k = Kl;
		if (c->type == CAddr)
			k = Kl;
		if (c->type == CUndef) {
			r0 = getcon(0, fn);
			c = &fn->con[r0.val];
		}
		r1 = newtmp("isel", k, fn);
		emit(Ocopy, k, r1, r0, R);
		*pr = r1;
		return;
	}
}

static Ref
mkconst(ISeq *s, Fn *fn, int cls, int64_t v)
{
	Ref r;

	r = newtmp("isel", cls, fn);
	S(s, Ocopy, cls, r, getcon(v, fn), R);
	return r;
}

/* Truncate a 64-bit value in src to a canonical zero-extended word temp. */
static Ref
trunc_kw(ISeq *s, Fn *fn, Ref src)
{
	Ref r;

	r = newtmp("isel", Kw, fn);
	S(s, Oand, Kw, r, src, getcon(0xffffffffLL, fn));
	return r;
}

static Ref
helper_call(ISeq *s, Fn *fn, char *name, Ref dst, int rescls,
	Ref *args, int *acls, int nargs)
{
	Con c;
	Ref target;
	int i, cty;

	memset(&c, 0, sizeof c);
	c.type = CAddr;
	c.sym.id = intern(name);
	target = newcon(&c, fn);
	cty = (req(dst, R) ? 0 : 1) | ((nargs & 15) << 4);
	for (i = 0; i < nargs; i++) {
		if (acls[i] == Kw) {
			/* The Wind C ABI passes words sign-extended. */
			Ref t;

			t = newtmp("isel", Kl, fn);
			S(s, Oextsw, Kl, t, args[i], R);
			S(s, Ocopy, Kl, TMP(RNR1 + i), t, R);
		} else
			S(s, Ocopy, acls[i], TMP(RNR1 + i), args[i], R);
	}
	S(s, Ocall, 0, R, target, CALL(cty));
	if (!req(dst, R)) {
		if (rescls == Kw) {
			/* Restore the zero-extended QBE word form. */
			Ref rv;

			rv = newtmp("isel", Kw, fn);
			S(s, Ocopy, Kw, rv, TMP(RNR1), R);
			S(s, Oand, Kw, dst, rv, getcon(0xffffffffLL, fn));
		} else
			S(s, Ocopy, rescls, dst, TMP(RNR1), R);
	}
	fn->leaf = 0;
	return dst;
}

static void
lower_ext_result(ISeq *s, Fn *fn, Ref raw, int width, int signed_ext,
	Ref to, int rescls)
{
	Ref x, xk, sign, mask, hi;

	if (width < 8) {
		x = newtmp("isel", Kl, fn);
		S(s, Oand, Kl, x, raw,
			getcon((int64_t)((1ULL << (width * 8)) - 1), fn));
	} else
		x = raw;

	if (!signed_ext) {
		if (rescls == Kw)
			S(s, Oand, Kw, to, x, getcon(0xffffffffLL, fn));
		else
			S(s, Ocopy, Kl, to, x, R);
		return;
	}
	if (rescls == Kw) {
		if (width == 4) {
			S(s, Oand, Kw, to, x, getcon(0xffffffffLL, fn));
			return;
		}
		xk = newtmp("isel", Kw, fn);
		S(s, Oand, Kw, xk, x, getcon(0xffffffffLL, fn));
		sign = newtmp("isel", Kw, fn);
		S(s, Oshr, Kw, sign, xk, getcon(width * 8 - 1, fn));
		mask = newtmp("isel", Kw, fn);
		S(s, Osub, Kw, mask, getcon(0, fn), sign);
		hi = newtmp("isel", Kw, fn);
		S(s, Oshl, Kw, hi, mask, getcon(width * 8, fn));
		S(s, Oor, Kw, to, xk, hi);
		return;
	}
	sign = newtmp("isel", Kl, fn);
	S(s, Oshr, Kl, sign, x, getcon(width * 8 - 1, fn));
	mask = newtmp("isel", Kl, fn);
	S(s, Osub, Kl, mask, getcon(0, fn), sign);
	hi = newtmp("isel", Kl, fn);
	S(s, Oshl, Kl, hi, mask, getcon(width * 8, fn));
	S(s, Oor, Kl, to, x, hi);
}

static void
lower_load(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref addr, wa, bo, t1, t2, w, v;
	int width, sgn;

	switch (i.op) {
	case Oloadsb: width = 1; sgn = 1; break;
	case Oloadub: width = 1; sgn = 0; break;
	case Oloadsh: width = 2; sgn = 1; break;
	case Oloaduh: width = 2; sgn = 0; break;
	case Oloadsw: width = 4; sgn = 1; break;
	case Oloaduw: width = 4; sgn = 0; break;
	case Oload:
		width = KWIDE(i.cls) ? 8 : 4;
		sgn = 0;
		break;
	default:
		die("invalid load op");
		return;
	}
	addr = seq_addr(&s, fn, i.arg[0]);
	if (width == 8) {
		S(&s, Oload, i.cls, i.to, addr, R);
		flush(&s, fn);
		return;
	}

	t1 = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, t1, addr, getcon(3, fn));
	wa = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, wa, t1, getcon(3, fn));
	t2 = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, t2, addr, getcon(61, fn));
	bo = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, bo, t2, getcon(58, fn));
	w = newtmp("isel", Kl, fn);
	S(&s, Oload, Kl, w, wa, R);
	v = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, v, w, bo);
	lower_ext_result(&s, fn, v, width, sgn, i.to, i.cls);
	flush(&s, fn);
}

static void
lower_store(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref addr, val, vkl, wa, bo, t1, t2, old, vmasked, vshift;
	Ref mshift, nmshift, oldclear, newword;
	int width;
	int64_t mask;

	switch (i.op) {
	case Ostoreb: width = 1; break;
	case Ostoreh: width = 2; break;
	case Ostorew:
	case Ostores: width = 4; break;
	case Ostorel:
	case Ostored: width = 8; break;
	default:
		die("invalid store op");
		return;
	}
	addr = seq_addr(&s, fn, i.arg[1]);
	val = i.arg[0];
	if (width == 8) {
		S(&s, Ostorel, Kl, R, val, addr);
		flush(&s, fn);
		return;
	}
	mask = (1LL << (width * 8)) - 1;
	vkl = newtmp("isel", Kl, fn);
	S(&s, Oextuw, Kl, vkl, val, R);
	t1 = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, t1, addr, getcon(3, fn));
	wa = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, wa, t1, getcon(3, fn));
	t2 = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, t2, addr, getcon(61, fn));
	bo = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, bo, t2, getcon(58, fn));
	old = newtmp("isel", Kl, fn);
	S(&s, Oload, Kl, old, wa, R);
	vmasked = newtmp("isel", Kl, fn);
	S(&s, Oand, Kl, vmasked, vkl, getcon(mask, fn));
	vshift = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, vshift, vmasked, bo);
	mshift = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, mshift, getcon(mask, fn), bo);
	nmshift = newtmp("isel", Kl, fn);
	S(&s, Oxor, Kl, nmshift, mshift, getcon(-1, fn));
	oldclear = newtmp("isel", Kl, fn);
	S(&s, Oand, Kl, oldclear, old, nmshift);
	newword = newtmp("isel", Kl, fn);
	S(&s, Oor, Kl, newword, oldclear, vshift);
	S(&s, Ostorel, Kl, R, newword, wa);
	flush(&s, fn);
}

static void
lower_sar(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref val, amt, m, sign, mask, low, up, t, k, tmp, se, x;

	val = i.arg[0];
	amt = i.arg[1];
	if (i.cls == Kw) {
		x = newtmp("isel", Kl, fn);
		S(&s, Oextuw, Kl, x, val, R);
		sign = newtmp("isel", Kl, fn);
		S(&s, Oshr, Kl, sign, x, getcon(31, fn));
		mask = newtmp("isel", Kl, fn);
		S(&s, Osub, Kl, mask, getcon(0, fn), sign);
		t = newtmp("isel", Kl, fn);
		S(&s, Oshl, Kl, t, mask, getcon(32, fn));
		se = newtmp("isel", Kl, fn);
		S(&s, Oor, Kl, se, x, t);
		val = se;
		m = newtmp("isel", Kw, fn);
		S(&s, Oand, Kw, m, amt, getcon(31, fn));
	} else {
		m = newtmp("isel", Kw, fn);
		S(&s, Oand, Kw, m, amt, getcon(63, fn));
	}

	sign = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, sign, val, getcon(63, fn));
	mask = newtmp("isel", Kl, fn);
	S(&s, Osub, Kl, mask, getcon(0, fn), sign);

	low = newtmp("isel", Kl, fn);
	S(&s, Oshr, Kl, low, val, m);

	k = newtmp("isel", Kw, fn);
	S(&s, Osub, Kw, k, getcon(63, fn), m);
	t = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, t, mask, k);
	up = newtmp("isel", Kl, fn);
	S(&s, Oshl, Kl, up, t, getcon(1, fn));

	tmp = newtmp("isel", Kl, fn);
	S(&s, Oor, Kl, tmp, low, up);
	if (i.cls == Kw) {
		Ref r = trunc_kw(&s, fn, tmp);
		S(&s, Ocopy, Kw, i.to, r, R);
	} else {
		S(&s, Ocopy, Kl, i.to, tmp, R);
	}
	flush(&s, fn);
}

static void
lower_ext_small(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref x, r, sign, mask, hi, xm;
	int width, sgn;

	switch (i.op) {
	case Oextsb: width = 1; sgn = 1; break;
	case Oextub: width = 1; sgn = 0; break;
	case Oextsh: width = 2; sgn = 1; break;
	case Oextuh: width = 2; sgn = 0; break;
	default: die("invalid extension"); return;
	}
	if (i.cls == Kl) {
		x = newtmp("isel", Kl, fn);
		S(&s, Oextuw, Kl, x, i.arg[0], R);
		lower_ext_result(&s, fn, x, width, sgn, i.to, Kl);
	} else {
		x = newtmp("isel", Kw, fn);
		S(&s, Oand, Kw, x, i.arg[0], getcon(0xffffffffLL, fn));
		if (!sgn) {
			r = newtmp("isel", Kw, fn);
			S(&s, Oand, Kw, r, x,
				getcon((int64_t)((1ULL << (width * 8)) - 1), fn));
			S(&s, Ocopy, Kw, i.to, r, R);
		} else {
			xm = newtmp("isel", Kw, fn);
			S(&s, Oand, Kw, xm, x,
				getcon((int64_t)((1ULL << (width * 8)) - 1), fn));
			sign = newtmp("isel", Kw, fn);
			S(&s, Oshr, Kw, sign, xm, getcon(width * 8 - 1, fn));
			mask = newtmp("isel", Kw, fn);
			S(&s, Osub, Kw, mask, getcon(0, fn), sign);
			hi = newtmp("isel", Kw, fn);
			S(&s, Oshl, Kw, hi, mask, getcon(width * 8, fn));
			S(&s, Oor, Kw, i.to, xm, hi);
		}
	}
	flush(&s, fn);
}

static void
lower_floatop(Ins i, Fn *fn)
{
	ISeq s = {0};
	char *name;
	Ref args[2];
	int acls[2], nargs, k;

	k = i.cls;
	if (k != Ks && k != Kd)
		die("bad float class");
	nargs = 2;
	args[0] = i.arg[0];
	args[1] = i.arg[1];
	acls[0] = k;
	acls[1] = k;
	switch (i.op) {
	case Oadd: name = k == Ks ? "__addsf3" : "__adddf3"; break;
	case Osub: name = k == Ks ? "__subsf3" : "__subdf3"; break;
	case Omul: name = k == Ks ? "__mulsf3" : "__muldf3"; break;
	case Odiv: name = k == Ks ? "__divsf3" : "__divdf3"; break;
	case Oneg:
		nargs = 1;
		name = k == Ks ? "__negsf2" : "__negdf2";
		break;
	default:
		die("bad float op");
		return;
	}
	helper_call(&s, fn, name, i.to, k, args, acls, nargs);
	flush(&s, fn);
}

static void
lower_muldiv(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref args[2], a, b, res;
	int acls[2], nargs;
	char *name;

	if (KBASE(i.cls) == 1) {
		lower_floatop(i, fn);
		return;
	}
	nargs = 2;
	if (i.op == Omul)
		name = "__wind_rt_mul64";
	else if (i.op == Oudiv)
		name = "__wind_rt_udiv64";
	else if (i.op == Ourem)
		name = "__wind_rt_umod64";
	else if (i.op == Odiv)
		name = "__wind_rt_sdiv64";
	else if (i.op == Orem)
		name = "__wind_rt_smod64";
	else {
		die("bad mul/div op");
		return;
	}

	if (i.cls == Kw) {
		if (i.op == Odiv || i.op == Orem) {
			a = newtmp("isel", Kl, fn);
			S(&s, Oextsw, Kl, a, i.arg[0], R);
			b = newtmp("isel", Kl, fn);
			S(&s, Oextsw, Kl, b, i.arg[1], R);
		} else {
			a = newtmp("isel", Kl, fn);
			S(&s, Oextuw, Kl, a, i.arg[0], R);
			b = newtmp("isel", Kl, fn);
			S(&s, Oextuw, Kl, b, i.arg[1], R);
		}
		args[0] = a; acls[0] = Kl;
		args[1] = b; acls[1] = Kl;
		res = newtmp("isel", Kl, fn);
		helper_call(&s, fn, name, res, Kl, args, acls, nargs);
		res = trunc_kw(&s, fn, res);
		S(&s, Ocopy, Kw, i.to, res, R);
	} else {
		args[0] = i.arg[0]; acls[0] = Kl;
		args[1] = i.arg[1]; acls[1] = Kl;
		helper_call(&s, fn, name, i.to, Kl, args, acls, nargs);
	}
	flush(&s, fn);
}

static void
lower_float_conv(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref args[1], res;
	int acls[1], nargs;
	char *name;
	int rc;

	rc = i.cls;
	nargs = 1;
	args[0] = i.arg[0];
	switch (i.op) {
	case Oexts: acls[0] = Ks; break;
	case Otruncd: acls[0] = Kd; break;
	case Ostosi: case Ostoui: acls[0] = Ks; break;
	case Odtosi: case Odtoui: acls[0] = Kd; break;
	case Oswtof: case Ouwtof: acls[0] = Kw; break;
	case Osltof: case Oultof: acls[0] = Kl; break;
	default: die("bad conversion"); return;
	}
	res = i.to;
	switch (i.op) {
	case Oexts:
		name = "__extendsfdf2"; rc = Kd; break;
	case Otruncd:
		name = "__truncdfsf2"; rc = Ks; break;
	case Ostosi:
		name = i.cls == Kw ? "__fixsfsi" : "__fixsfdi"; break;
	case Ostoui:
		name = i.cls == Kw ? "__fixunssfsi" : "__fixunssfdi"; break;
	case Odtosi:
		name = i.cls == Kw ? "__fixdfsi" : "__fixdfdi"; break;
	case Odtoui:
		name = i.cls == Kw ? "__fixunsdfsi" : "__fixunsdfdi"; break;
	case Oswtof:
		name = i.cls == Ks ? "__floatsisf" : "__floatsidf"; break;
	case Ouwtof:
		name = i.cls == Ks ? "__floatunsisf" : "__floatunsidf"; break;
	case Osltof:
		name = i.cls == Ks ? "__floatdisf" : "__floatdidf"; break;
	case Oultof:
		name = i.cls == Ks ? "__floatundisf" : "__floatundidf"; break;
	default:
		die("bad conversion"); return;
	}
	helper_call(&s, fn, name, res, rc, args, acls, nargs);
	flush(&s, fn);
}

static void
lower_icmp(Ins i, Fn *fn)
{
	ISeq s = {0};
	int ck, cc, ucc, op;
	Ref c, a, b;

	iscmp(i.op, &ck, &cc);
	if (cc == Cieq || cc == Cine || cc == Ciult || cc == Ciugt ||
	    cc == Ciule || cc == Ciuge) {
		emiti(i);
		{
			Ins *i0 = curi;
			fixarg(&i0->arg[0], ck, i0, fn);
			fixarg(&i0->arg[1], ck, i0, fn);
		}
		return;
	}
	switch (cc) {
	case Cislt: ucc = Ciult; break;
	case Cisgt: ucc = Ciugt; break;
	case Cisle: ucc = Ciule; break;
	case Cisge: ucc = Ciuge; break;
	default: die("bad int cmp"); return;
	}
	c = mkconst(&s, fn, ck, ck == Kw ? 0x80000000LL :
		(int64_t)0x8000000000000000ULL);
	a = newtmp("isel", ck, fn);
	S(&s, Oxor, ck, a, i.arg[0], c);
	b = newtmp("isel", ck, fn);
	S(&s, Oxor, ck, b, i.arg[1], c);
	op = (ck == Kw ? Ocmpw : Ocmpl) + ucc;
	S(&s, op, i.cls, i.to, a, b);
	flush(&s, fn);
}

static void
lower_fcmp(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ref args[2], res, t;
	int acls[2], ck, cc;
	char *name;
	int isd;

	iscmp(i.op, &ck, &cc);
	isd = ck == Kd;
	cc -= NCmpI;
	args[0] = i.arg[0];
	args[1] = i.arg[1];
	acls[0] = ck;
	acls[1] = ck;
	switch (cc) {
	case Cfeq:
		name = isd ? "__eqdf2" : "__eqsf2";
		break;
	case Cfne:
		name = isd ? "__eqdf2" : "__eqsf2";
		break;
	case Cflt:
		name = isd ? "__ltdf2" : "__ltsf2";
		break;
	case Cfle:
		name = isd ? "__ledf2" : "__lesf2";
		break;
	case Cfgt:
		name = isd ? "__gtdf2" : "__gtsf2";
		break;
	case Cfge:
		name = isd ? "__gedf2" : "__gesf2";
		break;
	case Cfo:
	case Cfuo:
		name = isd ? "__unorddf2" : "__unordsf2";
		break;
	default:
		die("bad float cmp"); return;
	}
	res = newtmp("isel", Kl, fn);
	helper_call(&s, fn, name, res, Kl, args, acls, 2);
	switch (cc) {
	case Cfeq:
		S(&s, Oceql, i.cls, i.to, res, getcon(0, fn));
		break;
	case Cfne:
		S(&s, Ocnel, i.cls, i.to, res, getcon(0, fn));
		break;
	case Cflt:
		S(&s, Oshr, i.cls, i.to, res, getcon(31, fn));
		break;
	case Cfle:
		S(&s, Ocnel, i.cls, i.to, res, getcon(1, fn));
		break;
	case Cfgt:
		S(&s, Oceql, i.cls, i.to, res, getcon(1, fn));
		break;
	case Cfge:
		t = newtmp("isel", i.cls, fn);
		S(&s, Oshr, i.cls, t, res, getcon(31, fn));
		S(&s, Osub, i.cls, i.to, getcon(1, fn), t);
		break;
	case Cfo:
		S(&s, Oceql, i.cls, i.to, res, getcon(0, fn));
		break;
	case Cfuo:
		S(&s, Ocnel, i.cls, i.to, res, getcon(0, fn));
		break;
	}
	flush(&s, fn);
}

static void
sel(Ins i, Fn *fn)
{
	ISeq s = {0};
	Ins *i0;
	Ref a, b, c, r, r0, r1;
	int64_t sz;

	if (INRANGE(i.op, Oalloc, Oalloc1)) {
		fn->dynalloc = 1;
		if (rtype(i.arg[0]) == RCon) {
			sz = fn->con[i.arg[0].val].bits.i;
			if (sz < 0 || sz >= INT_MAX - 15)
				err("invalid alloc size %"PRId64, sz);
			sz = (sz + 15) & -16LL;
			S(&s, Osalloc, Kl, i.to, getcon(sz, fn), R);
		} else {
			r1 = newtmp("isel", Kl, fn);
			r0 = newtmp("isel", Kl, fn);
			S(&s, Oadd, Kl, r1, i.arg[0], getcon(15, fn));
			S(&s, Oand, Kl, r0, r1, getcon(-16, fn));
			S(&s, Osalloc, Kl, i.to, r0, R);
		}
		flush(&s, fn);
		return;
	}
	if (i.op == Onop || i.op == Odbgloc)
		return;
	if (i.op == Ocall) {
		emiti(i);
		return;
	}
	if (i.op == Osalloc) {
		emiti(i);
		i0 = curi;
		fixarg(&i0->arg[0], Kl, i0, fn);
		return;
	}
	if (isload(i.op)) {
		lower_load(i, fn);
		return;
	}
	if (isstore(i.op)) {
		lower_store(i, fn);
		return;
	}
	{
		int ck, cc;
		if (iscmp(i.op, &ck, &cc)) {
			if (KBASE(ck) == 1)
				lower_fcmp(i, fn);
			else
				lower_icmp(i, fn);
			return;
		}
	}

	switch (i.op) {
	case Oadd:
	case Osub:
	case Omul:
	case Odiv:
		if (KBASE(i.cls) == 1) {
			lower_floatop(i, fn);
			return;
		}
		if (i.op == Omul || i.op == Odiv) {
			lower_muldiv(i, fn);
			return;
		}
		emiti(i);
		i0 = curi;
		fixarg(&i0->arg[0], i.cls, i0, fn);
		fixarg(&i0->arg[1], i.cls, i0, fn);
		return;
	case Oudiv:
	case Ourem:
	case Orem:
		lower_muldiv(i, fn);
		return;
	case Oneg:
		if (KBASE(i.cls) == 1) {
			lower_floatop(i, fn);
			return;
		}
		S(&s, Osub, i.cls, i.to, getcon(0, fn), i.arg[0]);
		flush(&s, fn);
		return;
	case Oand:
	case Oor:
	case Oxor:
		emiti(i);
		i0 = curi;
		fixarg(&i0->arg[0], i.cls, i0, fn);
		fixarg(&i0->arg[1], i.cls, i0, fn);
		return;
	case Oshl:
	case Oshr:
		emiti(i);
		i0 = curi;
		fixarg(&i0->arg[0], i.cls, i0, fn);
		fixarg(&i0->arg[1], Kw, i0, fn);
		return;
	case Osar:
		lower_sar(i, fn);
		return;
	case Oextuw:
	case Oextsw:
		emiti(i);
		i0 = curi;
		fixarg(&i0->arg[0], Kw, i0, fn);
		return;
	case Oextsb:
	case Oextub:
	case Oextsh:
	case Oextuh:
		lower_ext_small(i, fn);
		return;
	case Ocast:
		emiti(i);
		i0 = curi;
		fixarg(&i0->arg[0], argcls(i0, 0), i0, fn);
		return;
	case Oexts:
	case Otruncd:
	case Ostosi:
	case Ostoui:
	case Odtosi:
	case Odtoui:
	case Oswtof:
	case Ouwtof:
	case Osltof:
	case Oultof:
		lower_float_conv(i, fn);
		return;
	case Ocopy:
		emiti(i);
		i0 = curi;
		if (i0->cls >= Kw && i0->cls <= Kd)
			fixarg(&i0->arg[0], i0->cls, i0, fn);
		return;
	case Oaddr:
		emiti(i);
		return;
	case Oalloc4:
	case Oalloc8:
	case Oalloc16:
		die("alloc should have been lowered");
		return;
	default:
		die("wind isel: unhandled op %s", optab[i.op].name);
		return;
	}
	(void)a; (void)b; (void)c; (void)r;
}

static void
seljmp(Blk *b, Fn *fn)
{
	if (b->jmp.type == Jjnz)
		fixarg(&b->jmp.arg, Kw, 0, fn);
}

void
wind_isel(Fn *fn)
{
	Blk *b, **sb;
	Ins *i;
	Phi *p;
	uint n;
	int al, au, nbytes;
	int64_t sz, units;

	/* assign slots to fast allocs in the entry block */
	b = fn->start;
	for (al = Oalloc, nbytes = 4; al <= Oalloc1; al++, nbytes *= 2)
		for (i = b->ins; i < &b->ins[b->nins]; i++) {
			if (i->op != al)
				continue;
			if (rtype(i->arg[0]) != RCon)
				continue;
			sz = fn->con[i->arg[0].val].bits.i;
			if (sz < 0 || sz >= INT_MAX - 15)
				err("invalid alloc size %"PRId64, sz);
			sz = (sz + nbytes - 1) & -(int64_t)nbytes;
			units = sz / 4;
			if (units < 1)
				units = 1;
			au = nbytes / 4;
			if (fn->slot % au)
				fn->slot += au - (fn->slot % au);
			if (units > INT_MAX - fn->slot)
				die("alloc too large");
			fn->tmp[i->to.val].slot = fn->slot;
			fn->slot += (int)units;
			*i = (Ins){.op = Onop};
		}

	for (b = fn->start; b; b = b->link) {
		curi = &insb[NIns];
		for (sb = (Blk*[3]){b->s1, b->s2, 0}; *sb; sb++)
			for (p = (*sb)->phi; p; p = p->link) {
				for (n = 0; p->blk[n] != b; n++)
					assert(n + 1 < p->narg);
				fixarg(&p->arg[n], p->cls, 0, fn);
			}
		seljmp(b, fn);
		for (i = &b->ins[b->nins]; i != b->ins;)
			sel(*--i, fn);
		idup(b, curi, &insb[NIns] - curi);
	}

	/* align the local area to 16 bytes before spill allocates slots */
	fn->slot = (fn->slot + 3) & ~3;

	if (debug['I']) {
		fprintf(stderr, "\n> After Wind instruction selection:\n");
		printfn(fn, stderr);
	}
}
