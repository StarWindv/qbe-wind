#include "all.h"

typedef struct E E;

struct E {
	FILE *f;
	Fn *fn;
	uint64_t frame;
	uint64_t bpr_off;
	int lr_off;
	int reg_off[32];
};

static char *rname[32] = {
	[RMR] = "MR",
	[RNR1] = "NR1", [RNR2] = "NR2", [RNR3] = "NR3",
	[RNR4] = "NR4", [RNR5] = "NR5", [RNR6] = "NR6",
	[RNR7] = "NR7",
	[RNR8] = "NR8", [RNR9] = "NR9", [RNRA] = "NRA",
	[RTPR] = "TPR", [RBPR] = "BPR", [RLR] = "LR",
	[RNIP] = "NIP", [RFPR] = "FPR",
};


char *
wind_symdup(char *name)
{
	char *out, *p;
	const char *s;
	size_t len, i;

	s = name;
	len = strlen(name);
	if (len >= 2 && s[0] == '"' && s[len - 1] == '"') {
		s++;
		len -= 2;
	}
	out = malloc(len + 3);
	if (!out)
		die("out of memory");
	p = out;
	for (i = 0; i < len; i++) {
		unsigned char c = (unsigned char)s[i];
		if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
		    (c >= '0' && c <= '9') || c == '_')
			*p++ = (char)c;
		else
			*p++ = '_';
	}
	if (p == out)
		*p++ = '_';
	if (*out >= '0' && *out <= '9') {
		memmove(out + 1, out, (size_t)(p - out));
		out[0] = '_';
		p++;
	}
	*p = '\0';
	return out;
}

void
wind_emit_name(FILE *f, char *name)
{
	char *s = wind_symdup(name);
	fputs(s, f);
	free(s);
}

static char *
regname(Ref r)
{
	assert(rtype(r) == RTmp);
	assert(r.val < Tmp0);
	assert(rname[r.val] != 0);
	return rname[r.val];
}

static void
emit_loadcon(FILE *f, Con *c, int cls, char *dst)
{
	uint64_t v;
	int i, started;

	if (c->type == CAddr) {
		fputs("    ADDR ", f);
		wind_emit_name(f, str(c->sym.id));
		fprintf(f, " %s\n", dst);
		if (c->bits.i > 0) {
			uint64_t off = (uint64_t)c->bits.i;
			if (off <= 0xffffffffULL)
				fprintf(f, "    SADD %"PRIu64", %s %s\n",
					off, dst, dst);
			else {
				emit_loadcon(f, &(Con){.type = CBits,
					.bits.i = (int64_t)off}, Kl, "FPR");
				fprintf(f, "    SADD FPR, %s %s\n", dst, dst);
			}
		} else if (c->bits.i < 0) {
			uint64_t off = (uint64_t)(-c->bits.i);
			if (off <= 0xffffffffULL)
				fprintf(f, "    SSUB %s, %"PRIu64" %s\n",
					dst, off, dst);
			else {
				emit_loadcon(f, &(Con){.type = CBits,
					.bits.i = (int64_t)off}, Kl, "FPR");
				fprintf(f, "    SSUB %s, FPR %s\n", dst, dst);
			}
		}
		return;
	}
	if (c->type == CUndef)
		v = 0;
	else if (cls == Kw || cls == Ks)
		v = (uint64_t)(uint32_t)c->bits.i;
	else
		v = (uint64_t)c->bits.i;

	if (v == 0) {
		fprintf(f, "    SSUB %s, %s %s\n", dst, dst, dst);
		return;
	}
	if (v <= 0xffffffffULL) {
		fprintf(f, "    SSUB %s, %s %s\n", dst, dst, dst);
		fprintf(f, "    SADD %"PRIu64", %s %s\n", v, dst, dst);
		return;
	}
	started = 0;
	for (i = 3; i >= 0; i--) {
		uint64_t chunk = (v >> (i * 16)) & 0xffffULL;
		if (!started) {
			if (chunk == 0)
				continue;
			fprintf(f, "    SSUB %s, %s %s\n", dst, dst, dst);
			fprintf(f, "    SADD %"PRIu64", %s %s\n", chunk, dst, dst);
			started = 1;
		} else {
			fprintf(f, "    LSFT 16, %s %s\n", dst, dst);
			if (chunk != 0)
				fprintf(f, "    SADD %"PRIu64", %s %s\n",
					chunk, dst, dst);
		}
	}
	if (!started)
		fprintf(f, "    SSUB %s, %s %s\n", dst, dst, dst);
}

static void
emit_addimm(FILE *f, char *dst, uint64_t off)
{
	if (off == 0)
		return;
	if (off <= 0xffffffffULL) {
		fprintf(f, "    SADD %"PRIu64", %s %s\n", off, dst, dst);
		return;
	}
	emit_loadcon(f, &(Con){.type = CBits, .bits.i = (int64_t)off}, Kl, "FPR");
	fprintf(f, "    SADD FPR, %s %s\n", dst, dst);
}

static uint64_t
slot_off(Ref r, E *e)
{
	int s;

	assert(rtype(r) == RSlot);
	s = rsval(r);
	if (s < 0)
		return e->frame + 8ULL * (uint64_t)(-s - 1);
	return 4ULL * (uint64_t)s;
}

static void
emit_eff_addr(Ref r, char *reg, E *e)
{
	FILE *f = e->f;

	switch (rtype(r)) {
	case RTmp:
		if (strcmp(regname(r), reg) != 0)
			fprintf(f, "    COPY %s %s\n", regname(r), reg);
		break;
	case RSlot: {
		uint64_t off = slot_off(r, e);
		fprintf(f, "    COPY BPR %s\n", reg);
		emit_addimm(f, reg, off);
		break;
	}
	case RCon:
		emit_loadcon(f, &e->fn->con[r.val], Kl, reg);
		break;
	default:
		die("invalid memory address in wind emit");
	}
}

static int wuid;

static void
emit_load8(Ref addr, char *dst, E *e)
{
	FILE *f = e->f;

	if (rtype(addr) == RSlot) {
		emit_eff_addr(addr, "FPR", e);
		fprintf(f, "    LOAD FPR %s\n", dst);
		return;
	}
	emit_eff_addr(addr, "FPR", e);
	fputs("    COPY FPR NR7\n", f);
	fputs("    LSFT 61, NR7 NR7\n", f);
	fputs("    LRSFT 58, NR7 NR7\n", f);
	fprintf(f, "    JZ NR7 Lwu%d_a\n", wuid);
	fputs("    LRSFT 3, FPR FPR\n", f);
	fputs("    LSFT 3, FPR FPR\n", f);
	fprintf(f, "    LOAD FPR %s\n", dst);
	fprintf(f, "    LRSFT NR7, %s %s\n", dst, dst);
	fputs("    SADD 8, FPR FPR\n", f);
	fputs("    LOAD FPR FPR\n", f);
	fputs("    SSUB 64, NR7 NR7\n", f);
	fputs("    LSFT NR7, FPR FPR\n", f);
	fprintf(f, "    NANDT %s, %s %s\n", dst, dst, dst);
	fputs("    NANDT FPR, FPR FPR\n", f);
	fprintf(f, "    NANDT %s, FPR %s\n", dst, dst);
	fprintf(f, "    JMP Lwu%d_d\n", wuid);
	fprintf(f, "Lwu%d_a:\n", wuid);
	fprintf(f, "    LOAD FPR %s\n", dst);
	fprintf(f, "Lwu%d_d:\n", wuid);
	wuid++;
}

static void
emit_store8(Ref addr, char *src, E *e)
{
	FILE *f = e->f;

	if (rtype(addr) == RSlot) {
		emit_eff_addr(addr, "FPR", e);
		fprintf(f, "    STR %s FPR\n", src);
		return;
	}
	emit_eff_addr(addr, "FPR", e);
	fputs("    COPY FPR NR7\n", f);
	fputs("    LSFT 61, NR7 NR7\n", f);
	fputs("    LRSFT 58, NR7 NR7\n", f);
	fprintf(f, "    JZ NR7 Lwu%d_a\n", wuid);
	/* low word: keep low b bits, insert src << b */
	emit_eff_addr(addr, "FPR", e);
	fputs("    LRSFT 3, FPR FPR\n", f);
	fputs("    LSFT 3, FPR FPR\n", f);
	fputs("    LOAD FPR FPR\n", f);
	fputs("    SSUB 64, NR7 NR7\n", f);
	fputs("    LSFT NR7, FPR FPR\n", f);
	fputs("    LRSFT NR7, FPR FPR\n", f);
	fputs("    SSUB 64, NR7 NR7\n", f);
	fprintf(f, "    LSFT NR7, %s NR7\n", src);
	fputs("    NANDT FPR, FPR FPR\n", f);
	fputs("    NANDT NR7, NR7 NR7\n", f);
	fputs("    NANDT FPR, NR7 FPR\n", f);
	emit_eff_addr(addr, "NR7", e);
	fputs("    LRSFT 3, NR7 NR7\n", f);
	fputs("    LSFT 3, NR7 NR7\n", f);
	fputs("    STR FPR NR7\n", f);
	/* high word: keep high bits, insert src >> (64-b) */
	emit_eff_addr(addr, "FPR", e);
	fputs("    LRSFT 3, FPR FPR\n", f);
	fputs("    LSFT 3, FPR FPR\n", f);
	fputs("    SADD 8, FPR FPR\n", f);
	fputs("    LOAD FPR FPR\n", f);
	emit_eff_addr(addr, "NR7", e);
	fputs("    LSFT 61, NR7 NR7\n", f);
	fputs("    LRSFT 58, NR7 NR7\n", f);
	fputs("    LRSFT NR7, FPR FPR\n", f);
	fputs("    LSFT NR7, FPR FPR\n", f);
	fputs("    SSUB 64, NR7 NR7\n", f);
	fprintf(f, "    LRSFT NR7, %s NR7\n", src);
	fputs("    NANDT FPR, FPR FPR\n", f);
	fputs("    NANDT NR7, NR7 NR7\n", f);
	fputs("    NANDT FPR, NR7 FPR\n", f);
	emit_eff_addr(addr, "NR7", e);
	fputs("    LRSFT 3, NR7 NR7\n", f);
	fputs("    LSFT 3, NR7 NR7\n", f);
	fputs("    SADD 8, NR7 NR7\n", f);
	fputs("    STR FPR NR7\n", f);
	fprintf(f, "    JMP Lwu%d_d\n", wuid);
	fprintf(f, "Lwu%d_a:\n", wuid);
	emit_eff_addr(addr, "FPR", e);
	fprintf(f, "    STR %s FPR\n", src);
	fprintf(f, "Lwu%d_d:\n", wuid);
	wuid++;
}

static void
slot_load8(FILE *f, Ref slot, char *dst, E *e)
{
	emit_eff_addr(slot, "FPR", e);
	fprintf(f, "    LOAD FPR %s\n", dst);
}

static void
slot_store8(FILE *f, Ref slot, char *src, E *e)
{
	emit_eff_addr(slot, "FPR", e);
	fprintf(f, "    STR %s FPR\n", src);
}

static void
slot_load4(FILE *f, Ref slot, char *dst, E *e)
{
	uint64_t off = slot_off(slot, e);
	uint64_t aligned = off & ~7ULL;
	int hi = (off & 4) != 0;

	fprintf(f, "    COPY BPR FPR\n");
	emit_addimm(f, "FPR", aligned);
	fprintf(f, "    LOAD FPR %s\n", dst);
	if (hi)
		fprintf(f, "    LRSFT 32, %s %s\n", dst, dst);
	fprintf(f, "    LSFT 32, %s %s\n", dst, dst);
	fprintf(f, "    LRSFT 32, %s %s\n", dst, dst);
}

static void
slot_store4(FILE *f, Ref slot, char *src, E *e)
{
	uint64_t off = slot_off(slot, e);
	uint64_t aligned = off & ~7ULL;
	int hi = (off & 4) != 0;

	if (!hi) {
		/* all spill slots are 8 bytes wide and 8-byte aligned */
		fprintf(f, "    COPY BPR FPR\n");
		emit_addimm(f, "FPR", aligned);
		fprintf(f, "    STR %s FPR\n", src);
		return;
	}
	fprintf(f, "    COPY BPR FPR\n");
	emit_addimm(f, "FPR", aligned);
	fputs("    LOAD FPR NR7\n", f);
	fputs("    LSFT 32, NR7 NR7\n", f);
	fputs("    LRSFT 32, NR7 NR7\n", f);
	fprintf(f, "    LSFT 32, %s FPR\n", src);
	fputs("    NANDT NR7, NR7 NR7\n", f);
	fputs("    NANDT FPR, FPR FPR\n", f);
	fputs("    NANDT NR7, FPR NR7\n", f);
	fprintf(f, "    COPY BPR FPR\n");
	emit_addimm(f, "FPR", aligned);
	fputs("    STR NR7 FPR\n", f);
}

static void
emit_epilogue(E *e)
{
	FILE *f = e->f;
	int *pr;

	for (pr = wind_rclob; *pr >= 0; pr++)
		if (e->fn->reg & BIT(*pr)) {
			fprintf(f, "    COPY BPR FPR\n");
			emit_addimm(f, "FPR", (uint64_t)e->reg_off[*pr]);
			fprintf(f, "    LOAD FPR %s\n", rname[*pr]);
		}
	if (e->lr_off >= 0) {
		fprintf(f, "    COPY BPR FPR\n");
		emit_addimm(f, "FPR", (uint64_t)e->lr_off);
		fputs("    LOAD FPR LR\n", f);
	}
	/* set TPR = BPR + frame, then restore old BPR */
	if (e->frame <= 0xffffffffULL)
		fprintf(f, "    SADD %"PRIu64", BPR TPR\n", e->frame);
	else {
		emit_loadcon(f, &(Con){.type = CBits,
			.bits.i = (int64_t)e->frame}, Kl, "FPR");
		fputs("    SADD FPR, BPR TPR\n", f);
	}
	fputs("    COPY BPR FPR\n", f);
	emit_addimm(f, "FPR", e->bpr_off);
	fputs("    LOAD FPR BPR\n", f);
	fputs("    JMP LR\n", f);
}

static void
emit_prologue(E *e)
{
	FILE *f = e->f;
	int *pr;

	if (e->frame <= 0xffffffffULL)
		fprintf(f, "    SSUB TPR, %"PRIu64" TPR\n", e->frame);
	else {
		emit_loadcon(f, &(Con){.type = CBits,
			.bits.i = (int64_t)e->frame}, Kl, "FPR");
		fputs("    SSUB TPR, FPR TPR\n", f);
	}
	/* save old BPR, LR and used callee-saved registers using TPR base */
	fputs("    COPY TPR FPR\n", f);
	emit_addimm(f, "FPR", e->bpr_off);
	fputs("    STR BPR FPR\n", f);
	if (e->lr_off >= 0) {
		fputs("    COPY TPR FPR\n", f);
		emit_addimm(f, "FPR", (uint64_t)e->lr_off);
		fputs("    STR LR FPR\n", f);
	}
	for (pr = wind_rclob; *pr >= 0; pr++)
		if (e->fn->reg & BIT(*pr)) {
			fputs("    COPY TPR FPR\n", f);
			emit_addimm(f, "FPR", (uint64_t)e->reg_off[*pr]);
			fprintf(f, "    STR %s FPR\n", rname[*pr]);
		}
	fputs("    COPY TPR BPR\n", f);
}

static void
emit_cmp(Ins *i, E *e)
{
	FILE *f = e->f;
	char *dst, *a, *b;
	int cc, ck;

	if (INRANGE(i->op, Ocmpw, Ocmpw1)) {
		ck = Kw;
		cc = i->op - Ocmpw;
	} else if (INRANGE(i->op, Ocmpl, Ocmpl1)) {
		ck = Kl;
		cc = i->op - Ocmpl;
	} else
		die("invalid compare op in wind emit");
	(void)ck;
	assert(i->to.val < Tmp0);
	dst = regname(i->to);
	a = regname(i->arg[0]);
	b = regname(i->arg[1]);
	switch (cc) {
	case Cieq:
		fprintf(f, "    LGR %s, %s FPR\n", a, b);
		fprintf(f, "    LGR %s, %s NR7\n", b, a);
		fprintf(f, "    SADD FPR, NR7 %s\n", dst);
		fprintf(f, "    SSUB 1, %s %s\n", dst, dst);
		break;
	case Cine:
		fprintf(f, "    LGR %s, %s FPR\n", a, b);
		fprintf(f, "    LGR %s, %s NR7\n", b, a);
		fprintf(f, "    SADD FPR, NR7 %s\n", dst);
		break;
	case Ciult:
		fprintf(f, "    LGR %s, %s %s\n", b, a, dst);
		break;
	case Ciugt:
		fprintf(f, "    LGR %s, %s %s\n", a, b, dst);
		break;
	case Ciule:
		fprintf(f, "    LGR %s, %s %s\n", a, b, dst);
		fprintf(f, "    SSUB 1, %s %s\n", dst, dst);
		break;
	case Ciuge:
		fprintf(f, "    LGR %s, %s %s\n", b, a, dst);
		fprintf(f, "    SSUB 1, %s %s\n", dst, dst);
		break;
	default:
		die("signed compare reached wind emit");
	}
}

static void
emit_ins(Ins *i, E *e)
{
	FILE *f = e->f;
	Ref r;
	char *a, *b, *d;
	Con *c;
	int cls;

	switch (i->op) {
	case Onop:
	case Odbgloc:
		return;
	case Ocall:
		fputs("    SADD 8, NIP LR\n", f);
		if (rtype(i->arg[0]) == RCon) {
			c = &e->fn->con[i->arg[0].val];
			if (c->type != CAddr || (c->sym.type & SThr) ||
			    c->bits.i != 0)
				die("invalid direct call target");
			fputs("    JMP ", f);
			wind_emit_name(f, str(c->sym.id));
			fputc('\n', f);
		} else if (rtype(i->arg[0]) == RTmp) {
			fprintf(f, "    JMP %s\n", regname(i->arg[0]));
		} else
			die("invalid call target");
		return;
	case Ocopy:
		if (req(i->to, R))
			return;
		cls = i->cls;
		if (rtype(i->to) == RSlot) {
			char *src;
			if (rtype(i->arg[0]) == RCon) {
				emit_loadcon(f, &e->fn->con[i->arg[0].val],
					cls, "NR7");
				src = "NR7";
			} else if (rtype(i->arg[0]) == RSlot) {
				if (KWIDE(cls))
					slot_load8(f, i->arg[0], "NR7", e);
				else
					slot_load4(f, i->arg[0], "NR7", e);
				src = "NR7";
			} else {
				src = regname(i->arg[0]);
			}
			if (KWIDE(cls))
				slot_store8(f, i->to, src, e);
			else
				slot_store4(f, i->to, src, e);
			return;
		}
		d = regname(i->to);
		r = i->arg[0];
		if (rtype(r) == RCon) {
			emit_loadcon(f, &e->fn->con[r.val], cls, d);
			return;
		}
		if (rtype(r) == RSlot) {
			if (KWIDE(cls))
				slot_load8(f, r, d, e);
			else
				slot_load4(f, r, d, e);
			return;
		}
		a = regname(r);
		if (strcmp(a, d) != 0)
			fprintf(f, "    COPY %s %s\n", a, d);
		return;
	case Oadd:
	case Osub: {
		int kw = i->cls == Kw;
		a = regname(i->arg[0]);
		b = regname(i->arg[1]);
		d = regname(i->to);
		fprintf(f, "    %s %s, %s %s\n", i->op == Oadd ? "SADD" : "SSUB",
			a, b, d);
		if (kw) {
			fprintf(f, "    LSFT 32, %s %s\n", d, d);
			fprintf(f, "    LRSFT 32, %s %s\n", d, d);
		}
		return;
	}
	case Oand:
		a = regname(i->arg[0]);
		b = regname(i->arg[1]);
		d = regname(i->to);
		fprintf(f, "    NANDT %s, %s %s\n", a, b, d);
		fprintf(f, "    NANDT %s, %s %s\n", d, d, d);
		return;
	case Oor:
		a = regname(i->arg[0]);
		b = regname(i->arg[1]);
		d = regname(i->to);
		fprintf(f, "    NANDT %s, %s FPR\n", a, a);
		fprintf(f, "    NANDT %s, %s NR7\n", b, b);
		fprintf(f, "    NANDT FPR, NR7 %s\n", d);
		return;
	case Oxor:
		a = regname(i->arg[0]);
		b = regname(i->arg[1]);
		d = regname(i->to);
		fprintf(f, "    NANDT %s, %s FPR\n", a, b);
		fprintf(f, "    NANDT %s, FPR NR7\n", a);
		fprintf(f, "    NANDT %s, FPR %s\n", b, d);
		fprintf(f, "    NANDT NR7, %s %s\n", d, d);
		return;
	case Oshl:
	case Oshr: {
		int left = i->op == Oshl;
		int kw = i->cls == Kw;
		a = regname(i->arg[0]);
		b = regname(i->arg[1]);
		d = regname(i->to);
		fprintf(f, "    COPY %s FPR\n", b);
		if (kw) {
			fputs("    LSFT 59, FPR FPR\n", f);
			fputs("    LRSFT 59, FPR FPR\n", f);
		} else {
			fputs("    LSFT 58, FPR FPR\n", f);
			fputs("    LRSFT 58, FPR FPR\n", f);
		}
		fprintf(f, "    %s FPR, %s %s\n", left ? "LSFT" : "LRSFT",
			a, d);
		if (left && kw) {
			fprintf(f, "    LSFT 32, %s %s\n", d, d);
			fprintf(f, "    LRSFT 32, %s %s\n", d, d);
		}
		return;
	}
	case Oextuw:
		a = regname(i->arg[0]);
		d = regname(i->to);
		fprintf(f, "    LSFT 32, %s %s\n", a, d);
		fprintf(f, "    LRSFT 32, %s %s\n", d, d);
		return;
	case Oextsw:
		a = regname(i->arg[0]);
		d = regname(i->to);
		fprintf(f, "    LSFT 32, %s FPR\n", a);
		fputs("    LRSFT 63, FPR FPR\n", f);
		fputs("    SSUB NR7, NR7 NR7\n", f);
		fputs("    SSUB NR7, FPR NR7\n", f);
		fputs("    LSFT 32, NR7 NR7\n", f);
		fprintf(f, "    LSFT 32, %s %s\n", a, d);
		fprintf(f, "    LRSFT 32, %s %s\n", d, d);
		fprintf(f, "    NANDT %s, %s %s\n", d, d, d);
		fputs("    NANDT NR7, NR7 NR7\n", f);
		fprintf(f, "    NANDT %s, NR7 %s\n", d, d);
		return;
	case Ocast:
		a = regname(i->arg[0]);
		d = regname(i->to);
		if (strcmp(a, d) != 0)
			fprintf(f, "    COPY %s %s\n", a, d);
		return;
	case Oaddr:
		d = regname(i->to);
		assert(rtype(i->arg[0]) == RSlot);
		fputs("    COPY BPR ", f);
		fputs(d, f);
		fputc('\n', f);
		emit_addimm(f, d, slot_off(i->arg[0], e));
		return;
	case Osalloc: {
		char *size;
		if (rtype(i->arg[0]) == RCon) {
			emit_loadcon(f, &e->fn->con[i->arg[0].val], Kl, "FPR");
			size = "FPR";
		} else
			size = regname(i->arg[0]);
		fprintf(f, "    SSUB TPR, %s TPR\n", size);
		if (!req(i->to, R))
			fprintf(f, "    COPY TPR %s\n", regname(i->to));
		return;
	}
	case Oswap:
		a = regname(i->arg[0]);
		b = regname(i->arg[1]);
		if (a == b)
			return;
		fprintf(f, "    COPY %s FPR\n", a);
		fprintf(f, "    COPY %s %s\n", b, a);
		fprintf(f, "    COPY FPR %s\n", b);
		return;
	case Oload: {
		int width = KWIDE(i->cls) ? 8 : 4;
		d = regname(i->to);
		if (width == 8) {
			emit_load8(i->arg[0], d, e);
		} else {
			if (rtype(i->arg[0]) == RSlot) {
				slot_load4(f, i->arg[0], d, e);
				return;
			}
			emit_eff_addr(i->arg[0], "FPR", e);
			fputs("    COPY FPR NR7\n", f);
			fputs("    LRSFT 3, FPR FPR\n", f);
			fputs("    LSFT 3, FPR FPR\n", f);
			fputs("    LSFT 61, NR7 NR7\n", f);
			fputs("    LRSFT 58, NR7 NR7\n", f);
			fprintf(f, "    LOAD FPR %s\n", d);
			fprintf(f, "    LRSFT NR7, %s %s\n", d, d);
			fprintf(f, "    LSFT 32, %s %s\n", d, d);
			fprintf(f, "    LRSFT 32, %s %s\n", d, d);
		}
		return;
	}
	case Ostorel:
	case Ostored: {
		char *src;
		if (rtype(i->arg[0]) == RCon) {
			emit_loadcon(f, &e->fn->con[i->arg[0].val], Kl, "NR7");
			src = "NR7";
		} else if (rtype(i->arg[0]) == RSlot) {
			slot_load8(f, i->arg[0], "NR7", e);
			src = "NR7";
		} else
			src = regname(i->arg[0]);
		emit_store8(i->arg[1], src, e);
		return;
	}
	case Ostorew:
	case Ostores:
		if (rtype(i->arg[1]) != RSlot)
			die("non-slot 4-byte store in wind emit");
		if (rtype(i->arg[0]) == RCon)
			emit_loadcon(f, &e->fn->con[i->arg[0].val], Kw, "NR7");
		slot_store4(f, i->arg[1],
			rtype(i->arg[0]) == RCon ? "NR7" : regname(i->arg[0]), e);
		return;
	default: {
		int ck, cc;
		if (iscmp(i->op, &ck, &cc)) {
			emit_cmp(i, e);
			return;
		}
		fprintf(f, "    // unsupported wind op %s\n",
			optab[i->op].name ? optab[i->op].name : "?");
		return;
	}
	}
}

void
wind_emitfn(Fn *fn, FILE *out)
{
	static int id0;
	E e;
	Blk *b;
	Ins *i;
	int *pr;
	uint64_t off;
	char *label;

	e.f = out;
	e.fn = fn;
	memset(e.reg_off, 0, sizeof e.reg_off);
	off = 4ULL * (uint64_t)fn->slot;
	off = (off + 7ULL) & ~7ULL;
	e.bpr_off = off;
	off += 8;
	e.lr_off = -1;
	if (!fn->leaf) {
		e.lr_off = (int)off;
		off += 8;
	}
	for (pr = wind_rclob; *pr >= 0; pr++)
		if (fn->reg & BIT(*pr)) {
			e.reg_off[*pr] = (int)off;
			off += 8;
		}
	e.frame = (off + 15ULL) & ~15ULL;
	if (e.frame == 0)
		e.frame = 16;

	label = wind_symdup(fn->name);
	fputs("\n@[code]\n", out);
	if (fn->lnk.export)
		fputs("@[export]\n", out);
	fprintf(out, "%s:\n", label);
	free(label);

	emit_prologue(&e);

	for (b = fn->start; b; b = b->link) {
		if (b != fn->start)
			fprintf(out, "Lw%d:\n", id0 + (int)b->id);
		for (i = b->ins; i < &b->ins[b->nins]; i++)
			emit_ins(i, &e);
		switch (b->jmp.type) {
		case Jret0:
			emit_epilogue(&e);
			break;
		case Jhlt:
			fputs("    HALT\n", out);
			break;
		case Jjmp:
			if (b->s1 != b->link)
				fprintf(out, "    JMP Lw%d\n", id0 + (int)b->s1->id);
			break;
		case Jjnz: {
			char *cond;
			if (rtype(b->jmp.arg) == RSlot) {
				uint64_t soff = slot_off(b->jmp.arg, &e);
				uint64_t aligned = soff & ~7ULL;
				int hi = (soff & 4) != 0;
				fputs("    COPY BPR NR7\n", out);
				emit_addimm(out, "NR7", aligned);
				fputs("    LOAD NR7 FPR\n", out);
				if (hi)
					fputs("    LRSFT 32, FPR FPR\n", out);
				fputs("    LSFT 32, FPR FPR\n", out);
				fputs("    LRSFT 32, FPR FPR\n", out);
				cond = "FPR";
			} else if (rtype(b->jmp.arg) == RCon) {
				emit_loadcon(out, &fn->con[b->jmp.arg.val],
					Kw, "FPR");
				cond = "FPR";
			} else {
				assert(rtype(b->jmp.arg) == RTmp);
				cond = regname(b->jmp.arg);
			}
			if (b->s2 == b->link) {
				fprintf(out, "    JNZ %s Lw%d\n", cond,
					id0 + (int)b->s1->id);
			} else if (b->s1 == b->link) {
				fprintf(out, "    JZ %s Lw%d\n", cond,
					id0 + (int)b->s2->id);
			} else {
				fprintf(out, "    JNZ %s Lw%d\n", cond,
					id0 + (int)b->s1->id);
				fprintf(out, "    JMP Lw%d\n",
					id0 + (int)b->s2->id);
			}
			break;
		}
		default:
			die("unsupported jump type %d in wind emit", b->jmp.type);
		}
	}
	id0 += (int)fn->nblk;
}


