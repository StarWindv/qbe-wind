#include "all.h"

static char *
dupstr(const char *s)
{
	size_t n = strlen(s) + 1;
	char *p = malloc(n);
	if (!p)
		die("out of memory");
	memcpy(p, s, n);
	return p;
}

static void
emit_zeros(FILE *f, uint64_t n)
{
	while (n >= 8) {
		fputs("@[byte(8)]\n", f);
		n -= 8;
	}
	if (n >= 4) {
		fputs("@[byte(4)]\n", f);
		n -= 4;
	}
	if (n >= 2) {
		fputs("@[byte(2)]\n", f);
		n -= 2;
	}
	if (n)
		fprintf(f, "@[byte(%"PRIu64")]\n", n);
}

/* ------------------------------------------------------------------ */
/* Data emission                                                       */
/* ------------------------------------------------------------------ */

static struct {
	int active;
	int opened;
	uint64_t zeros;
	char *name;
	char *sec;
	int export;
	int thread;
} DD;

static uint64_t
wmask(int width)
{
	switch (width) {
	case 1: return 0xffULL;
	case 2: return 0xffffULL;
	case 4: return 0xffffffffULL;
	default: return ~0ULL;
	}
}

static int
decode_str(const char *s, unsigned char *out, int *outn)
{
	const char *p;
	int n = 0;
	size_t len = strlen(s);

	p = s;
	if (len >= 2 && p[0] == '"' && p[len - 1] == '"') {
		p++;
		s = s + len - 1;
	} else
		s = p + len;
	while (p < s) {
		unsigned char c = (unsigned char)*p++;
		if (c != '\\') {
			out[n++] = c;
			continue;
		}
		if (p >= s)
			break;
		c = (unsigned char)*p++;
		switch (c) {
		case 'n': out[n++] = '\n'; break;
		case 'r': out[n++] = '\r'; break;
		case 't': out[n++] = '\t'; break;
		case 'f': out[n++] = '\f'; break;
		case 'v': out[n++] = '\v'; break;
		case 'a': out[n++] = '\a'; break;
		case 'b': out[n++] = '\b'; break;
		case '\\': out[n++] = '\\'; break;
		case '\'': out[n++] = '\''; break;
		case '"': out[n++] = '"'; break;
		case '?': out[n++] = '?'; break;
		case 'x': {
			int v = 0, k = 0;
			while (p < s && k < 2) {
				int d;
				char h = *p;
				if (h >= '0' && h <= '9') d = h - '0';
				else if (h >= 'a' && h <= 'f') d = h - 'a' + 10;
				else if (h >= 'A' && h <= 'F') d = h - 'A' + 10;
				else break;
				v = v * 16 + d;
				p++;
				k++;
			}
			out[n++] = (unsigned char)v;
			break;
		}
		default:
			if (c >= '0' && c <= '7') {
				int v = c - '0', k = 1;
				while (p < s && k < 3 && *p >= '0' && *p <= '7') {
					v = v * 8 + (*p - '0');
					p++;
					k++;
				}
				out[n++] = (unsigned char)v;
			} else {
				out[n++] = c;
			}
			break;
		}
	}
	*outn = n;
	return n;
}

static void
dat_open(FILE *f, int initialized)
{
	fputs("@[data(init=", f);
	fputs(initialized ? "true" : "false", f);
	fputs(", permission=\"rw\"", f);
	if (DD.sec && DD.sec[0]) {
		fputs(", name=\"", f);
		fputs(DD.sec, f);
		fputc('"', f);
	}
	fputs(")]\n", f);
	if (DD.export)
		fputs("@[export]\n", f);
	wind_emit_name(f, DD.name);
	fputs(":\n", f);
}

static void
dat_emit_bytes(FILE *f, const unsigned char *bytes, int n)
{
	int i;

	for (i = 0; i < n;) {
		int chunk = n - i;
		if (chunk > 16)
			chunk = 16;
		fputs("@[byte(1)] ", f);
		for (int k = 0; k < chunk; k++) {
			if (k)
				fputs(", ", f);
			fprintf(f, "%u", (unsigned)bytes[i + k]);
		}
		fputc('\n', f);
		i += chunk;
	}
}

void
wind_emitdat(Dat *d, FILE *f)
{
	uint64_t val;
	int width;

	switch (d->type) {
	case DStart:
		free(DD.name);
		free(DD.sec);
		DD.name = dupstr(d->name);
		DD.sec = d->lnk->sec ? dupstr(d->lnk->sec) : 0;
		DD.export = d->lnk->export;
		DD.thread = d->lnk->thread;
		DD.opened = 0;
		DD.zeros = 0;
		DD.active = 1;
		if (DD.thread)
			err("thread-local data is not supported on wind");
		return;
	case DEnd:
		if (DD.opened && DD.zeros) {
			emit_zeros(f, DD.zeros);
			DD.zeros = 0;
		}
		if (!DD.opened) {
			dat_open(f, 0);
			emit_zeros(f, DD.zeros);
		}
		DD.opened = 0;
		DD.active = 0;
		free(DD.name);
		free(DD.sec);
		DD.name = 0;
		DD.sec = 0;
		return;
	case DZ:
		DD.zeros += (uint64_t)d->u.num;
		return;
	default:
		break;
	}
	if (!DD.active)
		return;
	switch (d->type) {
	case DB: width = 1; break;
	case DH: width = 2; break;
	case DW: width = 4; break;
	case DL: width = 8; break;
	default:
		die("invalid data item in wind emitdat");
		return;
	}
	if (d->isstr) {
		unsigned char buf[4096];
		int n = 0;
		int allzero = 1;
		if (width != 1)
			err("string data only supported for b");
		decode_str(d->u.str, buf, &n);
		for (int i = 0; i < n; i++)
			if (buf[i] != 0) {
				allzero = 0;
				break;
			}
		if (allzero) {
			DD.zeros += (uint64_t)n;
			return;
		}
		if (!DD.opened) {
			dat_open(f, 1);
			if (DD.zeros) {
				emit_zeros(f, DD.zeros);
				DD.zeros = 0;
			}
			DD.opened = 1;
		}
		dat_emit_bytes(f, buf, n);
		return;
	}
	if (d->isref) {
		char *nm;
		if (!DD.opened) {
			dat_open(f, 1);
			if (DD.zeros) {
				emit_zeros(f, DD.zeros);
				DD.zeros = 0;
			}
			DD.opened = 1;
		}
		nm = wind_symdup(d->u.ref.name);
		fprintf(f, "@[byte(%d)] %s", width, nm);
		if (d->u.ref.off > 0)
			fprintf(f, "+%"PRId64, d->u.ref.off);
		else if (d->u.ref.off < 0)
			fprintf(f, "%"PRId64, d->u.ref.off);
		fputc('\n', f);
		free(nm);
		return;
	}
	val = (uint64_t)d->u.num & wmask(width);
	if (val == 0) {
		DD.zeros += (uint64_t)width;
		return;
	}
	if (!DD.opened) {
		dat_open(f, 1);
		if (DD.zeros) {
			emit_zeros(f, DD.zeros);
			DD.zeros = 0;
		}
		DD.opened = 1;
	}
	fprintf(f, "@[byte(%d)] %"PRIu64"\n", width, val);
}
