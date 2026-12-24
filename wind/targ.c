#include "all.h"

WindOp wind_op[NOp] = {
#define O(op, t, x) [O##op] =
#define V(imm) { imm },
#include "../ops.h"
};

/* caller-saved allocatable registers (MR, NR1..NR6) */
int wind_rsave[] = {
	RMR, RNR1, RNR2, RNR3, RNR4, RNR5, RNR6,
	-1
};

/* callee-saved allocatable registers (BPR is the fixed frame pointer) */
int wind_rclob[] = {
	RNR8, RNR9, RNRA,
	-1
};

#define RGLOB (BIT(RNR7) | BIT(RTPR))

static int
wind_memargs(int op)
{
	(void)op;
	return 0;
}

Target T_wind = {
	.name = "wind",
	.gpr0 = RMR,
	.ngpr = NGPR,
	.fpr0 = 0,
	.nfpr = 0,
	.rglob = RGLOB,
	.nrglob = 2,
	.rsave = wind_rsave,
	.nrsave = {NGPS, 0},
	.retregs = wind_retregs,
	.argregs = wind_argregs,
	.memargs = wind_memargs,
	.abi0 = elimsb,
	.abi1 = wind_abi,
	.isel = wind_isel,
	.emitfn = wind_emitfn,
	.emitfin = wind_emitfin,
	.emitdat = wind_emitdat,
	.asloc = ".L",
	.cansel = 0,
};

MAKESURE(wind_rsave_size_ok,
	sizeof wind_rsave == (NGPS + 1) * sizeof(int));
MAKESURE(wind_rclob_size_ok,
	sizeof wind_rclob == (NCLR + 1) * sizeof(int));
