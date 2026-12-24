#include "../all.h"

typedef struct WindOp WindOp;

/* Register numbering is laid out so the allocatable GPRs are contiguous.
 * NR7 and TPR live in the allocatable range but are forced live through
 * rglob, which keeps them out of allocation while still allowing them to
 * appear as fixed operands in the lowered IR.
 */
enum WindReg {
	RMR = RXX + 1,
	RNR1, RNR2, RNR3, RNR4, RNR5, RNR6,
	RNR8, RNR9, RNRA,
	RNR7, RTPR,
	RBPR, RLR, RNIP, RFPR,

	NGPR = RTPR - RMR + 1,
	NGPS = RNR6 - RMR + 1,
	NCLR = RNRA - RNR8 + 1,
};
MAKESURE(wind_reg_not_tmp, RFPR < (int)Tmp0);

struct WindOp {
	char imm;
};

/* targ.c */
extern int wind_rsave[];
extern int wind_rclob[];

/* abi.c */
bits wind_retregs(Ref, int[2]);
bits wind_argregs(Ref, int[2]);
void wind_abi(Fn *);

/* isel.c */
void wind_isel(Fn *);

/* emit.c */
char *wind_symdup(char *);
void wind_emit_name(FILE *, char *);
void wind_emitfn(Fn *, FILE *);
void wind_emitfin(FILE *);
void wind_emitdat(Dat *, FILE *);
