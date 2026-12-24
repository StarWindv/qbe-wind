此 fork 是为了[RISC-Wind](https://github.com/starwindv/risc-wind)而做的,<br>
现在它支持`wind`后端和`x64-64-windows`,<br>
具体修改忘了, 我现在有点分不清我在[cproc-wind](https://github.com/starwindv/cproc-wind)和这里分别改了些什么东西, 它们本就是一起修改的

构建时不再需要 `config.h`, 默认目标为 `T_wind`:

```sh
make
make DEFTGT=T_amd64_win
make DEFTGT=T_amd64_sysv
```

也可以直接给编译器传 `-DDeftgt=T_wind` (或其它目标). 旧的 `config.h` 可以删除.
