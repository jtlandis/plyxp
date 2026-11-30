const std = @import("std");
const rz = @import("rigzig");
const r = @import("rbindings").r;

const fx = rz.register.FuncExport;
const exportR = rz.register.registerFunction;
const R_CallMethodDef = r.R_CallMethodDef;

const SEXP = r.SEXP;

var new_data_mask: *const fn (SEXP, SEXP) callconv(.c) SEXP = &resolveNewDataMask;

fn resolveNewDataMask(bottom: SEXP, top: SEXP) callconv(.c) SEXP {
    new_data_mask = @ptrCast(r.R_GetCCallable("rlang", "rlang_new_data_mask_3.0.0"));
    return new_data_mask(bottom, top);
}

var eval_tidy: *const fn (SEXP, SEXP, SEXP) callconv(.c) SEXP = &resolveEvalTidy;

fn resolveEvalTidy(quo: SEXP, data: SEXP, env: SEXP) callconv(.c) SEXP {
    eval_tidy = @ptrCast(r.R_GetCCallable("rlang", "rlang_eval_tidy"));
    return eval_tidy(quo, data, env);
}

var R_ctx_symbol: rz.Sym = .{ .sexp = null };
var R_group_id_symbol: rz.Sym = .{ .sexp = null };
pub fn plyxp_init() void {
    R_ctx_symbol.sexp = rz.Sym.init(".ctx_env").get_sexp();
    R_group_id_symbol.sexp = rz.Sym.init("plyxp:::ctx:::group_id").get_sexp();
}

// plyxp_manager_eval <- function(quo, env, n_groups, mask, private) {
//   chop_out <- vector("list", n_groups)
//   if (!is.null(quo_get_expr(quo))) {
//     # weird bug with eval_tidy?
//     # parent structure gets changed
//     # on.exit(env_poke_parent(top_env, baseenv()), add = TRUE)
//     ctx_env <- private$.ctx_env
//     env_mask_bind <- mask$environments@env_mask_bind
//     new_data_mask <- mask$new_data_mask
//     trans <- attr(quo, "plyxp:::transform")
//     if (!is.null(trans)) {
//       exp <- quo_get_expr(quo)
//       quo <- quo_set_expr(
//         quo,
//         expr((!!exp) |> (!!trans)())
//       )
//       if (identical(emptyenv(), quo_get_env(quo))) {
//         quo <- quo_set_env(quo, env)
//       }
//     }
//
//     data <- new_data_mask(env_mask_bind)
//     for (i in seq_len(n_groups)) {
//       ctx_env[["plyxp:::ctx:::group_id"]] <- i
//       result <- eval_tidy(quo, data = data, env = env)
//       if (!is.null(result)) {
//         chop_out[[i]] <- result
//       }
//     }
//   }
//   chop_out
// }
fn plyxp_eval_manager(quo: SEXP, env: SEXP, n_groups: i32, priv: SEXP, top: SEXP, bottom: SEXP) SEXP {
    // assume that quo is already transformed
    var prot: rz.RProt = .{};
    defer prot.unprotect();
    const list = prot.protect(rz.List.init(@intCast(n_groups)));
    const vec = list.vec();
    const ctx_env = r.R_getVar(R_ctx_symbol.get_sexp(), priv, 0);
    const group_id = rz.Integers.from_sexp(r.R_getVar(R_group_id_symbol.get_sexp(), ctx_env, 0)) catch {
        r.Rf_error("plyxp:::ctx:::group_id should be an integer");
    };
    const i: *i32 = &group_id.as_slice(i32)[0];
    i.* = 0;
    var data_mask = r.R_NilValue;
    // std.debug.print("about to enter loop\n", .{});
    for (0..(@intCast(n_groups))) |_| {
        i.* += 1;
        data_mask = new_data_mask(bottom, top);
        const result = r.PROTECT(eval_tidy(quo, data_mask, env));
        // r.PrintValue(result);
        if (r.Rf_isNull(result) == 0) {
            vec.set_elt(@intCast(i.* - 1), .{ .sexp = result });
        }
        r.UNPROTECT(1);
    }
    return list.get_sexp();
}

const register = [_]fx{ fx.new2("plyxp_eval_manager_", plyxp_eval_manager), fx.new2("init_plyxp_internals_", plyxp_init) };

const callMethods = rz.register.generateCallMethodDefs(&register);

export fn R_init_plyxp_zig(info: *r.DllInfo) void {
    const methods: [*c]const R_CallMethodDef = &callMethods;
    _ = r.R_registerRoutines(info, null, methods, null, null);
}
