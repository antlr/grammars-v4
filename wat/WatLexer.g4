/*
Copyright (c) 2019 Renata Hodovan.
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
   list of conditions and the following disclaimer.

2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.

3. Neither the name of the copyright holder nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// $antlr-format alignTrailingComments true, columnLimit 150, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine true, allowShortBlocksOnASingleLine true, minEmptyLines 0, alignSemicolons ownLine
// $antlr-format alignColons trailing, singleLineOverrulesHangingColon true, alignLexerCommands true, alignLabels true, alignTrailers true

lexer grammar WatLexer;

LPAR : '(';
RPAR : ')';

NAT        : Nat;
INT        : Int;
FLOAT      : Float;
STRING_    : String_;
I64_TYPE   : 'i64';
VALUE_TYPE : NXX | 'v128';
CONST      : NXX '.const';

FUNCREF: 'funcref';
REF_TYPE:
    'externref'
    | 'anyref'
    | 'eqref'
    | 'i31ref'
    | 'structref'
    | 'arrayref'
    | 'nullref'
    | 'nullfuncref'
    | 'nullexternref'
    | 'exnref'
    | 'nullexnref'
;
HEAP_TYPE   : 'any' | 'eq' | 'i31' | 'none' | 'nofunc' | 'exn' | 'noexn' | 'extern' | 'noextern';
MUT         : 'mut';
REF         : 'ref';
NULL_       : 'null';
REC         : 'rec';
SUB         : 'sub';
FINAL       : 'final';
STRUCT_     : 'struct';
ARRAY       : 'array';
FIELD       : 'field';
PACKED_TYPE : 'i8' | 'i16';
SHARED      : 'shared';
TAG         : 'tag';
DECLARE     : 'declare';
ITEM        : 'item';

NOP                  : 'nop';
UNREACHABLE          : 'unreachable';
DROP                 : 'drop';
BLOCK                : 'block';
LOOP                 : 'loop';
END                  : 'end';
BR                   : 'br';
BR_IF                : 'br_if';
BR_TABLE             : 'br_table';
RETURN               : 'return';
IF                   : 'if';
THEN                 : 'then';
ELSE                 : 'else';
SELECT               : 'select';
CALL                 : 'call';
CALL_INDIRECT        : 'call_indirect';
CALL_REF             : 'call_ref';
RETURN_CALL          : 'return_call';
RETURN_CALL_INDIRECT : 'return_call_indirect';
RETURN_CALL_REF      : 'return_call_ref';
BR_ON_NULL           : 'br_on_null';
BR_ON_NON_NULL       : 'br_on_non_null';
BR_ON_CAST           : 'br_on_cast';
BR_ON_CAST_FAIL      : 'br_on_cast_fail';
THROW                : 'throw';
THROW_REF            : 'throw_ref';
TRY_TABLE            : 'try_table';
CATCH                : 'catch';
CATCH_REF            : 'catch_ref';
CATCH_ALL            : 'catch_all';
CATCH_ALL_REF        : 'catch_all_ref';

LOCAL_GET  : 'local.get';
LOCAL_SET  : 'local.set';
LOCAL_TEE  : 'local.tee';
GLOBAL_GET : 'global.get';
GLOBAL_SET : 'global.set';

LOAD  : NXX '.load' (MEM_SIZE '_' SIGN)?;
STORE : NXX '.store' (MEM_SIZE)?;

OFFSET_EQ_NAT : 'offset=' Nat;
ALIGN_EQ_NAT  : 'align=' Nat;

UNARY:
    IXX '.clz'
    | IXX '.ctz'
    | IXX '.popcnt'
    | FXX '.neg'
    | FXX '.abs'
    | FXX '.sqrt'
    | FXX '.ceil'
    | FXX '.floor'
    | FXX '.trunc'
    | FXX '.nearest'
;

BINARY:
    IXX '.add'
    | IXX '.sub'
    | IXX '.mul'
    | IXX '.div_s'
    | IXX '.div_u'
    | IXX '.rem_s'
    | IXX '.rem_u'
    | IXX '.and'
    | IXX '.or'
    | IXX '.xor'
    | IXX '.shl'
    | IXX '.shr_s'
    | IXX '.shr_u'
    | IXX '.rotl'
    | IXX '.rotr'
    | FXX '.add'
    | FXX '.sub'
    | FXX '.mul'
    | FXX '.div'
    | FXX '.min'
    | FXX '.max'
    | FXX '.copysign'
;

TEST: IXX '.eqz';

COMPARE:
    IXX '.eq'
    | IXX '.ne'
    | IXX '.lt_s'
    | IXX '.lt_u'
    | IXX '.le_s'
    | IXX '.le_u'
    | IXX '.gt_s'
    | IXX '.gt_u'
    | IXX '.ge_s'
    | IXX '.ge_u'
    | FXX '.eq'
    | FXX '.ne'
    | FXX '.lt'
    | FXX '.le'
    | FXX '.gt'
    | FXX '.ge'
;

CONVERT:
    'i32.wrap_i64'
    | IXX '.trunc_f32_s'
    | IXX '.trunc_f32_u'
    | IXX '.trunc_f64_s'
    | IXX '.trunc_f64_u'
    | FXX '.convert_i32_s'
    | FXX '.convert_i32_u'
    | FXX '.convert_i64_s'
    | FXX '.convert_i64_u'
;

MEMORY_SIZE : 'memory.size';
MEMORY_GROW : 'memory.grow';

TYPE   : 'type';
FUNC   : 'func';
START_ : 'start';
PARAM  : 'param';
RESULT : 'result';
LOCAL  : 'local';
GLOBAL : 'global';
TABLE  : 'table';
MEMORY : 'memory';
ELEM   : 'elem';
DATA   : 'data';
OFFSET : 'offset';
IMPORT : 'import';
EXPORT : 'export';

MODULE : 'module';
BIN    : 'binary';
QUOTE  : 'quote';

SCRIPT                       : 'script';
REGISTER                     : 'register';
INVOKE                       : 'invoke';
GET                          : 'get';
ASSERT_MALFORMED             : 'assert_malformed';
ASSERT_INVALID               : 'assert_invalid';
ASSERT_UNLINKABLE            : 'assert_unlinkable';
ASSERT_RETURN                : 'assert_return';
ASSERT_RETURN_CANONICAL_NAN  : 'assert_return_canonical_nan';
ASSERT_RETURN_ARITHMETIC_NAN : 'assert_return_arithmetic_nan';
ASSERT_TRAP                  : 'assert_trap';
ASSERT_EXHAUSTION            : 'assert_exhaustion';
INPUT                        : 'input';
OUTPUT                       : 'output';

ANNOTATION_OPEN : '(@' (~[ \t\r\n()"]+ | String_) -> more, pushMode(ANNOTATION);
LANE_TYPE       : 'i8x16' | 'i16x8' | 'i32x4' | 'i64x2' | 'f32x4' | 'f64x2';
// WebAssembly 3.0 dotted instruction names (from wasm-tools/wast core/expr.rs).
OPCODE:
    'any.convert_extern'
    | 'array.copy'
    | 'array.fill'
    | 'array.get'
    | 'array.get_s'
    | 'array.get_u'
    | 'array.init_data'
    | 'array.init_elem'
    | 'array.len'
    | 'array.new'
    | 'array.new_data'
    | 'array.new_default'
    | 'array.new_elem'
    | 'array.new_fixed'
    | 'array.set'
    | 'data.drop'
    | 'elem.drop'
    | 'extern.convert_any'
    | 'f32.abs'
    | 'f32.add'
    | 'f32.ceil'
    | 'f32.const'
    | 'f32.convert_i32_s'
    | 'f32.convert_i32_u'
    | 'f32.convert_i64_s'
    | 'f32.convert_i64_u'
    | 'f32.copysign'
    | 'f32.div'
    | 'f32.eq'
    | 'f32.floor'
    | 'f32.ge'
    | 'f32.gt'
    | 'f32.le'
    | 'f32.load'
    | 'f32.lt'
    | 'f32.max'
    | 'f32.min'
    | 'f32.mul'
    | 'f32.ne'
    | 'f32.nearest'
    | 'f32.neg'
    | 'f32.sqrt'
    | 'f32.store'
    | 'f32.sub'
    | 'f32.trunc'
    | 'f32x4.abs'
    | 'f32x4.add'
    | 'f32x4.ceil'
    | 'f32x4.convert_i32x4_s'
    | 'f32x4.convert_i32x4_u'
    | 'f32x4.demote_f64x2_zero'
    | 'f32x4.div'
    | 'f32x4.eq'
    | 'f32x4.extract_lane'
    | 'f32x4.floor'
    | 'f32x4.ge'
    | 'f32x4.gt'
    | 'f32x4.le'
    | 'f32x4.lt'
    | 'f32x4.max'
    | 'f32x4.min'
    | 'f32x4.mul'
    | 'f32x4.ne'
    | 'f32x4.nearest'
    | 'f32x4.neg'
    | 'f32x4.pmax'
    | 'f32x4.pmin'
    | 'f32x4.relaxed_madd'
    | 'f32x4.relaxed_max'
    | 'f32x4.relaxed_min'
    | 'f32x4.relaxed_nmadd'
    | 'f32x4.replace_lane'
    | 'f32x4.splat'
    | 'f32x4.sqrt'
    | 'f32x4.sub'
    | 'f32x4.trunc'
    | 'f64.abs'
    | 'f64.add'
    | 'f64.ceil'
    | 'f64.const'
    | 'f64.convert_i32_s'
    | 'f64.convert_i32_u'
    | 'f64.convert_i64_s'
    | 'f64.convert_i64_u'
    | 'f64.copysign'
    | 'f64.div'
    | 'f64.eq'
    | 'f64.floor'
    | 'f64.ge'
    | 'f64.gt'
    | 'f64.le'
    | 'f64.load'
    | 'f64.lt'
    | 'f64.max'
    | 'f64.min'
    | 'f64.mul'
    | 'f64.ne'
    | 'f64.nearest'
    | 'f64.neg'
    | 'f64.sqrt'
    | 'f64.store'
    | 'f64.sub'
    | 'f64.trunc'
    | 'f64x2.abs'
    | 'f64x2.add'
    | 'f64x2.ceil'
    | 'f64x2.convert_low_i32x4_s'
    | 'f64x2.convert_low_i32x4_u'
    | 'f64x2.div'
    | 'f64x2.eq'
    | 'f64x2.extract_lane'
    | 'f64x2.floor'
    | 'f64x2.ge'
    | 'f64x2.gt'
    | 'f64x2.le'
    | 'f64x2.lt'
    | 'f64x2.max'
    | 'f64x2.min'
    | 'f64x2.mul'
    | 'f64x2.ne'
    | 'f64x2.nearest'
    | 'f64x2.neg'
    | 'f64x2.pmax'
    | 'f64x2.pmin'
    | 'f64x2.promote_low_f32x4'
    | 'f64x2.relaxed_madd'
    | 'f64x2.relaxed_max'
    | 'f64x2.relaxed_min'
    | 'f64x2.relaxed_nmadd'
    | 'f64x2.replace_lane'
    | 'f64x2.splat'
    | 'f64x2.sqrt'
    | 'f64x2.sub'
    | 'f64x2.trunc'
    | 'i16x8.abs'
    | 'i16x8.add'
    | 'i16x8.add_sat_s'
    | 'i16x8.add_sat_u'
    | 'i16x8.all_true'
    | 'i16x8.avgr_u'
    | 'i16x8.bitmask'
    | 'i16x8.eq'
    | 'i16x8.extadd_pairwise_i8x16_s'
    | 'i16x8.extadd_pairwise_i8x16_u'
    | 'i16x8.extend_high_i8x16_s'
    | 'i16x8.extend_high_i8x16_u'
    | 'i16x8.extend_low_i8x16_s'
    | 'i16x8.extend_low_i8x16_u'
    | 'i16x8.extmul_high_i8x16_s'
    | 'i16x8.extmul_high_i8x16_u'
    | 'i16x8.extmul_low_i8x16_s'
    | 'i16x8.extmul_low_i8x16_u'
    | 'i16x8.extract_lane_s'
    | 'i16x8.extract_lane_u'
    | 'i16x8.ge_s'
    | 'i16x8.ge_u'
    | 'i16x8.gt_s'
    | 'i16x8.gt_u'
    | 'i16x8.le_s'
    | 'i16x8.le_u'
    | 'i16x8.lt_s'
    | 'i16x8.lt_u'
    | 'i16x8.max_s'
    | 'i16x8.max_u'
    | 'i16x8.min_s'
    | 'i16x8.min_u'
    | 'i16x8.mul'
    | 'i16x8.narrow_i32x4_s'
    | 'i16x8.narrow_i32x4_u'
    | 'i16x8.ne'
    | 'i16x8.neg'
    | 'i16x8.q15mulr_sat_s'
    | 'i16x8.relaxed_dot_i8x16_i7x16_s'
    | 'i16x8.relaxed_laneselect'
    | 'i16x8.relaxed_q15mulr_s'
    | 'i16x8.replace_lane'
    | 'i16x8.shl'
    | 'i16x8.shr_s'
    | 'i16x8.shr_u'
    | 'i16x8.splat'
    | 'i16x8.sub'
    | 'i16x8.sub_sat_s'
    | 'i16x8.sub_sat_u'
    | 'i31.get_s'
    | 'i31.get_u'
    | 'i32.add'
    | 'i32.and'
    | 'i32.clz'
    | 'i32.const'
    | 'i32.ctz'
    | 'i32.div_s'
    | 'i32.div_u'
    | 'i32.eq'
    | 'i32.eqz'
    | 'i32.extend16_s'
    | 'i32.extend8_s'
    | 'i32.ge_s'
    | 'i32.ge_u'
    | 'i32.gt_s'
    | 'i32.gt_u'
    | 'i32.le_s'
    | 'i32.le_u'
    | 'i32.load'
    | 'i32.load16_s'
    | 'i32.load16_u'
    | 'i32.load8_s'
    | 'i32.load8_u'
    | 'i32.lt_s'
    | 'i32.lt_u'
    | 'i32.mul'
    | 'i32.ne'
    | 'i32.or'
    | 'i32.popcnt'
    | 'i32.rem_s'
    | 'i32.rem_u'
    | 'i32.rotl'
    | 'i32.rotr'
    | 'i32.shl'
    | 'i32.shr_s'
    | 'i32.shr_u'
    | 'i32.store'
    | 'i32.store16'
    | 'i32.store8'
    | 'i32.sub'
    | 'i32.trunc_f32_s'
    | 'i32.trunc_f32_u'
    | 'i32.trunc_f64_s'
    | 'i32.trunc_f64_u'
    | 'i32.trunc_sat_f32_s'
    | 'i32.trunc_sat_f32_u'
    | 'i32.trunc_sat_f64_s'
    | 'i32.trunc_sat_f64_u'
    | 'i32.xor'
    | 'i32x4.abs'
    | 'i32x4.add'
    | 'i32x4.all_true'
    | 'i32x4.bitmask'
    | 'i32x4.dot_i16x8_s'
    | 'i32x4.eq'
    | 'i32x4.extadd_pairwise_i16x8_s'
    | 'i32x4.extadd_pairwise_i16x8_u'
    | 'i32x4.extend_high_i16x8_s'
    | 'i32x4.extend_high_i16x8_u'
    | 'i32x4.extend_low_i16x8_s'
    | 'i32x4.extend_low_i16x8_u'
    | 'i32x4.extmul_high_i16x8_s'
    | 'i32x4.extmul_high_i16x8_u'
    | 'i32x4.extmul_low_i16x8_s'
    | 'i32x4.extmul_low_i16x8_u'
    | 'i32x4.extract_lane'
    | 'i32x4.ge_s'
    | 'i32x4.ge_u'
    | 'i32x4.gt_s'
    | 'i32x4.gt_u'
    | 'i32x4.le_s'
    | 'i32x4.le_u'
    | 'i32x4.lt_s'
    | 'i32x4.lt_u'
    | 'i32x4.max_s'
    | 'i32x4.max_u'
    | 'i32x4.min_s'
    | 'i32x4.min_u'
    | 'i32x4.mul'
    | 'i32x4.ne'
    | 'i32x4.neg'
    | 'i32x4.relaxed_dot_i8x16_i7x16_add_s'
    | 'i32x4.relaxed_laneselect'
    | 'i32x4.relaxed_trunc_f32x4_s'
    | 'i32x4.relaxed_trunc_f32x4_u'
    | 'i32x4.relaxed_trunc_f64x2_s_zero'
    | 'i32x4.relaxed_trunc_f64x2_u_zero'
    | 'i32x4.replace_lane'
    | 'i32x4.shl'
    | 'i32x4.shr_s'
    | 'i32x4.shr_u'
    | 'i32x4.splat'
    | 'i32x4.sub'
    | 'i32x4.trunc_sat_f32x4_s'
    | 'i32x4.trunc_sat_f32x4_u'
    | 'i32x4.trunc_sat_f64x2_s_zero'
    | 'i32x4.trunc_sat_f64x2_u_zero'
    | 'i64.add'
    | 'i64.and'
    | 'i64.clz'
    | 'i64.const'
    | 'i64.ctz'
    | 'i64.div_s'
    | 'i64.div_u'
    | 'i64.eq'
    | 'i64.eqz'
    | 'i64.extend16_s'
    | 'i64.extend32_s'
    | 'i64.extend8_s'
    | 'i64.ge_s'
    | 'i64.ge_u'
    | 'i64.gt_s'
    | 'i64.gt_u'
    | 'i64.le_s'
    | 'i64.le_u'
    | 'i64.load'
    | 'i64.load16_s'
    | 'i64.load16_u'
    | 'i64.load32_s'
    | 'i64.load32_u'
    | 'i64.load8_s'
    | 'i64.load8_u'
    | 'i64.lt_s'
    | 'i64.lt_u'
    | 'i64.mul'
    | 'i64.ne'
    | 'i64.or'
    | 'i64.popcnt'
    | 'i64.rem_s'
    | 'i64.rem_u'
    | 'i64.rotl'
    | 'i64.rotr'
    | 'i64.shl'
    | 'i64.shr_s'
    | 'i64.shr_u'
    | 'i64.store'
    | 'i64.store16'
    | 'i64.store32'
    | 'i64.store8'
    | 'i64.sub'
    | 'i64.trunc_f32_s'
    | 'i64.trunc_f32_u'
    | 'i64.trunc_f64_s'
    | 'i64.trunc_f64_u'
    | 'i64.trunc_sat_f32_s'
    | 'i64.trunc_sat_f32_u'
    | 'i64.trunc_sat_f64_s'
    | 'i64.trunc_sat_f64_u'
    | 'i64.xor'
    | 'i64x2.abs'
    | 'i64x2.add'
    | 'i64x2.all_true'
    | 'i64x2.bitmask'
    | 'i64x2.eq'
    | 'i64x2.extend_high_i32x4_s'
    | 'i64x2.extend_high_i32x4_u'
    | 'i64x2.extend_low_i32x4_s'
    | 'i64x2.extend_low_i32x4_u'
    | 'i64x2.extmul_high_i32x4_s'
    | 'i64x2.extmul_high_i32x4_u'
    | 'i64x2.extmul_low_i32x4_s'
    | 'i64x2.extmul_low_i32x4_u'
    | 'i64x2.extract_lane'
    | 'i64x2.ge_s'
    | 'i64x2.gt_s'
    | 'i64x2.le_s'
    | 'i64x2.lt_s'
    | 'i64x2.mul'
    | 'i64x2.ne'
    | 'i64x2.neg'
    | 'i64x2.relaxed_laneselect'
    | 'i64x2.replace_lane'
    | 'i64x2.shl'
    | 'i64x2.shr_s'
    | 'i64x2.shr_u'
    | 'i64x2.splat'
    | 'i64x2.sub'
    | 'i8x16.abs'
    | 'i8x16.add'
    | 'i8x16.add_sat_s'
    | 'i8x16.add_sat_u'
    | 'i8x16.all_true'
    | 'i8x16.avgr_u'
    | 'i8x16.bitmask'
    | 'i8x16.eq'
    | 'i8x16.extract_lane_s'
    | 'i8x16.extract_lane_u'
    | 'i8x16.ge_s'
    | 'i8x16.ge_u'
    | 'i8x16.gt_s'
    | 'i8x16.gt_u'
    | 'i8x16.le_s'
    | 'i8x16.le_u'
    | 'i8x16.lt_s'
    | 'i8x16.lt_u'
    | 'i8x16.max_s'
    | 'i8x16.max_u'
    | 'i8x16.min_s'
    | 'i8x16.min_u'
    | 'i8x16.narrow_i16x8_s'
    | 'i8x16.narrow_i16x8_u'
    | 'i8x16.ne'
    | 'i8x16.neg'
    | 'i8x16.popcnt'
    | 'i8x16.relaxed_laneselect'
    | 'i8x16.relaxed_swizzle'
    | 'i8x16.replace_lane'
    | 'i8x16.shl'
    | 'i8x16.shr_s'
    | 'i8x16.shr_u'
    | 'i8x16.shuffle'
    | 'i8x16.splat'
    | 'i8x16.sub'
    | 'i8x16.sub_sat_s'
    | 'i8x16.sub_sat_u'
    | 'i8x16.swizzle'
    | 'memory.copy'
    | 'memory.discard'
    | 'memory.fill'
    | 'memory.init'
    | 'ref.as_non_null'
    | 'ref.cast'
    | 'ref.eq'
    | 'ref.func'
    | 'ref.i31'
    | 'ref.is_null'
    | 'ref.null'
    | 'ref.test'
    | 'struct.get'
    | 'struct.get_s'
    | 'struct.get_u'
    | 'struct.new'
    | 'struct.new_default'
    | 'struct.set'
    | 'table.copy'
    | 'table.fill'
    | 'table.get'
    | 'table.grow'
    | 'table.init'
    | 'table.set'
    | 'table.size'
    | 'v128.and'
    | 'v128.andnot'
    | 'v128.any_true'
    | 'v128.bitselect'
    | 'v128.const'
    | 'v128.load'
    | 'v128.load16_lane'
    | 'v128.load16_splat'
    | 'v128.load16x4_s'
    | 'v128.load16x4_u'
    | 'v128.load32_lane'
    | 'v128.load32_splat'
    | 'v128.load32_zero'
    | 'v128.load32x2_s'
    | 'v128.load32x2_u'
    | 'v128.load64_lane'
    | 'v128.load64_splat'
    | 'v128.load64_zero'
    | 'v128.load8_lane'
    | 'v128.load8_splat'
    | 'v128.load8x8_s'
    | 'v128.load8x8_u'
    | 'v128.not'
    | 'v128.or'
    | 'v128.store'
    | 'v128.store16_lane'
    | 'v128.store32_lane'
    | 'v128.store64_lane'
    | 'v128.store8_lane'
    | 'v128.xor'
;
VAR: Name;

SPACE: [ \t\r\n] -> skip;

LINE_COMMENT       : ';;' ~[\r\n]* -> skip;
BLOCK_COMMENT_OPEN : '(;'          -> more, pushMode(BLOCK_COMMENT);

fragment Symbol:
    '.'
    | '+'
    | '-'
    | '*'
    | '/'
    | '\\'
    | '^'
    | '~'
    | '='
    | '<'
    | '>'
    | '!'
    | '?'
    | '@'
    | '#'
    | '$'
    | '%'
    | '&'
    | '|'
    | ':'
    | '\''
    | '`'
;

fragment Num: Digit ('_'? Digit)*;

fragment HexNum: HexDigit ('_'? HexDigit)*;

fragment Sign: '+' | '-';

fragment Digit: [0-9];

fragment HexDigit: [0-9a-fA-F];

fragment Letter: [a-zA-Z];

fragment Nat     : Num | ('0x' HexNum);
fragment Int     : Sign Nat;
fragment Frac    : Num;
fragment HexFrac : HexNum;

fragment Float:
    Sign? Num '.' Frac?
    | Sign? Num ('.' Frac?)? ('e' | 'E') Sign? Num
    | Sign? '0x' HexNum '.' HexFrac?
    | Sign? '0x' HexNum ('.' HexFrac?)? ('p' | 'P') Sign? Num
    | Sign? 'inf'
    | Sign? 'nan'
    | Sign? 'nan:' '0x' HexNum
;

fragment String_:
    '"' (Char | '\n' | '\t' | '\\' | '\'' | '\\' HexDigit HexDigit | '\\u{' HexDigit+ '}')* '"'
;

fragment Name: '$' (Letter | Digit | '_' | Symbol)+;

fragment Escape: [nrt'"\\];

fragment IXX      : 'i' ('32' | '64');
fragment FXX      : 'f' ('32' | '64');
fragment NXX      : IXX | FXX;
fragment MIXX     : 'i' ('8' | '16' | '32' | '64');
fragment MFXX     : 'f' ('32' | '64');
fragment SIGN     : 's' | 'u';
fragment MEM_SIZE : '8' | '16' | '32';

fragment Char        : ~["'\\\u0000-\u001f\u007f-\u00ff];
fragment Ascii       : [\u0000-\u007f];
fragment Ascii_no_nl : [\u0000-\u0009\u000b-\u007f];
fragment Utf8Cont    : [\u0080-\u00bf];
fragment Utf8        : Ascii | Utf8Enc;
fragment Utf8_no_nl  : Ascii_no_nl | Utf8Enc;

fragment Utf8Enc:
    [\u00c2-\u00df] Utf8Cont
    | [\u00e0] [\u00a0-\u00bf] Utf8Cont
    | [\u00ed] [\u0080-\u009f] Utf8Cont
    | [\u00e1-\u00ec\u00ee-\u00ef] Utf8Cont Utf8Cont
    | [\u00f0] [\u0090-\u00bf] Utf8Cont Utf8Cont
    | [\u00f4] [\u0080-\u008f] Utf8Cont Utf8Cont
    | [\u00f1-\u00f3] Utf8Cont Utf8Cont Utf8Cont
;

mode BLOCK_COMMENT;

BLOCK_COMMENT_NEST     : '(;' -> more, pushMode(NESTED_BLOCK_COMMENT);
BLOCK_COMMENT_END      : ';)' -> skip, popMode;
BLOCK_COMMENT_CHAR     : .    -> more;
UNCLOSED_BLOCK_COMMENT : EOF;

mode NESTED_BLOCK_COMMENT;

NESTED_BLOCK_COMMENT_NEST     : '(;' -> more, pushMode(NESTED_BLOCK_COMMENT);
NESTED_BLOCK_COMMENT_END      : ';)' -> more, popMode;
NESTED_BLOCK_COMMENT_CHAR     : .    -> more;
UNCLOSED_NESTED_BLOCK_COMMENT : EOF  -> type(UNCLOSED_BLOCK_COMMENT);

// Annotations are whitespace in the core text format, including when nested.
mode ANNOTATION;

ANNOTATION_STRING       : String_       -> more;
ANNOTATION_LINE_COMMENT : ';;' ~[\r\n]* -> more;
ANNOTATION_BLOCK_OPEN   : '(;'          -> more, pushMode(ANNOTATION_BLOCK_COMMENT);
ANNOTATION_NEST         : '('           -> more, pushMode(NESTED_ANNOTATION);
ANNOTATION_END          : ')'           -> skip, popMode;
ANNOTATION_CHAR         : .             -> more;
UNCLOSED_ANNOTATION     : EOF;

mode NESTED_ANNOTATION;

NESTED_ANNOTATION_STRING       : String_       -> more;
NESTED_ANNOTATION_LINE_COMMENT : ';;' ~[\r\n]* -> more;
NESTED_ANNOTATION_BLOCK_OPEN   : '(;'          -> more, pushMode(ANNOTATION_BLOCK_COMMENT);
NESTED_ANNOTATION_NEST         : '('           -> more, pushMode(NESTED_ANNOTATION);
NESTED_ANNOTATION_END          : ')'           -> more, popMode;
NESTED_ANNOTATION_CHAR         : .             -> more;
UNCLOSED_NESTED_ANNOTATION     : EOF           -> type(UNCLOSED_ANNOTATION);

mode ANNOTATION_BLOCK_COMMENT;

ANNOTATION_BLOCK_COMMENT_NEST     : '(;' -> more, pushMode(ANNOTATION_BLOCK_COMMENT);
ANNOTATION_BLOCK_COMMENT_END      : ';)' -> more, popMode;
ANNOTATION_BLOCK_COMMENT_CHAR     : .    -> more;
UNCLOSED_ANNOTATION_BLOCK_COMMENT : EOF  -> type(UNCLOSED_ANNOTATION);