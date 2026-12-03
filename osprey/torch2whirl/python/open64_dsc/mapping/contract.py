"""Published operator contracts consumed by torch2whirl.

The physical WHIRL representation is owned by common/com.  Python mirrors only
stable logical names, versions, arities, and attribute spellings.
The row-sum mirror follows AI-COMPILER-NATIVE-REDUCTION-CONTRACT-v0.1.md.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Mapping, Sequence

from . import cnn, common, transformer


@dataclass(frozen=True)
class OperatorContract:
    name: str
    version: int
    arity: int
    required_attrs: Sequence[str] = ()


_CONTRACTS = {
    common.SUB: OperatorContract(common.SUB, 1, 2, ("attr.broadcast_rule",)),
    common.EXP: OperatorContract(common.EXP, 1, 1, ("attr.fp_semantics",)),
    common.LOG: OperatorContract(common.LOG, 1, 1, ("attr.fp_semantics",)),
    common.REDUCEMAX: OperatorContract(common.REDUCEMAX, 1, 1, ("attr.axis","attr.keepdim","attr.accum_dtype","attr.reassociate")),
    common.ISFINITE: OperatorContract(common.ISFINITE, 1, 1, ()),
    common.GREATER: OperatorContract(common.GREATER, 1, 2, ("attr.broadcast_rule",)),
    common.SELECT: OperatorContract(common.SELECT, 1, 3, ("attr.broadcast_rule",)),
    common.LOGICALNOT: OperatorContract(common.LOGICALNOT, 1, 1, ()),
    common.FILLLIKE: OperatorContract(common.FILLLIKE, 1, 1, ("attr.value_bits",)),
    common.MUL: OperatorContract(common.MUL, 1, 2, ("attr.broadcast_rule",)),
    common.DIV: OperatorContract(common.DIV, 1, 2, ("attr.broadcast_rule",)),
    common.MEAN_VARIANCE_NORM: OperatorContract(
        common.MEAN_VARIANCE_NORM, 1, 3,
        ("attr.axis", "attr.accum_dtype", "attr.variance_kind", "attr.epsilon_bits",
         "attr.reassociate", "attr.state_reformulation", "attr.contract", "attr.rsqrt_semantics"),
    ),
    common.STABLE_SOFTMAX: OperatorContract(
        common.STABLE_SOFTMAX, 1, 1,
        ("attr.axis", "attr.accum_dtype", "attr.reassociate",
         "attr.state_reformulation", "attr.exp_semantics"),
    ),
    common.REDUCE_SUM: OperatorContract(
        common.REDUCE_SUM, 1, 1,
        ("attr.axis", "attr.keepdim", "attr.accum_dtype", "attr.reassociate"),
    ),
    common.MODEL_INPUT: OperatorContract(
        common.MODEL_INPUT,
        2,
        0,
        ("attr.input_ordinal",),
    ),
    common.TENSOR_CONST: OperatorContract(
        common.TENSOR_CONST,
        1,
        0,
        ("value_kind", "value"),
    ),
    common.ADD: OperatorContract(
        common.ADD,
        1,
        2,
        ("attr.broadcast_rule",),
    ),
    common.MATMUL: OperatorContract(
        common.MATMUL,
        1,
        2,
        ("attr.transpose_kid0", "attr.transpose_kid1"),
    ),
    common.RESHAPE: OperatorContract(
        common.RESHAPE,
        1,
        1,
        ("attr.target_shape",),
    ),
    common.TRANSPOSE: OperatorContract(
        common.TRANSPOSE,
        1,
        1,
        ("attr.permutation",),
    ),
    common.RELU: OperatorContract(common.RELU, 2, 1),
    common.FLATTEN: OperatorContract(
        common.FLATTEN,
        2,
        1,
        ("attr.start_dim", "attr.end_dim"),
    ),
    common.RESIDUAL_ADD: OperatorContract(
        common.RESIDUAL_ADD,
        2,
        2,
        (
            "attr.broadcast_rule",
            "attr.shape_check",
            "attr.residual_path",
        ),
    ),
    common.LINEAR: OperatorContract(
        common.LINEAR,
        2,
        3,
        (
            "attr.has_bias",
            "attr.transpose_input",
            "attr.transpose_weight",
            "attr.weight_layout",
        ),
    ),
    common.OUTPUT_LOGITS: OperatorContract(
        common.OUTPUT_LOGITS,
        2,
        1,
        ("attr.semantic",),
    ),
    transformer.TOKEN_EMBEDDING: OperatorContract(
        transformer.TOKEN_EMBEDDING,
        1,
        2,
        ("attr.padding_idx", "attr.bounds_policy"),
    ),
    transformer.RMS_NORM: OperatorContract(
        transformer.RMS_NORM,
        1,
        2,
        ("attr.axis", "attr.epsilon", "attr.accum_dtype"),
    ),
    transformer.ROTARY_EMBEDDING: OperatorContract(
        transformer.ROTARY_EMBEDDING,
        1,
        3,
        (
            "attr.head_layout",
            "attr.sequence_axis",
            "attr.feature_axis",
            "attr.pairing",
            "attr.position_mode",
            "attr.position_offset",
        ),
    ),
    transformer.ATTENTION: OperatorContract(
        transformer.ATTENTION,
        1,
        3,
        (
            "attr.execution_mode",
            "attr.mask_mode",
            "attr.head_layout",
            "attr.query_heads",
            "attr.kv_heads",
            "attr.head_dim",
            "attr.scale_mode",
            "attr.softmax_axis",
            "attr.softmax_accum_dtype",
            "attr.cache_mode",
        ),
    ),
    transformer.SWIGLU: OperatorContract(
        transformer.SWIGLU,
        1,
        2,
        ("attr.activation",),
    ),
    cnn.CONV2D: OperatorContract(
        cnn.CONV2D,
        2,
        3,
        (
            "attr.kernel_shape",
            "attr.stride",
            "attr.padding",
            "attr.dilation",
            "attr.groups",
            "attr.input_layout",
            "attr.weight_layout",
            "attr.output_layout",
        ),
    ),
    cnn.BATCH_NORM_INFER: OperatorContract(
        cnn.BATCH_NORM_INFER,
        2,
        5,
        (
            "attr.epsilon",
            "attr.training",
            "attr.input_layout",
            "attr.channel_axis",
        ),
    ),
    cnn.MAX_POOL2D: OperatorContract(
        cnn.MAX_POOL2D,
        2,
        1,
        (
            "attr.kernel_shape",
            "attr.stride",
            "attr.padding",
            "attr.dilation",
            "attr.ceil_mode",
        ),
    ),
    cnn.GLOBAL_AVG_POOL2D: OperatorContract(
        cnn.GLOBAL_AVG_POOL2D,
        2,
        1,
        ("attr.output_size", "attr.reduction_axes"),
    ),
}

_VERSIONED_CONTRACTS = {
    (common.MATMUL, 4): OperatorContract(common.MATMUL, 4, 2,
        ("attr.transpose_kid0", "attr.transpose_kid1", "attr.batch_rule", "attr.accum_dtype")),
    (common.MATMUL, 3): OperatorContract(common.MATMUL, 3, 2,
        ("attr.transpose_kid0", "attr.transpose_kid1", "attr.batch_rule", "attr.accum_dtype")),
    (common.REDUCE_SUM, 3): OperatorContract(common.REDUCE_SUM, 3, 1,
        ("attr.axis", "attr.keepdim", "attr.accum_dtype", "attr.reassociate")),
    (common.MATMUL, 2): OperatorContract(
        common.MATMUL,
        2,
        2,
        (
            "attr.transpose_kid0",
            "attr.transpose_kid1",
            "attr.batch_rule",
            "attr.accum_dtype",
        ),
    ),
    (common.LINEAR, 3): OperatorContract(
        common.LINEAR,
        3,
        2,
        (
            "attr.has_bias",
            "attr.transpose_input",
            "attr.transpose_weight",
            "attr.weight_layout",
        ),
    ),
    (common.OUTPUT_LOGITS, 3): OperatorContract(
        common.OUTPUT_LOGITS,
        3,
        1,
        (
            "attr.semantic",
            "attr.sequence_axis",
            "attr.vocabulary_axis",
        ),
    ),
    (transformer.ROTARY_EMBEDDING, 2): OperatorContract(
        transformer.ROTARY_EMBEDDING,
        2,
        4,
        (
            "attr.head_layout",
            "attr.sequence_axis",
            "attr.feature_axis",
            "attr.pairing",
            "attr.position_mode",
        ),
    ),
    (transformer.ATTENTION, 2): OperatorContract(
        transformer.ATTENTION,
        2,
        3,
        (
            "attr.execution_mode",
            "attr.mask_mode",
            "attr.head_layout",
            "attr.query_heads",
            "attr.kv_heads",
            "attr.head_dim",
            "attr.scale_mode",
            "attr.softmax_axis",
            "attr.softmax_accum_dtype",
            "attr.cache_mode",
            "attr.cache_sequence_axis",
        ),
    ),
}


# Q0-published additive source schemas; old defaults retain their versions.
from ..quantized_contract import SCHEMAS as _QUANTIZED_SCHEMAS
for (_name, _version), (_arity, _attrs) in _QUANTIZED_SCHEMAS.items():
    _contract = OperatorContract(_name, _version, _arity, tuple("attr."+a for a in _attrs))
    _VERSIONED_CONTRACTS[_name, _version] = _contract
    if _name not in _CONTRACTS:
        _CONTRACTS[_name] = _contract


def all_operator_contracts() -> Mapping[str, OperatorContract]:
    return dict(_CONTRACTS)


def operator_contract(name: str, version: int | None = None) -> OperatorContract:
    if version is not None:
        versioned = _VERSIONED_CONTRACTS.get((name, version))
        if versioned is not None:
            return versioned
    try:
        return _CONTRACTS[name]
    except KeyError as exc:
        raise NotImplementedError(f"unsupported mapped operator: {name}") from exc


def operator_version(name: str) -> int:
    return operator_contract(name).version


def operator_arity(name: str) -> int:
    return operator_contract(name).arity


def required_attrs(name: str) -> Sequence[str]:
    return operator_contract(name).required_attrs
