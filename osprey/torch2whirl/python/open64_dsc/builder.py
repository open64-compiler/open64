"""Python-side facade for native WHIRL builder handles."""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Mapping, Optional, Sequence

from .backend import WhirlBackend, load_backend
from .mapping import cnn, common, transformer
from .mapping.contract import operator_version


_TYPE_DESCRIPTORS: dict[str, dict[int, dict[str, object]]] = {}
_VALUE_TYPES: dict[str, dict[int, "TensorTypeHandle"]] = {}
_RESULT_ORDINALS: dict[str, int] = {}


@dataclass(frozen=True)
class OpaqueHandle:
    value: int

    def __post_init__(self) -> None:
        if self.value <= 0:
            raise ValueError("Open64 builder handle must be positive")


@dataclass(frozen=True)
class TensorTypeHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class SymbolHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class ValueHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class TensorConstantHandle(ValueHandle):
    tensor_type: int = 0
    symbol: int = 0
    metadata: Mapping[str, str] = field(default_factory=dict)
    descriptor: Mapping[str, object] = field(default_factory=dict)


@dataclass(frozen=True)
class OperatorHandle(ValueHandle):
    pass


@dataclass(frozen=True)
class ProgramUnitHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class CallHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class RegionHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class StateHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class FHEConfigHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class FHEEncryptionDescriptorHandle(OpaqueHandle):
    value_class: int = 0


@dataclass(frozen=True)
class FHETensorBindingHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class FHEEntryContractHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class FHEEntryValueHandle(OpaqueHandle):
    pass


@dataclass(frozen=True)
class FHEKeyRequirementHandle(OpaqueHandle):
    pass


REGION_INPUT = 0x1
REGION_OUTPUT = 0x2
REGION_INOUT = 0x4
REGION_RESULT = 0x8

STATE_RUNTIME_STATUS = 1
STATE_RANDOM = 2
STATE_MUTABLE_BUFFER = 3
STATE_COMMUNICATION = 4
STATE_OPAQUE = 5

STATE_UNIQUE_OWNERSHIP = 0x1

STATE_EFFECT_READ = 1
STATE_EFFECT_MODIFY = 2

REGION_STATE_UNIQUE_OWNERSHIP = 0x2
REGION_STATE_LAYER_OWNED = 0x10

PU_RESULT_TENSOR = 1
PU_RESULT_STATE = 2

FHE_SCHEME_CKKS = 1
FHE_SECURITY_128_CLASSIC = 1
FHE_POLICY_AUTO = 1
FHE_POLICY_EXPLICIT = 2
FHE_POLICY_INHERIT = 3
FHE_BOOTSTRAP_AUTO = 1
FHE_BOOTSTRAP_ON = 2
FHE_BOOTSTRAP_MANUAL = 3
FHE_BOOTSTRAP_OFF = 4
FHE_BACKEND_AUTO = 1
FHE_BACKEND_OPENFHE = 2
FHE_BACKEND_MOCK = 3
FHE_VALUE_CLASS_CIPHERTEXT = 1
FHE_VALUE_CLASS_ENCODED_PLAINTEXT = 2
FHE_VALUE_CLASS_CLEAR = 3
FHE_ENTRY_VALUE_INPUT = 1
FHE_ENTRY_VALUE_OUTPUT = 2
FHE_ENTRY_VALUE_PARAMETER = 3
FHE_PARAMETER_POLICY_PLAINTEXT = 1
FHE_PARAMETER_POLICY_ENCODED_PLAINTEXT = 2
FHE_ENCODING_NONE = 1
FHE_ENCODING_CKKS_PACKED = 2
FHE_PACKING_AUTO = 1
FHE_PACKING_METAKERNEL = 2
FHE_PACKING_INHERIT = 4
FHE_KEY_PUBLIC = 1
FHE_KEY_RELINEARIZATION = 2
FHE_KEY_ROTATION = 3
FHE_KEY_BOOTSTRAP = 4


class WhirlBuilder:
    def __init__(self, backend: WhirlBackend):
        self._backend = backend
        backend_name = backend.backend_name()
        self._backend_key = backend_name
        self._type_descriptors = _TYPE_DESCRIPTORS.setdefault(backend_name, {})
        self._value_types = _VALUE_TYPES.setdefault(backend_name, {})
        self._program_unit_names: dict[int, str] = {}

    def backend_name(self) -> str:
        return self._backend.backend_name()

    def infer_quantized_cache_traits(self, records):
        """Read-only source query, before native PU/type/value construction.

        The mock backend does not claim native inferred evidence. Explicit
        legacy FP32 declarations remain independently supported there.
        """
        query = getattr(self._backend, "infer_quantized_cache_traits", None)
        return query(records) if query is not None else {}

    def tensor_type(
        self,
        name: str,
        dtype: str,
        rank: int,
        logical_shape: str,
        descriptor: Optional[Mapping[str, object]] = None,
    ) -> TensorTypeHandle:
        canonical = dict(descriptor or {})
        canonical.update({
            "kind": str(canonical.get("kind", "tensor")),
            "dtype": dtype,
            "rank": rank,
            "logical_shape": logical_shape,
        })
        canonical.pop("runtime_state", None)
        canonical.pop("lineage", None)
        tensor_type = TensorTypeHandle(
            self._backend.intern_tensor_type(name, canonical)
        )
        self._type_descriptors[tensor_type.value] = canonical
        return tensor_type

    def attach_tensor_descriptor(
        self,
        tensor_type: TensorTypeHandle,
        descriptor: Mapping[str, object],
    ) -> None:
        canonical = dict(descriptor)
        canonical.pop("runtime_state", None)
        canonical.pop("lineage", None)
        current = self._type_descriptors.get(tensor_type.value)
        if current is None or any(
            current.get(key) != value for key, value in canonical.items()
        ):
            raise RuntimeError("canonical tensor descriptor cannot be mutated")

    def begin_program(self) -> None:
        if not self._backend.begin_program():
            raise RuntimeError("failed to begin native builder program")
        self._value_types.clear()
        _RESULT_ORDINALS[self._backend_key] = 0

    def abort_program(self) -> None:
        self._backend.abort_program()
        self._value_types.clear()

    def verify_program(self) -> Mapping[str, object]:
        result = self._backend.verify_program()
        if not bool(result.get("valid", False)):
            diagnostic = str(result.get("diagnostic", ""))
            raise RuntimeError(
                diagnostic or "native DSL program verification failed"
            )
        return result

    def fhe_compilation_config(
        self,
        *,
        bootstrap_policy: int = FHE_BOOTSTRAP_AUTO,
        backend_policy: int = FHE_BACKEND_OPENFHE,
        ring_dimension: int = 0,
        multiplicative_depth: int = 0,
        scale_bits: int = 0,
        first_modulus_bits: int = 0,
        slot_count: int = 0,
        flags: int = 0,
    ) -> FHEConfigHandle:
        config = {
            "flags": flags,
            "provenance_mask": 0,
            "scheme": FHE_SCHEME_CKKS,
            "security_level": FHE_SECURITY_128_CLASSIC,
            "ring_dimension": ring_dimension,
            "multiplicative_depth_policy": (
                FHE_POLICY_EXPLICIT if multiplicative_depth else FHE_POLICY_AUTO
            ),
            "multiplicative_depth": multiplicative_depth,
            "scale_bits": scale_bits,
            "first_modulus_bits": first_modulus_bits,
            "slot_count_policy": (
                FHE_POLICY_EXPLICIT if slot_count else FHE_POLICY_AUTO
            ),
            "slot_count": slot_count,
            "key_switch_policy": 0,
            "bootstrap_policy": bootstrap_policy,
            "backend_policy": backend_policy,
        }
        handle = self._call_fhe_backend(
            "intern_fhe_compilation_config",
            "intern FHE compilation config",
            config,
        )
        return FHEConfigHandle(handle)

    def fhe_encryption_descriptor(
        self,
        config: FHEConfigHandle,
        *,
        value_class: int,
        key_set_name: str = "request_key",
        slot_count_policy: int = FHE_POLICY_INHERIT,
        slot_count: int = 0,
        encoding_policy: int = FHE_ENCODING_NONE,
        packing_policy: int = FHE_PACKING_AUTO,
        flags: int = 0,
    ) -> FHEEncryptionDescriptorHandle:
        descriptor = {
            "value_class": value_class,
            "scheme": (
                0 if value_class == FHE_VALUE_CLASS_CLEAR else FHE_SCHEME_CKKS
            ),
            "config": (
                0 if value_class == FHE_VALUE_CLASS_CLEAR else config.value
            ),
            "key_set_name": (
                "" if value_class == FHE_VALUE_CLASS_CLEAR else key_set_name
            ),
            "slot_count_policy": slot_count_policy,
            "slot_count": slot_count,
            "encoding_policy": encoding_policy,
            "packing_policy": packing_policy,
            "flags": flags,
        }
        handle = self._call_fhe_backend(
            "intern_fhe_encryption_descriptor",
            "intern FHE encryption descriptor",
            descriptor,
        )
        return FHEEncryptionDescriptorHandle(handle, value_class)

    def bind_fhe_tensor_descriptor(
        self,
        tensor_type: TensorTypeHandle,
        descriptor: FHEEncryptionDescriptorHandle,
        flags: int = 0,
    ) -> FHETensorBindingHandle:
        handle = self._call_fhe_backend(
            "bind_fhe_tensor_descriptor",
            "bind FHE tensor descriptor",
            tensor_type.value,
            descriptor.value,
            flags,
        )
        return FHETensorBindingHandle(handle)

    def fhe_entry_contract(
        self,
        program_unit: ProgramUnitHandle,
        config: FHEConfigHandle,
        *,
        input_count: int,
        output_count: int,
        parameter_count: int,
        encrypted_io_policy: int = 1,
        parameter_policy: int = FHE_PARAMETER_POLICY_ENCODED_PLAINTEXT,
        flags: int = 0,
    ) -> FHEEntryContractHandle:
        contract = {
            "config": config.value,
            "input_count": input_count,
            "output_count": output_count,
            "parameter_count": parameter_count,
            "encrypted_io_policy": encrypted_io_policy,
            "parameter_policy": parameter_policy,
            "flags": flags,
        }
        handle = self._call_fhe_backend(
            "attach_fhe_entry_contract",
            "attach FHE entry contract",
            program_unit.value,
            contract,
        )
        return FHEEntryContractHandle(handle)

    def declare_fhe_entry_value(
        self,
        entry_contract: FHEEntryContractHandle,
        value: ValueHandle,
        ordinal: int,
        role: int,
        descriptor: FHEEncryptionDescriptorHandle,
        flags: int = 0,
    ) -> FHEEntryValueHandle:
        tensor_type = self._value_types.get(value.value)
        if tensor_type is None:
            tensor_type = TensorTypeHandle(
                int(self._backend.get_value_type(value.value))
            )
        self.bind_fhe_tensor_descriptor(tensor_type, descriptor)
        info = {
            "encryption_descriptor": descriptor.value,
            "value_class": descriptor.value_class,
            "flags": flags,
        }
        handle = self._call_fhe_backend(
            "declare_fhe_entry_value",
            "declare FHE entry value",
            entry_contract.value,
            value.value,
            ordinal,
            role,
            info,
        )
        return FHEEntryValueHandle(handle)

    def fhe_key_requirement(
        self,
        config: FHEConfigHandle,
        *,
        key_set_name: str = "request_key",
        key_class: int = FHE_KEY_PUBLIC,
        rotation_offset: int = 0,
        bootstrap_profile: str = "",
        flags: int = 0,
    ) -> FHEKeyRequirementHandle:
        requirement = {
            "config": config.value,
            "key_set_name": key_set_name,
            "key_class": key_class,
            "rotation_offset": rotation_offset,
            "bootstrap_profile": bootstrap_profile,
            "flags": flags,
        }
        handle = self._call_fhe_backend(
            "intern_fhe_key_requirement",
            "intern FHE key requirement",
            requirement,
        )
        return FHEKeyRequirementHandle(handle)

    def _call_fhe_backend(self, method_name: str, action: str, *args: object) -> int:
        method = getattr(self._backend, method_name, None)
        if method is None:
            raise RuntimeError(
                f"{self.backend_name()} backend does not support {action}"
            )
        try:
            handle = int(method(*args))
        except RuntimeError as exc:
            raise RuntimeError(
                f"{self.backend_name()} backend failed to {action}"
            ) from exc
        if handle <= 0:
            raise RuntimeError(
                f"{self.backend_name()} backend failed to {action}"
            )
        return handle

    def symbol(
        self,
        name: str,
        tensor_type: TensorTypeHandle,
    ) -> SymbolHandle:
        return SymbolHandle(
            self._backend.create_symbol(
                name,
                tensor_type.value,
            )
        )

    def attach_symbol_metadata(
        self,
        symbol: SymbolHandle,
        metadata: Mapping[str, str],
    ) -> None:
        if not self._backend.attach_symbol_metadata(
            symbol.value,
            metadata,
        ):
            raise RuntimeError("failed to attach symbol metadata")

    def minimal_program_unit(self, name: str) -> ProgramUnitHandle:
        program_unit = ProgramUnitHandle(
            self._backend.create_minimal_program_unit(name)
        )
        self._program_unit_names[program_unit.value] = name
        return program_unit

    def select_program_unit(self, program_unit: ProgramUnitHandle) -> None:
        if not self._backend.select_program_unit(program_unit.value):
            raise RuntimeError("failed to select program unit")

    def set_pu_source_identity(
        self,
        program_unit: ProgramUnitHandle,
        canonical_definition_name: str,
        defining_module: str,
        defining_file: str,
        defining_line: int,
        flags: int = 0,
    ) -> None:
        if not self._backend.set_pu_source_identity(
            program_unit.value,
            canonical_definition_name,
            defining_module,
            defining_file,
            defining_line,
            flags,
        ):
            raise RuntimeError("failed to set program unit source identity")

    def declare_pu_formal(
        self,
        program_unit: ProgramUnitHandle,
        name: str,
        ordinal: int,
        tensor_type: TensorTypeHandle,
        file_id: int,
        line: int,
        column: int = 0,
        statement_begin: bool = True,
        basic_block_begin: bool = False,
    ) -> ValueHandle:
        value = ValueHandle(
            self._backend.declare_pu_formal(
                program_unit.value,
                name,
                ordinal,
                tensor_type.value,
                file_id,
                line,
                column,
                statement_begin,
                basic_block_begin,
            )
        )
        self._value_types[value.value] = tensor_type
        return value

    def declare_pu_result(
        self,
        program_unit: ProgramUnitHandle,
        name: str,
        ordinal: int,
        tensor_type: TensorTypeHandle,
        role: int = PU_RESULT_TENSOR,
        file_id: int = 0,
        line: int = 0,
        column: int = 0,
        statement_begin: bool = True,
        basic_block_begin: bool = False,
    ) -> ValueHandle:
        value = ValueHandle(
            self._backend.declare_pu_result(
                program_unit.value,
                name,
                ordinal,
                tensor_type.value,
                role,
                file_id,
                line,
                column,
                statement_begin,
                basic_block_begin,
            )
        )
        self._value_types[value.value] = tensor_type
        return value

    def return_pu_values(
        self,
        program_unit: ProgramUnitHandle,
        values: Sequence[ValueHandle],
    ) -> None:
        value_ids = [value.value for value in values]
        try:
            ok = self._backend.return_pu_values(program_unit.value, value_ids)
        except RuntimeError as exc:
            raise RuntimeError(
                "failed to return program unit values "
                f"pu={self._program_unit_names.get(program_unit.value, '')}"
                f"<{program_unit.value}> "
                f"values={','.join(str(value) for value in value_ids)}"
            ) from exc
        if not ok:
            raise RuntimeError(
                "failed to return program unit values "
                f"pu={self._program_unit_names.get(program_unit.value, '')}"
                f"<{program_unit.value}> "
                f"values={','.join(str(value) for value in value_ids)}"
            )

    def create_pu_call(
        self,
        caller: ProgramUnitHandle,
        callee: ProgramUnitHandle,
        arguments: Sequence[ValueHandle],
        result_names: Sequence[str],
        canonical_class_name: str,
        instance_path: str,
        context_identity: str,
        call_ordinal: int,
        file_id: int,
        line: int,
        column: int = 0,
        statement_begin: bool = True,
        basic_block_begin: bool = False,
    ) -> CallHandle:
        try:
            call = self._backend.create_pu_call(
                caller.value,
                callee.value,
                [argument.value for argument in arguments],
                result_names,
                canonical_class_name,
                instance_path,
                context_identity,
                call_ordinal,
                file_id,
                line,
                column,
                statement_begin,
                basic_block_begin,
            )
        except RuntimeError as exc:
            raise RuntimeError(
                "failed to create program unit call "
                f"callee={canonical_class_name} "
                f"instance={instance_path} "
                f"context={context_identity} "
                f"ordinal={call_ordinal}"
            ) from exc
        return CallHandle(call)

    def set_pu_call_argument_role(
        self,
        call: CallHandle,
        actual_ordinal: int,
        callee_formal_ordinal: int,
        semantic_role: str,
    ) -> None:
        try:
            ok = self._backend.set_pu_call_argument_role(
                call.value,
                actual_ordinal,
                callee_formal_ordinal,
                semantic_role,
            )
        except RuntimeError as exc:
            raise RuntimeError(
                "failed to set program unit call argument role "
                f"call=<{call.value}> actual={actual_ordinal} "
                f"formal={callee_formal_ordinal} role={semantic_role}"
            ) from exc
        if not ok:
            raise RuntimeError(
                "failed to set program unit call argument role "
                f"call=<{call.value}> actual={actual_ordinal} "
                f"formal={callee_formal_ordinal} role={semantic_role}"
            )

    def get_pu_call_result(
        self,
        call: CallHandle,
        ordinal: int,
        tensor_type: TensorTypeHandle,
    ) -> ValueHandle:
        value = ValueHandle(
            self._backend.get_pu_call_result(call.value, ordinal)
        )
        self._value_types[value.value] = tensor_type
        return value

    def register_source_file(
        self,
        program_unit: ProgramUnitHandle,
        path: str,
    ) -> int:
        return self._backend.register_source_file(program_unit.value, path)

    def set_value_source_position(
        self,
        value: ValueHandle,
        file_id: int,
        line: int,
        column: int = 0,
        statement_begin: bool = True,
        basic_block_begin: bool = False,
    ) -> None:
        if not self._backend.set_value_source_position(
            value.value,
            file_id,
            line,
            column,
            statement_begin,
            basic_block_begin,
        ):
            raise RuntimeError("failed to set value source position")

    def append_program_unit_comment(
        self, program_unit: ProgramUnitHandle, text: str, file_id: int, line: int,
        column: int = 0, statement_begin: bool = True, basic_block_begin: bool = False,
    ) -> None:
        """Borrow note/source scalars for the selected PU; create no Python handle.

        The caller selects its owner and appends required semantic definitions.
        Native refusal raises before publication; notes grant no group contract.
        """
        if not self._backend.append_program_unit_comment(
            program_unit.value, text, file_id, line, column, statement_begin, basic_block_begin,
        ):
            raise RuntimeError("failed to append ordinary program unit comment")

    def region(
        self,
        program_unit: ProgramUnitHandle,
        contract_name: str,
        contract_version: int = 1,
        parent: Optional[RegionHandle] = None,
    ) -> RegionHandle:
        return RegionHandle(
            self._backend.create_region(
                program_unit.value,
                0 if parent is None else parent.value,
                contract_name,
                contract_version,
            )
        )

    def append_region_value(
        self, region: RegionHandle, value: ValueHandle
    ) -> None:
        if not self._backend.append_region_value(region.value, value.value):
            raise RuntimeError("failed to append region value")

    def append_program_unit_region(
        self, program_unit: ProgramUnitHandle, region: RegionHandle
    ) -> None:
        if not self._backend.append_program_unit_region(
            program_unit.value, region.value
        ):
            raise RuntimeError("failed to append program unit region")

    def append_child_region(
        self, parent_region: RegionHandle, child_region: RegionHandle
    ) -> None:
        if not self._backend.append_child_region(
            parent_region.value, child_region.value
        ):
            raise RuntimeError("failed to append child region")

    def declare_region_value(
        self,
        region: RegionHandle,
        value: ValueHandle,
        roles: int,
        ordinal: int,
        flags: int = 0,
    ) -> None:
        if not self._backend.declare_region_value(
            region.value, value.value, roles, ordinal, flags
        ):
            raise RuntimeError("failed to declare region value")

    def state_object(
        self,
        program_unit: ProgramUnitHandle,
        name: str,
        kind: int,
        flags: int = 0,
    ) -> StateHandle:
        return StateHandle(
            self._backend.declare_state_object(
                program_unit.value, name, kind, flags
            )
        )

    def add_state_effect(
        self,
        value: ValueHandle,
        state: StateHandle,
        effect_kind: int,
    ) -> None:
        if not self._backend.add_state_effect(
            value.value, state.value, effect_kind
        ):
            raise RuntimeError("failed to add state effect")

    def declare_region_state(
        self,
        region: RegionHandle,
        state: StateHandle,
        effect_kind: int,
        ordinal: int,
        flags: int = 0,
    ) -> None:
        if not self._backend.declare_region_state(
            region.value, state.value, effect_kind, ordinal, flags
        ):
            raise RuntimeError("failed to declare region state")

    def set_region_source_position(
        self,
        region: RegionHandle,
        file_id: int,
        line: int,
        column: int = 0,
        statement_begin: bool = True,
        basic_block_begin: bool = True,
    ) -> None:
        if not self._backend.set_region_source_position(
            region.value,
            file_id,
            line,
            column,
            statement_begin,
            basic_block_begin,
        ):
            raise RuntimeError("failed to set region source position")

    def set_region_metadata(
        self,
        region: RegionHandle,
        key: str,
        value: str,
    ) -> None:
        if not self._backend.set_region_metadata(region.value, key, value):
            raise RuntimeError("failed to set region metadata")

    def attach_value_metadata(
        self,
        value: ValueHandle,
        metadata: Mapping[str, str],
    ) -> None:
        if not self._backend.attach_value_metadata(value.value, metadata):
            raise RuntimeError("failed to attach value metadata")

    def attach_value_lineage(self, value: ValueHandle, lineage: str) -> None:
        if not self._backend.attach_value_lineage(value.value, lineage):
            raise RuntimeError("failed to attach value lineage")

    def value_result_symbol(self, value: ValueHandle) -> SymbolHandle:
        return SymbolHandle(self._backend.get_value_result_symbol(value.value))

    def value_type(self, value: ValueHandle) -> TensorTypeHandle:
        tensor_type = self._value_types.get(value.value)
        if tensor_type is None:
            tensor_type = TensorTypeHandle(self._backend.get_value_type(value.value))
            self._value_types[value.value] = tensor_type
        return tensor_type

    def append_program_unit_marker(
        self,
        program_unit: ProgramUnitHandle,
        marker: ValueHandle,
    ) -> None:
        self.append_program_unit_value(program_unit, marker)

    def append_program_unit_value(
        self,
        program_unit: ProgramUnitHandle,
        value: ValueHandle,
    ) -> None:
        append = getattr(
            self._backend,
            "append_program_unit_value",
            self._backend.append_program_unit_marker,
        )
        if not append(
            program_unit.value,
            value.value,
        ):
            raise RuntimeError("failed to append program unit value")

    def inspect_program_unit_markers(
        self,
        program_unit: ProgramUnitHandle,
    ) -> Sequence[Mapping[str, object]]:
        return self.inspect_program_unit_values(program_unit)

    def inspect_program_unit_values(
        self,
        program_unit: ProgramUnitHandle,
    ) -> Sequence[Mapping[str, object]]:
        inspect = getattr(
            self._backend,
            "inspect_program_unit_values",
            self._backend.inspect_program_unit_markers,
        )
        return inspect(program_unit.value)

    def tensor_constant(
        self,
        name: str,
        dtype: str,
        rank: int,
        logical_shape: str,
        value_kind: str,
        value: str,
    ) -> ValueHandle:
        tensor_type = self.tensor_type(
            f"{name}_type", dtype, rank, logical_shape
        )
        value_handle = ValueHandle(
            self._backend.create_tensor_constant(
                name,
                dtype,
                rank,
                logical_shape,
                value_kind,
                value,
            )
        )
        self._value_types[value_handle.value] = tensor_type
        return value_handle

    def typed_tensor_constant(
        self,
        name: str,
        tensor_type: TensorTypeHandle,
        dtype: str,
        rank: int,
        logical_shape: str,
        value_kind: str,
        value: str,
    ) -> ValueHandle:
        value_handle = ValueHandle(
            self._backend.create_typed_tensor_constant(
                name,
                tensor_type.value,
                dtype,
                rank,
                logical_shape,
                value_kind,
                value,
            )
        )
        self._value_types[value_handle.value] = tensor_type
        return value_handle

    def model_input(
        self,
        name: str,
        tensor_type: TensorTypeHandle,
        input_ordinal: int,
    ) -> ValueHandle:
        if input_ordinal < 0:
            raise ValueError("model input ordinal must be non-negative")
        create_model_input = getattr(self._backend, "create_model_input", None)
        if create_model_input is None:
            raise self._value_source_capability_error(
                common.MODEL_INPUT,
                operator_version(common.MODEL_INPUT),
            )
        try:
            handle = create_model_input(
                name,
                tensor_type.value,
                input_ordinal,
            )
        except RuntimeError as exc:
            raise self._value_source_capability_error(
                common.MODEL_INPUT,
                operator_version(common.MODEL_INPUT),
            ) from exc
        if handle <= 0:
            raise self._value_source_capability_error(
                common.MODEL_INPUT,
                operator_version(common.MODEL_INPUT),
            )
        value = ValueHandle(handle)
        self._value_types[value.value] = tensor_type
        return value

    def external_tensor_constant(
        self,
        name: str,
        dtype: str,
        rank: int,
        logical_shape: str,
        role: str,
        storage_format: str,
        side_file: str,
        tensor_key: str,
        byte_offset: int,
        byte_length: int,
        checksum: str = "",
        layout: str = "contiguous",
    ) -> TensorConstantHandle:
        if byte_offset < 0:
            raise ValueError("external tensor byte offset must be non-negative")
        if byte_length <= 0:
            raise ValueError("external tensor byte length must be positive")
        if not side_file:
            raise ValueError("external tensor side file is required")
        if not tensor_key:
            raise ValueError("external tensor key is required")
        element_size = self._dtype_byte_size(dtype)
        if byte_offset % element_size != 0:
            raise ValueError("external tensor byte offset is misaligned")
        expected_length = self._static_tensor_byte_length(
            dtype,
            logical_shape,
        )
        if byte_length != expected_length:
            raise ValueError(
                "external tensor byte length does not match static shape"
            )
        if checksum and (
            len(checksum) != 64 or
            any(char not in "0123456789abcdefABCDEF" for char in checksum)
        ):
            raise ValueError("external tensor checksum must be 64 hex characters")

        descriptor = {
            "kind": "tensor",
            "dtype": dtype,
            "rank": rank,
            "logical_shape": logical_shape,
            "traits": role,
            "layout": layout,
            "sharding": "replicated",
            "placement": "side_file",
            "memory": "external_data",
            "quantization": "none",
        }
        tensor_type = self.tensor_type(
            f"{name}_type",
            dtype,
            rank,
            logical_shape,
            descriptor,
        )
        metadata = {
            "source_layer_name": name,
            "lowering_hint": "external_tensor_constant",
            "tensor_role": role,
            "storage_dtype": dtype,
            "storage_shape": logical_shape,
            "storage_layout": layout,
            "storage_format": storage_format,
            "storage_file": side_file,
            "storage_tensor_key": tensor_key,
            "storage_byte_offset": str(byte_offset),
            "storage_byte_length": str(byte_length),
            "storage_checksum": checksum,
        }
        create_external = getattr(
            self._backend,
            "create_external_tensor_constant",
            None,
        )
        if create_external is None:
            raise self._value_source_capability_error(
                common.TENSOR_CONST,
                operator_version(common.TENSOR_CONST),
                "external_data",
            )

        reference = {
            "storage_format": storage_format,
            "side_file": side_file,
            "tensor_key": tensor_key,
            "byte_offset": byte_offset,
            "byte_length": byte_length,
            "checksum": checksum,
        }
        try:
            value_handle = create_external(name, tensor_type.value, reference)
        except RuntimeError as exc:
            raise self._value_source_capability_error(
                common.TENSOR_CONST,
                operator_version(common.TENSOR_CONST),
                "external_data",
            ) from exc
        if value_handle <= 0:
            raise self._value_source_capability_error(
                common.TENSOR_CONST,
                operator_version(common.TENSOR_CONST),
                "external_data",
            )
        value = ValueHandle(value_handle)
        self._value_types[value.value] = tensor_type
        self.attach_value_metadata(value, metadata)
        self.attach_value_lineage(value, name)
        symbol = int(self._backend.get_value_result_symbol(value.value))
        return TensorConstantHandle(
            value.value,
            tensor_type.value,
            symbol,
            metadata,
            descriptor,
        )

    def _dtype_byte_size(self, dtype: str) -> int:
        if dtype in {"float64", "int64"}:
            return 8
        if dtype in {"float32", "int32"}:
            return 4
        if dtype in {"float16", "bfloat16", "int16"}:
            return 2
        if dtype in {"bool", "int8", "uint8"}:
            return 1
        raise ValueError(f"unsupported external tensor dtype: {dtype}")

    def _static_tensor_byte_length(
        self,
        dtype: str,
        logical_shape: str,
    ) -> int:
        if not logical_shape.startswith("[") or not logical_shape.endswith("]"):
            raise ValueError(
                f"invalid external tensor logical shape: {logical_shape}"
            )
        body = logical_shape[1:-1]
        element_count = 1
        if body:
            for part in body.split(","):
                dim = int(part)
                if dim < 0:
                    raise ValueError(
                        f"invalid external tensor dimension: {logical_shape}"
                    )
                element_count *= dim
        return element_count * self._dtype_byte_size(dtype)

    def _value_source_capability_error(
        self,
        opcode_name: str,
        version: int,
        value_kind: str = "",
    ) -> RuntimeError:
        suffix = f" {value_kind}" if value_kind else ""
        return RuntimeError(
            f"{self.backend_name()} backend does not support "
            f"{opcode_name}.v{version}{suffix}"
        )

    def operator(
        self,
        opcode_name: str,
        version: int,
        kids: Sequence[ValueHandle],
        attrs: Mapping[str, str],
        result_name: Optional[str] = None,
        result_type: Optional[TensorTypeHandle] = None,
    ) -> OperatorHandle:
        if not kids:
            raise ValueError("DSL operator requires at least one operand")
        create_with_result = getattr(
            self._backend, "create_operator_with_result", None
        )
        if create_with_result is None:
            raise self._operator_capability_error(opcode_name, version)
        if result_name is None:
            result_name = self._next_result_name(opcode_name)
        if result_type is None:
            result_type = self._infer_result_type(
                result_name, opcode_name, kids, attrs
            )
        try:
            handle = create_with_result(
                opcode_name,
                version,
                [kid.value for kid in kids],
                attrs,
                result_name,
                result_type.value,
            )
        except RuntimeError as exc:
            raise self._operator_capability_error(opcode_name, version) from exc
        if handle <= 0:
            raise self._operator_capability_error(opcode_name, version)
        result = OperatorHandle(handle)
        self._value_types[result.value] = result_type
        self.attach_value_lineage(result, opcode_name)
        return result

    def _operator_capability_error(
        self,
        opcode_name: str,
        version: int,
    ) -> RuntimeError:
        return RuntimeError(
            f"{self.backend_name()} backend does not support "
            f"{opcode_name}.v{version}"
        )

    def _next_result_name(self, opcode_name: str) -> str:
        ordinal = _RESULT_ORDINALS.get(self._backend_key, 0) + 1
        _RESULT_ORDINALS[self._backend_key] = ordinal
        return f"{opcode_name.replace('.', '_')}_{ordinal}"

    def _infer_result_type(
        self,
        result_name: str,
        opcode_name: str,
        kids: Sequence[ValueHandle],
        attrs: Mapping[str, str],
    ) -> TensorTypeHandle:
        input_type = self._value_types.get(kids[0].value)
        if input_type is None:
            raise RuntimeError("operator operand has no registered tensor type")
        descriptor = dict(self._type_descriptors[input_type.value])
        shape = self._parse_shape(str(descriptor["logical_shape"]))

        if opcode_name == "common.reshape":
            shape = self._parse_shape(attrs["attr.target_shape"])
        elif opcode_name == "common.transpose":
            permutation = self._parse_index_list(attrs["attr.permutation"])
            shape = tuple(shape[index] for index in permutation)
        elif opcode_name == "common.matmul" and len(kids) > 1:
            rhs_type = self._value_types[kids[1].value]
            rhs_shape = self._parse_shape(
                str(self._type_descriptors[rhs_type.value]["logical_shape"])
            )
            lhs_shape = self._maybe_transpose_contract_dims(
                shape,
                attrs.get("attr.transpose_kid0", "false") == "true",
            )
            rhs_shape = self._maybe_transpose_contract_dims(
                rhs_shape,
                attrs.get("attr.transpose_kid1", "false") == "true",
            )
            shape = lhs_shape[:-1] + (rhs_shape[-1],)
        elif opcode_name == "common.flatten":
            start = int(attrs.get("attr.start_dim", "1"))
            end = int(attrs.get("attr.end_dim", "-1"))
            if end < 0:
                end += len(shape)
            flattened = 1
            for dimension in shape[start:end + 1]:
                flattened *= dimension
            shape = shape[:start] + (flattened,) + shape[end + 1:]
        elif opcode_name in {"cnn.conv2d", "cnn.max_pool2d"}:
            if len(shape) != 4:
                return input_type
            kernel = self._parse_pair(attrs["attr.kernel_shape"])
            stride = self._parse_pair(attrs["attr.stride"])
            padding = self._parse_pair(attrs["attr.padding"])
            dilation = self._parse_pair(attrs["attr.dilation"])
            channels = shape[1]
            if opcode_name == "cnn.conv2d":
                weight_type = self._value_types[kids[1].value]
                weight_shape = self._parse_shape(
                    str(self._type_descriptors[weight_type.value]["logical_shape"])
                )
                channels = weight_shape[0]
                kernel = (weight_shape[2], weight_shape[3])
            shape = (
                shape[0],
                channels,
                self._conv_dim(shape[2], kernel[0], stride[0],
                               padding[0], dilation[0]),
                self._conv_dim(shape[3], kernel[1], stride[1],
                               padding[1], dilation[1]),
            )
        elif opcode_name == "cnn.global_avg_pool2d":
            if len(shape) != 4:
                return input_type
            output = self._parse_pair(attrs.get("attr.output_size", "1,1"))
            shape = (shape[0], shape[1], output[0], output[1])
        elif opcode_name == "common.linear" and len(kids) > 1:
            weight_type = self._value_types[kids[1].value]
            weight_shape = self._parse_shape(
                str(self._type_descriptors[weight_type.value]["logical_shape"])
            )
            shape = shape[:-1] + (weight_shape[0],)
        elif opcode_name == transformer.TOKEN_EMBEDDING and len(kids) > 1:
            weight_type = self._value_types[kids[1].value]
            weight_shape = self._parse_shape(
                str(self._type_descriptors[weight_type.value]["logical_shape"])
            )
            descriptor["dtype"] = str(
                self._type_descriptors[weight_type.value]["dtype"]
            )
            shape = shape + (weight_shape[-1],)
        elif opcode_name == transformer.ATTENTION:
            pass
        elif opcode_name == transformer.SWIGLU:
            pass

        descriptor["rank"] = len(shape)
        descriptor["logical_shape"] = self._format_shape(shape)
        return self.tensor_type(
            f"{result_name}_type",
            str(descriptor["dtype"]),
            len(shape),
            str(descriptor["logical_shape"]),
            descriptor,
        )

    @staticmethod
    def _parse_shape(shape: str) -> tuple[int, ...]:
        text = shape.strip()
        body = text[1:-1] if text.startswith("[") and text.endswith("]") else text
        return tuple(int(value) for value in body.split(",")) if body else ()

    @staticmethod
    def _format_shape(shape: Sequence[int]) -> str:
        return "[" + ",".join(str(value) for value in shape) + "]"

    @staticmethod
    def _format_attr_shape(shape: Sequence[int]) -> str:
        return ",".join(str(value) for value in shape)

    @staticmethod
    def _parse_pair(value: str) -> tuple[int, int]:
        parts = tuple(int(item) for item in value.split(","))
        return (parts[0], parts[0]) if len(parts) == 1 else (parts[0], parts[1])

    @staticmethod
    def _parse_index_list(value: str) -> tuple[int, ...]:
        return tuple(int(item) for item in value.split(",") if item)

    @staticmethod
    def _maybe_transpose_contract_dims(
        shape: Sequence[int],
        transpose: bool,
    ) -> tuple[int, ...]:
        result = tuple(shape)
        if transpose and len(result) >= 2:
            result = result[:-2] + (result[-1], result[-2])
        return result

    @staticmethod
    def _conv_dim(
        value: int,
        kernel: int,
        stride: int,
        padding: int,
        dilation: int,
    ) -> int:
        return ((value + 2 * padding - dilation * (kernel - 1) - 1)
                // stride + 1)

    def common_add(
        self,
        lhs: ValueHandle,
        rhs: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.ADD,
            operator_version(common.ADD),
            [lhs, rhs],
            attrs or {"attr.broadcast_rule": "none"},
        )

    def common_matmul(
        self,
        lhs: ValueHandle,
        rhs: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.MATMUL,
            operator_version(common.MATMUL),
            [lhs, rhs],
            attrs or {
                "attr.transpose_kid0": "false",
                "attr.transpose_kid1": "false",
            },
        )

    def common_matmul_v2(
        self,
        lhs: ValueHandle,
        rhs: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.MATMUL,
            2,
            [lhs, rhs],
            attrs or {
                "attr.transpose_kid0": "false",
                "attr.transpose_kid1": "false",
                "attr.batch_rule": "prefix",
                "attr.accum_dtype": "float32",
            },
        )

    def common_reshape(
        self,
        value: ValueHandle,
        result_shape: Sequence[int],
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        mapped_attrs = {
            "attr.target_shape": self._format_attr_shape(result_shape),
            **(attrs or {}),
        }
        return self.operator(common.RESHAPE, 1, [value], mapped_attrs)

    def common_transpose(
        self,
        value: ValueHandle,
        permutation: Sequence[int],
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        mapped_attrs = {
            "attr.permutation": ",".join(str(index) for index in permutation),
            **(attrs or {}),
        }
        return self.operator(common.TRANSPOSE, 1, [value], mapped_attrs)

    def common_residual_add(
        self,
        lhs: ValueHandle,
        rhs: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.RESIDUAL_ADD,
            operator_version(common.RESIDUAL_ADD),
            [lhs, rhs],
            attrs or {
                "attr.broadcast_rule": "none",
                "attr.shape_check": "exact",
                "attr.residual_path": "true",
            },
        )

    def common_linear(
        self,
        value: ValueHandle,
        weight: ValueHandle,
        bias: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.LINEAR,
            operator_version(common.LINEAR),
            [value, weight, bias],
            attrs or {
                "attr.has_bias": "true",
                "attr.transpose_input": "false",
                "attr.transpose_weight": "true",
                "attr.weight_layout": "OI",
            },
        )

    def common_linear_v3(
        self,
        value: ValueHandle,
        weight: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.LINEAR,
            3,
            [value, weight],
            attrs or {
                "attr.has_bias": "false",
                "attr.transpose_input": "false",
                "attr.transpose_weight": "true",
                "attr.weight_layout": "OI",
            },
        )

    def common_relu(
        self,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.RELU,
            operator_version(common.RELU),
            [value],
            attrs or {},
        )

    def common_flatten(
        self,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.FLATTEN,
            operator_version(common.FLATTEN),
            [value],
            attrs or {
                "attr.start_dim": "1",
                "attr.end_dim": "-1",
            },
        )

    def common_output_logits(
        self,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.OUTPUT_LOGITS,
            operator_version(common.OUTPUT_LOGITS),
            [value],
            attrs or {"attr.semantic": "logits"},
        )

    def common_output_logits_v3(
        self,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            common.OUTPUT_LOGITS,
            3,
            [value],
            attrs or {
                "attr.semantic": "token_logits",
                "attr.sequence_axis": "-2",
                "attr.vocabulary_axis": "-1",
            },
        )

    def transformer_token_embedding(
        self,
        tokens: ValueHandle,
        weight: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            transformer.TOKEN_EMBEDDING,
            1,
            [tokens, weight],
            attrs or {
                "attr.padding_idx": "none",
                "attr.bounds_policy": "runtime_check",
            },
        )

    def transformer_rms_norm(
        self,
        value: ValueHandle,
        scale: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            transformer.RMS_NORM,
            1,
            [value, scale],
            attrs or {
                "attr.axis": "-1",
                "attr.epsilon": "1e-05",
                "attr.accum_dtype": "float32",
            },
        )

    def transformer_rotary_embedding(
        self,
        value: ValueHandle,
        cos: ValueHandle,
        sin: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            transformer.ROTARY_EMBEDDING,
            1,
            [value, cos, sin],
            attrs or {
                "attr.head_layout": "BHSD",
                "attr.sequence_axis": "2",
                "attr.feature_axis": "3",
                "attr.pairing": "half_split",
                "attr.position_mode": "zero_based_static",
                "attr.position_offset": "0",
            },
        )

    def transformer_attention(
        self,
        query: ValueHandle,
        key: ValueHandle,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            transformer.ATTENTION,
            1,
            [query, key, value],
            attrs or {
                "attr.execution_mode": "full_sequence",
                "attr.mask_mode": "causal",
                "attr.head_layout": "BHSD",
                "attr.scale_mode": "inverse_sqrt_head_dim",
                "attr.softmax_axis": "-1",
                "attr.softmax_accum_dtype": "float32",
                "attr.cache_mode": "none",
            },
        )

    def transformer_swiglu(
        self,
        gate: ValueHandle,
        up: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            transformer.SWIGLU,
            1,
            [gate, up],
            attrs or {"attr.activation": "silu"},
        )

    def cnn_max_pool2d(
        self,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            cnn.MAX_POOL2D,
            operator_version(cnn.MAX_POOL2D),
            [value],
            attrs or {
                "attr.kernel_shape": "3,3",
                "attr.stride": "2,2",
                "attr.padding": "1,1",
                "attr.dilation": "1,1",
                "attr.ceil_mode": "false",
            },
        )

    def cnn_global_avg_pool2d(
        self,
        value: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            cnn.GLOBAL_AVG_POOL2D,
            operator_version(cnn.GLOBAL_AVG_POOL2D),
            [value],
            attrs or {
                "attr.output_size": "1,1",
                "attr.reduction_axes": "spatial",
            },
        )

    def cnn_conv2d(
        self,
        value: ValueHandle,
        weight: ValueHandle,
        bias: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            cnn.CONV2D,
            operator_version(cnn.CONV2D),
            [value, weight, bias],
            attrs or {
                "attr.kernel_shape": "3,3",
                "attr.stride": "1,1",
                "attr.padding": "0,0",
                "attr.dilation": "1,1",
                "attr.groups": "1",
                "attr.input_layout": "NCHW",
                "attr.weight_layout": "OIHW",
                "attr.output_layout": "NCHW",
            },
        )

    def cnn_batch_norm_infer(
        self,
        value: ValueHandle,
        scale: ValueHandle,
        bias: ValueHandle,
        running_mean: ValueHandle,
        running_var: ValueHandle,
        attrs: Optional[Mapping[str, str]] = None,
    ) -> OperatorHandle:
        return self.operator(
            cnn.BATCH_NORM_INFER,
            operator_version(cnn.BATCH_NORM_INFER),
            [value, scale, bias, running_mean, running_var],
            attrs or {
                "attr.epsilon": "1e-05",
                "attr.training": "false",
                "attr.input_layout": "NCHW",
                "attr.channel_axis": "1",
            },
        )


def load_builder(name: str) -> WhirlBuilder:
    return WhirlBuilder(load_backend(name))
