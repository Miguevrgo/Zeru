//! LLVM types for the IR's types, and addressing inside aggregates.
//!
//! Layouts: `Vec<T>` is `{ *T, len, cap }`, a slice `{ *T, len }`, `T?` is
//! `{ i1, T }`, `T!` is `{ i1, [N x unit] }` (sharing the payload slot between
//! `T` and `i32`), an enum whose variants carry nothing is its `i32` tag, and
//! one that carries values is `{ i32, [N x unit] }`, sized and aligned to its
//! largest variant.

use inkwell::{
    AddressSpace,
    types::{BasicType, BasicTypeEnum, IntType, PointerType, StructType},
    values::{BasicValue, BasicValueEnum, IntValue, PointerValue},
};

use crate::ty::{IntTy, Ty, TyKind, Types};

use super::Lower;

impl<'ctx> Lower<'_, 'ctx> {
    pub(super) fn ptr_type(&self) -> PointerType<'ctx> {
        self.context.ptr_type(AddressSpace::default())
    }

    pub(super) fn usize_type(&self) -> IntType<'ctx> {
        self.context.i64_type()
    }

    /// The constant `value` of type `ty`. A negative value is sign-extended:
    /// LLVM keeps the bits it is given, and a wider pattern than the type
    /// would make two equal constants compare unequal when folded.
    pub(super) fn int_const(ty: IntType<'ctx>, value: i128) -> IntValue<'ctx> {
        ty.const_int(value as u64, value < 0)
    }

    /// Whether a `ty` is an SSA value rather than memory.
    pub(super) fn is_scalar(&self, ty: Ty) -> bool {
        match self.types().kind(ty) {
            TyKind::Int(_)
            | TyKind::F32
            | TyKind::F64
            | TyKind::Bool
            | TyKind::Ptr(_)
            | TyKind::Ref(_)
            | TyKind::RefMut(_) => true,
            TyKind::Adt(..) => self.program.is_plain_enum(ty),
            _ => false,
        }
    }

    pub(super) fn llvm_ty(&mut self, ty: Ty) -> BasicTypeEnum<'ctx> {
        if let Some(&llvm) = self.llvm_types.get(&ty) {
            return llvm;
        }
        let context = self.context;
        let llvm: BasicTypeEnum = match self.types().kind(ty).clone() {
            TyKind::Int(int) => {
                let bits = std::num::NonZeroU32::new(int.bits()).expect("an integer has bits");
                context
                    .custom_width_int_type(bits)
                    .expect("a width LLVM supports")
                    .into()
            }
            TyKind::F32 => context.f32_type().into(),
            TyKind::F64 => context.f64_type().into(),
            TyKind::Bool => context.bool_type().into(),
            TyKind::Ptr(_) | TyKind::Ref(_) | TyKind::RefMut(_) => self.ptr_type().into(),
            TyKind::Vec(_) => {
                let usize_type = self.usize_type();
                context
                    .struct_type(
                        &[self.ptr_type().into(), usize_type.into(), usize_type.into()],
                        false,
                    )
                    .into()
            }
            TyKind::Slice(_) | TyKind::SliceMut(_) => context
                .struct_type(&[self.ptr_type().into(), self.usize_type().into()], false)
                .into(),
            TyKind::Optional(inner) => {
                let inner = self.llvm_ty(inner);
                context
                    .struct_type(&[context.bool_type().into(), inner], false)
                    .into()
            }
            TyKind::Result(ok) => {
                let (ok, err) = (self.llvm_ty(ok), self.llvm_ty(Types::I32));
                let area = self.payload_area(&[ok, err]);
                context
                    .struct_type(&[context.bool_type().into(), area], false)
                    .into()
            }
            TyKind::Array(elem, len) => self.llvm_ty(elem).array_type(len as u32).into(),
            TyKind::Tuple(parts) => {
                let parts: Vec<BasicTypeEnum> = parts.iter().map(|&p| self.llvm_ty(p)).collect();
                context.struct_type(&parts, false).into()
            }
            TyKind::Adt(..) | TyKind::Closure(_) if self.program.structs.contains_key(&ty) => {
                let named = context.opaque_struct_type(&self.types().show(ty));
                self.llvm_types.insert(ty, named.into());
                let fields = self.program.structs[&ty].fields.clone();
                let fields: Vec<BasicTypeEnum> = fields.iter().map(|&f| self.llvm_ty(f)).collect();
                named.set_body(&fields, false);
                named.into()
            }
            TyKind::Adt(..) if self.is_scalar(ty) => context.i32_type().into(),
            TyKind::Adt(..) => {
                let variants = self.program.enums[&ty].variants.clone();
                let payloads: Vec<BasicTypeEnum> = variants
                    .iter()
                    .filter_map(|f| self.payload_type(f).map(Into::into))
                    .collect();
                let area = self.payload_area(&payloads);
                context
                    .struct_type(&[context.i32_type().into(), area], false)
                    .into()
            }
            TyKind::Closure(_) => unreachable!("every closure gets a layout"),
            TyKind::Void | TyKind::Param(_) | TyKind::Infer(_) | TyKind::Error => {
                unreachable!("{} has no values", self.types().show(ty))
            }
        };
        self.llvm_types.insert(ty, llvm);
        llvm
    }

    pub(super) fn struct_type(&mut self, ty: Ty) -> StructType<'ctx> {
        self.llvm_ty(ty).into_struct_type()
    }

    /// The values a variant carries, laid out as one struct in the payload
    /// area of its enum.
    fn payload_type(&mut self, fields: &[Ty]) -> Option<StructType<'ctx>> {
        if fields.is_empty() {
            return None;
        }
        if let Some(&cached) = self.payload_types.get(fields) {
            return Some(cached);
        }
        let llvm: Vec<BasicTypeEnum> = fields.iter().map(|&f| self.llvm_ty(f)).collect();
        let shape = self.context.struct_type(&llvm, false);
        self.payload_types.insert(fields.to_vec(), shape);
        Some(shape)
    }

    /// An array type large enough and aligned enough for any type in `payloads`.
    fn payload_area(&self, payloads: &[BasicTypeEnum<'ctx>]) -> BasicTypeEnum<'ctx> {
        let size = payloads
            .iter()
            .map(|ty| self.target.get_abi_size(ty))
            .max()
            .unwrap_or(0);
        let align = payloads
            .iter()
            .map(|ty| self.target.get_abi_alignment(ty))
            .max()
            .unwrap_or(1);
        let unit = match align {
            0 | 1 => self.context.i8_type(),
            2 => self.context.i16_type(),
            4 => self.context.i32_type(),
            8 => self.context.i64_type(),
            _ => self.context.i128_type(),
        };
        let step = u64::from(self.target.get_abi_alignment(&unit)).max(1);
        unit.array_type(size.div_ceil(step) as u32).into()
    }

    pub(super) fn size_of(&mut self, ty: Ty) -> IntValue<'ctx> {
        let llvm = self.llvm_ty(ty);
        self.usize_type()
            .const_int(self.target.get_abi_size(&llvm), false)
    }

    pub(super) fn align_of(&mut self, ty: Ty) -> u32 {
        let llvm = self.llvm_ty(ty);
        self.target.get_abi_alignment(&llvm).max(1)
    }

    /// The address of part `at` of the aggregate of type `ty` at `base`.
    pub(super) fn field_ptr(
        &mut self,
        base: PointerValue<'ctx>,
        ty: Ty,
        at: u32,
    ) -> PointerValue<'ctx> {
        let at = match (at, self.types().kind(ty)) {
            (2, TyKind::Result(_)) => 1,
            _ => at,
        };
        let shape = self.struct_type(ty);
        self.builder
            .build_struct_gep(shape, base, at, "field")
            .unwrap()
    }

    pub(super) fn load_field(
        &mut self,
        base: PointerValue<'ctx>,
        ty: Ty,
        at: u32,
    ) -> BasicValueEnum<'ctx> {
        let shape = self.struct_type(ty);
        let field = self.field_ptr(base, ty, at);
        let field_type = match (at, self.types().kind(ty)) {
            (2, TyKind::Result(_)) => self.context.i32_type().into(),
            (1, TyKind::Result(ok)) => self.llvm_ty(*ok),
            _ => shape.get_field_type_at_index(at).unwrap(),
        };
        self.builder.build_load(field_type, field, "field").unwrap()
    }

    pub(super) fn store_field(
        &mut self,
        base: PointerValue<'ctx>,
        ty: Ty,
        at: u32,
        value: impl BasicValue<'ctx>,
    ) {
        let field = self.field_ptr(base, ty, at);
        self.builder.build_store(field, value).unwrap();
    }

    /// The element type of an array, a Vec or a slice.
    pub(super) fn element_ty(&self, seq: Ty) -> Ty {
        self.types()
            .elem(seq)
            .unwrap_or_else(|| unreachable!("{} has no elements", self.types().show(seq)))
    }

    /// The address of element `index` (a usize) of the sequence at `base`,
    /// unchecked.
    pub(super) fn element_ptr(
        &mut self,
        base: PointerValue<'ctx>,
        seq: Ty,
        index: IntValue<'ctx>,
    ) -> PointerValue<'ctx> {
        let elem = self.element_ty(seq);
        let elem_llvm = self.llvm_ty(elem);
        if let TyKind::Array(..) = self.types().kind(seq) {
            let array = self.llvm_ty(seq);
            let zero = self.usize_type().const_zero();
            return unsafe {
                self.builder
                    .build_in_bounds_gep(array, base, &[zero, index], "element")
                    .unwrap()
            };
        }
        let data = self.load_field(base, seq, 0).into_pointer_value();
        unsafe {
            self.builder
                .build_in_bounds_gep(elem_llvm, data, &[index], "element")
                .unwrap()
        }
    }

    /// The address of value `field` of `variant` in the enum at `base`.
    pub(super) fn variant_field_ptr(
        &mut self,
        base: PointerValue<'ctx>,
        ty: Ty,
        variant: u32,
        field: u32,
    ) -> PointerValue<'ctx> {
        let fields = self.program.enums[&ty].variants[variant as usize].clone();
        let payload = self
            .payload_type(&fields)
            .expect("the variant carries values");
        let area = self.field_ptr(base, ty, 1);
        self.builder
            .build_struct_gep(payload, area, field, "value")
            .unwrap()
    }

    pub(super) fn is_signed(&self, ty: Ty) -> bool {
        self.types().as_int(ty).is_none_or(IntTy::signed)
    }
}
