use crate::{
    compiler::{
        compiler::{Codegen, CodegenContext, Compiler},
        lib::convert::convert_to_type,
        qbe::{instruction::Instruction, r#type::Type, value::Value},
    },
    parser::enums::Return,
};

impl Codegen<'_> for Return {
    fn compile(self, compiler: &mut Compiler, ctx: &CodegenContext<'_>) -> Option<(Type, Value)> {
        let mut res = self.value.compile(
            compiler,
            &CodegenContext {
                is_return: true,
                ..ctx.clone()
            },
        );

        let ret_ty = ctx.func.borrow().return_type.clone();
        if let Some((ref ty, ref val)) = res
            && let Some(ret_ty) = ret_ty
        {
            res.replace(convert_to_type(
                compiler,
                ctx.func,
                ty.clone(),
                ret_ty,
                val.clone(),
                &self.location.clone(),
                &self.location.clone(),
                ctx.parent_location.clone().or(Some(self.location.clone())),
                false,
            ));
        }

        ctx.func.borrow_mut().add_instruction(Instruction::Return(
            res.map(|(ty, val)| (ty, val, self.location)),
        ));

        None
    }
}
