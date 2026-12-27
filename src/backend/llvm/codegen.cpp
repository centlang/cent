#include <llvm/IR/Constants.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Instructions.h>

#include "ast/module.h"

#include "ast/decl/fn_decl.h"
#include "ast/decl/var_decl.h"

#include "backend/llvm/types/alias.h"
#include "backend/llvm/types/enum.h"
#include "backend/llvm/types/generic.h"
#include "backend/llvm/types/type_param.h"

#include "backend/llvm/abi.h"
#include "backend/llvm/codegen.h"

#include "options.h"

namespace cent::backend {

Codegen::Codegen(
    std::unique_ptr<ast::Module> program, std::string_view filename,
    const llvm::DataLayout& layout)
: m_module{std::make_unique<llvm::Module>("", m_context)}, m_builder{m_context},
  m_program{std::move(program)}, m_filename{filename},
  m_units{std::filesystem::absolute(filename).parent_path()} {
    m_module->setDataLayout(layout);

    m_module->setTargetTriple(
#if LLVM_VERSION_MAJOR >= 21
        llvm::Triple{g_options.target_triple}
#else
        g_options.target_triple
#endif
    );
}

std::unique_ptr<llvm::Module> Codegen::generate() {
    auto* int8 = llvm::Type::getInt8Ty(m_context);
    auto* int16 = llvm::Type::getInt16Ty(m_context);
    auto* int32 = llvm::Type::getInt32Ty(m_context);
    auto* int64 = llvm::Type::getInt64Ty(m_context);
    auto* void_type = llvm::Type::getVoidTy(m_context);

    m_size = m_module->getDataLayout().getIntPtrType(m_context);

    m_primitive_types["i8"] = std::make_unique<types::I8>(int8);
    m_primitive_types["i16"] = std::make_unique<types::I16>(int16);
    m_primitive_types["i32"] = std::make_unique<types::I32>(int32);
    m_primitive_types["i64"] = std::make_unique<types::I64>(int64);
    m_primitive_types["isize"] = std::make_unique<types::ISize>(m_size);
    m_primitive_types["u8"] = std::make_unique<types::U8>(int8);
    m_primitive_types["u16"] = std::make_unique<types::U16>(int16);
    m_primitive_types["u32"] = std::make_unique<types::U32>(int32);
    m_primitive_types["u64"] = std::make_unique<types::U64>(int64);
    m_primitive_types["usize"] = std::make_unique<types::USize>(m_size);

    m_primitive_types["rune"] = std::make_unique<types::Rune>(int32);

    m_primitive_types["f32"] =
        std::make_unique<types::F32>(llvm::Type::getFloatTy(m_context));

    m_primitive_types["f64"] =
        std::make_unique<types::F64>(llvm::Type::getDoubleTy(m_context));

    m_primitive_types["bool"] = std::make_unique<types::Bool>(int8);

    m_primitive_types["never"] = std::make_unique<types::Never>(void_type);

    m_null_type = std::make_unique<types::Null>(nullptr);
    m_undefined_type = std::make_unique<types::Undefined>(nullptr);

    m_void_type = std::make_unique<types::Void>(void_type);

    m_slice_type = llvm::StructType::create(
        {llvm::PointerType::getUnqual(m_context), m_size});

    create_core();

    generate(*m_program);

    create_main();

    return std::move(m_module);
}

void Codegen::create_core() {
    auto* bool_type = m_primitive_types["bool"].get();

    auto* debug =
        llvm::ConstantInt::get(bool_type->llvm_type, !g_options.release);

    m_core_module.scopes["env"].names["DEBUG"] = {
        .element = {.type = bool_type, .value = debug}, .is_public = true};

    auto panic_fn = create_core_panic();

    auto* assert_type =
        get_fn_type(m_void_type.get(), {bool_type}, {}, false, false);

    auto* assert_fn = llvm::Function::Create(
        static_cast<llvm::FunctionType*>(assert_type->llvm_type),
        llvm::Function::PrivateLinkage, "core::assert", *m_module);

    auto* assert_entry = llvm::BasicBlock::Create(m_context, "", assert_fn);

    m_builder.SetInsertPoint(assert_entry);

    auto* assert_fail = llvm::BasicBlock::Create(m_context, "", assert_fn);
    auto* assert_ok = llvm::BasicBlock::Create(m_context, "", assert_fn);

    m_builder.CreateCondBr(
        to_condition(assert_fn->getArg(0)), assert_ok, assert_fail);

    m_builder.SetInsertPoint(assert_fail);

    std::string_view assert_message = "assertion failed";

    auto* assert_arg = llvm::ConstantStruct::get(
        m_slice_type, {m_builder.CreateGlobalString(
                           assert_message, "", 0, m_module.get(), false),
                       llvm::ConstantInt::get(m_size, assert_message.size())});

    m_builder.CreateCall(
        static_cast<llvm::Function*>(panic_fn.value), assert_arg);

    m_builder.CreateUnreachable();

    m_builder.SetInsertPoint(assert_ok);

    m_builder.CreateRetVoid();

    auto* dbg_assert = g_options.release ? nullptr : assert_fn;

    m_core_module.names = {
        {"panic", {.element = panic_fn, .is_public = true}},
        {"assert",
         {.element = {.type = assert_type, .value = assert_fn},
          .is_public = true}},
        {"dbg_assert",
         {.element = {.type = assert_type, .value = dbg_assert},
          .is_public = true}}};

    create_core_mem();
}

Value Codegen::create_core_panic() {
    auto* never = m_primitive_types["never"].get();
    auto* i32_type = m_primitive_types["i32"].get();
    auto* u8_slice = get_slice_type(m_primitive_types["u8"].get(), false);

    auto* panic_type = get_fn_type(never, {u8_slice}, {}, false, false);

    auto* panic = llvm::Function::Create(
        static_cast<llvm::FunctionType*>(panic_type->llvm_type),
        llvm::Function::PrivateLinkage, "core::panic", *m_module);

    auto* panic_entry = llvm::BasicBlock::Create(m_context, "", panic);

    m_builder.SetInsertPoint(panic_entry);

    if (m_triple.getOS() != llvm::Triple::Linux) {
        m_builder.CreateUnreachable();
        return {.type = panic_type, .value = panic};
    }

    auto* ptr_type = llvm::PointerType::getUnqual(m_context);

    auto* fputs_type = llvm::FunctionType::get(
        i32_type->llvm_type, {ptr_type, ptr_type}, false);

    auto* fputs_fn = llvm::Function::Create(
        fputs_type, llvm::Function::ExternalLinkage, "fputs", *m_module);

    auto* fwrite_type = llvm::FunctionType::get(
        m_size, {ptr_type, m_size, m_size, ptr_type}, false);

    auto* fwrite_fn = llvm::Function::Create(
        fwrite_type, llvm::Function::ExternalLinkage, "fwrite", *m_module);

    auto* fputc_type = llvm::FunctionType::get(
        i32_type->llvm_type, {i32_type->llvm_type, ptr_type}, false);

    auto* fputc_fn = llvm::Function::Create(
        fputc_type, llvm::Function::ExternalLinkage, "fputc", *m_module);

    auto* stderr_ = new llvm::GlobalVariable{
        *m_module, ptr_type, false, llvm::GlobalValue::ExternalLinkage,
        nullptr,   "stderr"};

    auto* exit_type = get_fn_type(never, {i32_type}, {}, false, false);

    auto* exit_fn = llvm::Function::Create(
        static_cast<llvm::FunctionType*>(exit_type->llvm_type),
        llvm::Function::ExternalLinkage, "exit", *m_module);

    auto* stderr_value = m_builder.CreateLoad(ptr_type, stderr_);

    auto* panic_begin_str =
        m_builder.CreateGlobalString("panic: ", "", 0, m_module.get());

    m_builder.CreateCall(fputs_fn, {panic_begin_str, stderr_value});

    Value panic_message_val{
        .type = u8_slice, .value = alloca_arg(0, u8_slice), .ptr_depth = 1};

    auto* message_len =
        load_struct_member(m_size, panic_message_val, slice_member_len);

    auto* message_ptr =
        load_struct_member(ptr_type, panic_message_val, slice_member_ptr);

    m_builder.CreateCall(
        fwrite_fn, {message_ptr, llvm::ConstantInt::get(m_size, 1), message_len,
                    stderr_value});

    m_builder.CreateCall(
        fputc_fn,
        {llvm::ConstantInt::get(i32_type->llvm_type, '\n'), stderr_value});

    m_builder.CreateCall(
        exit_fn, llvm::ConstantInt::getSigned(i32_type->llvm_type, 1));

    m_builder.CreateUnreachable();

    return {.type = panic_type, .value = panic};
}

void Codegen::create_core_mem() {
    auto* t_param = new types::TypeParam("T");
    auto* usize = m_primitive_types["usize"].get();

    auto gen_fn = [&](GenericFunction func) -> GenericFunction* {
        m_generic_fn_pool.push_back(
            std::make_unique<GenericFunction>(std::move(func)));

        return m_generic_fn_pool.back().get();
    };

    m_core_module.scopes["mem"].generic_fns["as_mut_slice"] = {
        .element = gen_fn({
            .offset = 0,
            .name = "as_mut_slice",
            .return_type = get_slice_type(t_param, true),
            .params =
                {
                    {.name = "ptr",
                     .type = get_ptr_type(t_param, true),
                     .is_mutable = false},
                    {.name = "len", .type = usize, .is_mutable = false},
                },
            .default_args = {},
            .type_params = {t_param},
            .parent_type_params = {},
            .kind = GenericFunction::FnKind::AsMutSlice,
            .has_params = false,
            .prefix = "",
            .source_file = "",
        }),
        .is_public = true,
    };

    m_core_module.scopes["mem"].generic_fns["as_slice"] = {
        .element = gen_fn({
            .offset = 0,
            .name = "as_slice",
            .return_type = get_slice_type(t_param, false),
            .params =
                {
                    {.name = "ptr",
                     .type = get_ptr_type(t_param, false),
                     .is_mutable = false},
                    {.name = "len", .type = usize, .is_mutable = false},
                },
            .default_args = {},
            .type_params = {t_param},
            .parent_type_params = {},
            .kind = GenericFunction::FnKind::AsSlice,
            .has_params = false,
            .prefix = "",
            .source_file = "",
        }),
        .is_public = true,
    };

    m_core_module.scopes["mem"].generic_fns["sizeof"] = {
        .element = gen_fn({
            .offset = 0,
            .name = "sizeof",
            .return_type = usize,
            .params = {},
            .default_args = {},
            .type_params = {t_param},
            .parent_type_params = {},
            .kind = GenericFunction::FnKind::Sizeof,
            .has_params = false,
            .prefix = "",
            .source_file = "",
        }),
        .is_public = true,
    };
}

void Codegen::create_main() {
    if (g_options.emit_type == EmitType::Obj) {
        return;
    }

    if (m_module->getFunction("main")) {
        return;
    }

    const auto& user_main = m_scope.names["main"].element;

    if (!user_main.ok()) {
        return;
    }

    auto* user_main_fn = static_cast<types::Function*>(user_main.type);

    auto* int32 = llvm::Type::getInt32Ty(m_context);
    auto* pointer = llvm::PointerType::getUnqual(m_context);

    auto* real_main = llvm::Function::Create(
        llvm::FunctionType::get(int32, {int32, pointer}, false),
        llvm::Function::ExternalLinkage, "main", *m_module);

    auto* entry = llvm::BasicBlock::Create(m_context, "", real_main);

    m_builder.SetInsertPoint(entry);

    auto invalid_signature = [&] {
        log::error("invalid `main` signature");
        m_had_error = true;
    };

    auto create_main_call = [&]() -> llvm::Value* {
        auto* llvm_fn = static_cast<llvm::Function*>(user_main.value);

        if (user_main_fn->param_types.empty()) {
            return m_builder.CreateCall(llvm_fn);
        }

        auto* arg_type = get_slice_type(m_primitive_types["u8"].get(), false);
        auto* args_type = get_slice_type(arg_type, false);

        if (user_main_fn->param_types.size() != 1 ||
            user_main_fn->param_types[0] != args_type) {
            invalid_signature();
            return nullptr;
        }

        auto* argc = real_main->getArg(0);
        auto* argv = real_main->getArg(1);

        auto* result_args = m_builder.CreateAlloca(arg_type->llvm_type, argc);
        auto* result_slice = m_builder.CreateAlloca(args_type->llvm_type);
        auto* index = m_builder.CreateAlloca(int32);

        m_builder.CreateStore(llvm::ConstantInt::getSigned(int32, 0), index);

        auto* cond = llvm::BasicBlock::Create(m_context, "", real_main);
        auto* body = llvm::BasicBlock::Create(m_context, "", real_main);
        auto* end = llvm::BasicBlock::Create(m_context, "", real_main);

        m_builder.CreateBr(cond);
        m_builder.SetInsertPoint(cond);

        auto* index_val = m_builder.CreateLoad(int32, index);

        m_builder.CreateCondBr(
            m_builder.CreateICmpSLT(index_val, argc), body, end);

        m_builder.SetInsertPoint(body);

        auto* result_arg =
            m_builder.CreateGEP(arg_type->llvm_type, result_args, index_val);

        auto* argv_arg = m_builder.CreateLoad(
            pointer, m_builder.CreateGEP(argv->getType(), argv, index_val));

        auto* strlen_fn = m_module->getFunction("strlen");

        if (!strlen_fn) {
            strlen_fn = llvm::Function::Create(
                llvm::FunctionType::get(m_size, pointer, false),
                llvm::Function::ExternalLinkage, "strlen", *m_module);
        }

        auto* result_arg_len = m_builder.CreateCall(strlen_fn, argv_arg);

        m_builder.CreateStore(
            argv_arg, m_builder.CreateStructGEP(
                          arg_type->llvm_type, result_arg, slice_member_ptr));

        m_builder.CreateStore(
            result_arg_len,
            m_builder.CreateStructGEP(
                arg_type->llvm_type, result_arg, slice_member_len));

        m_builder.CreateStore(
            m_builder.CreateAdd(
                m_builder.CreateLoad(int32, index),
                llvm::ConstantInt::getSigned(int32, 1)),
            index);

        m_builder.CreateBr(cond);
        m_builder.SetInsertPoint(end);

        m_builder.CreateStore(
            result_args,
            m_builder.CreateStructGEP(
                args_type->llvm_type, result_slice, slice_member_ptr));

        m_builder.CreateStore(
            m_builder.CreateSExt(argc, m_size),
            m_builder.CreateStructGEP(
                args_type->llvm_type, result_slice, slice_member_len));

        return m_builder.CreateCall(
            llvm_fn,
            {m_builder.CreateLoad(args_type->llvm_type, result_slice)});
    };

    llvm::Value* result = create_main_call();

    if (!result) {
        return;
    }

    auto* base_return_type = unwrap_type(user_main_fn->return_type);

    if (is<types::Void>(base_return_type)) {
        m_builder.CreateRet(llvm::ConstantInt::get(int32, 0));
        return;
    }

    if (is<types::I32>(base_return_type)) {
        m_builder.CreateRet(result);
        return;
    }

    invalid_signature();
}

void Codegen::generate(const ast::Module& module) {
    const auto iterator = m_generated_modules.find(module.path);

    if (iterator != m_generated_modules.end() &&
        m_current_scope != &iterator->second) {
        *m_current_scope = iterator->second;
        return;
    }

    auto filename = m_filename;
    auto* scope = m_current_scope;
    auto scope_prefix = m_current_scope_prefix;
    auto unit = m_current_unit;

    m_current_scope->scopes["core"] = m_core_module;

    for (const auto& imported : module.imports) {
        report_invalid_attrs(imported.attributes, {});

        if (!matches_target(imported.attributes)) {
            continue;
        }

        auto& submodule = *imported.module;

        m_filename = submodule.path.string();
        m_current_unit = get_unit(m_filename);
        m_current_scope_prefix = *submodule.name;

        if (imported.named_imports.empty()) {
            m_current_scope = &scope->scopes[*submodule.name];
            generate(submodule);
            continue;
        }

        if (auto generated = m_generated_modules.find(submodule.path);
            generated != m_generated_modules.end()) {
            m_current_scope = &generated->second;
        } else {
            m_current_scope = &m_generated_modules[submodule.path];
            generate(submodule);
        }

        m_filename = filename;

        for (const auto& imp : imported.named_imports) {
            copy_import(imp, *scope);
        }
    }

    m_filename = filename;
    m_current_scope = scope;
    m_current_scope_prefix = scope_prefix;
    m_current_unit = unit;

    for (const auto& type : module.types) {
        if (!matches_target(type->attributes)) {
            continue;
        }

        type->codegen(*this);
    }

    for (const auto& variable : module.variables) {
        if (!matches_target(variable->attributes)) {
            continue;
        }

        variable->codegen(*this);
    }

    for (const auto& function : module.functions) {
        if (!matches_target(function->attributes)) {
            continue;
        }

        generate_fn_proto(*function);
    }

    for (const auto& for_block : module.for_blocks) {
        if (!matches_target(for_block->attributes)) {
            continue;
        }

        generate_for_block_protos(*for_block);
    }

    for (const auto& function : module.functions) {
        if (!matches_target(function->attributes)) {
            continue;
        }

        if (function->block && function->type_params.empty()) {
            function->codegen(*this);
        }
    }

    for (const auto& for_block : module.for_blocks) {
        if (!matches_target(for_block->attributes)) {
            continue;
        }

        for_block->codegen(*this);
    }

    m_generated_modules[module.path] = *m_current_scope;
}

bool Codegen::deduce_type_arg(
    Type* param, Type* arg, const std::vector<types::TypeParam*>& type_params,
    std::vector<Type*>& deduced_args) {
    param = unwrap_type(param);
    arg = unwrap_type(arg);

    if (auto* t_param = dyn_cast<types::TypeParam>(param)) {
        for (std::size_t i = 0; i < type_params.size(); ++i) {
            if (type_params[i] == t_param) {
                if (deduced_args[i] && deduced_args[i] != arg) {
                    return false;
                }

                deduced_args[i] = arg;
                return true;
            }
        }

        return false;
    }

    if (auto* param_struct = dyn_cast<types::GenericStructInst>(param)) {
        auto* arg_struct = dyn_cast<types::Struct>(arg);

        if (!arg_struct || param_struct->type != arg_struct->origin) {
            return false;
        }

        for (std::size_t i = 0; i < param_struct->type->fields.size(); ++i) {
            auto& param_field = param_struct->type->fields[i];

            auto* resolved_field_type = inst_type_param(
                param_struct->type->type_params, param_struct->args,
                param_field.type);

            for (auto& [name, index] : m_members[static_cast<llvm::StructType*>(
                     arg_struct->llvm_type)]) {
                if (name == param_field.name) {
                    if (!deduce_type_arg(
                            resolved_field_type, arg_struct->fields[index],
                            type_params, deduced_args)) {
                        return false;
                    }

                    break;
                }
            }
        }

        return true;
    }

    if (auto* param_union = dyn_cast<types::GenericUnionInst>(param)) {
        auto* arg_union = dyn_cast<types::Union>(arg);

        if (!arg_union || param_union->type != arg_union->origin) {
            return false;
        }

        for (std::size_t i = 0; i < param_union->type->fields.size(); ++i) {
            auto& param_field = param_union->type->fields[i];

            auto* resolved_field_type = inst_type_param(
                param_union->type->type_params, param_union->args,
                param_field.type);

            auto* llvm_struct_type = arg_union->llvm_type;

            for (auto& [name, index] :
                 m_members[static_cast<llvm::StructType*>(llvm_struct_type)]) {
                if (name == param_field.name) {
                    if (!deduce_type_arg(
                            resolved_field_type, arg_union->fields[index],
                            type_params, deduced_args)) {
                        return false;
                    }

                    break;
                }
            }
        }

        return true;
    }

    if (auto* param_ptr = dyn_cast<types::Pointer>(param)) {
        if (auto* arg_ptr = dyn_cast<types::Pointer>(arg)) {
            return deduce_type_arg(
                param_ptr->type, arg_ptr->type, type_params, deduced_args);
        }

        return false;
    }

    if (auto* param_opt = dyn_cast<types::Optional>(param)) {
        if (auto* arg_opt = dyn_cast<types::Optional>(arg)) {
            return deduce_type_arg(
                param_opt->type, arg_opt->type, type_params, deduced_args);
        }

        return deduce_type_arg(param_opt->type, arg, type_params, deduced_args);
    }

    if (auto* param_slice = dyn_cast<types::Slice>(param)) {
        if (auto* arg_slice = dyn_cast<types::Slice>(arg)) {
            return deduce_type_arg(
                param_slice->type, arg_slice->type, type_params, deduced_args);
        }

        if (auto* arg_array = dyn_cast<types::Array>(arg)) {
            return deduce_type_arg(
                param_slice->type, arg_array->type, type_params, deduced_args);
        }

        if (auto* arg_array = dyn_cast<types::VarLenArray>(arg)) {
            return deduce_type_arg(
                param_slice->type, arg_array->type, type_params, deduced_args);
        }

        return false;
    }

    if (auto* param_array = dyn_cast<types::Array>(param)) {
        if (auto* arg_array = dyn_cast<types::Array>(arg)) {
            if (param_array->size != arg_array->size) {
                return false;
            }

            return deduce_type_arg(
                param_array->type, arg_array->type, type_params, deduced_args);
        }

        return false;
    }

    if (auto* param_range = dyn_cast<types::Range>(param)) {
        if (auto* arg_range = dyn_cast<types::Range>(arg)) {
            return deduce_type_arg(
                param_range->type, arg_range->type, type_params, deduced_args);
        }

        return false;
    }

    if (auto* param_tuple = dyn_cast<types::Tuple>(param)) {
        auto* arg_tuple = dyn_cast<types::Tuple>(arg);

        if (!arg_tuple ||
            param_tuple->types.size() != arg_tuple->types.size()) {
            return false;
        }

        for (std::size_t i = 0; i < param_tuple->types.size(); ++i) {
            if (!deduce_type_arg(
                    param_tuple->types[i], arg_tuple->types[i], type_params,
                    deduced_args)) {
                return false;
            }
        }

        return true;
    }

    if (auto* param_fn = dyn_cast<types::Function>(param)) {
        auto* arg_fn = dyn_cast<types::Function>(arg);

        if (!arg_fn ||
            param_fn->param_types.size() != arg_fn->param_types.size()) {
            return false;
        }

        if (!deduce_type_arg(
                param_fn->return_type, arg_fn->return_type, type_params,
                deduced_args)) {
            return false;
        }

        for (std::size_t i = 0; i < param_fn->param_types.size(); ++i) {
            if (!deduce_type_arg(
                    param_fn->param_types[i], arg_fn->param_types[i],
                    type_params, deduced_args)) {
                return false;
            }
        }

        return true;
    }

    return true;
}

Type* Codegen::inst_type_param(
    const std::vector<types::TypeParam*>& params,
    const std::vector<Type*>& args, Type* type) {
    auto* base_type = unwrap_type(type);

    if (auto* t_param = dyn_cast<types::TypeParam>(base_type)) {
        for (std::size_t i = 0; i < params.size(); ++i) {
            if (params[i] == t_param) {
                return args[i];
            }
        }

        return nullptr;
    }

    if (auto* t_struct = dyn_cast<types::GenericStructInst>(base_type)) {
        std::vector<Type*> new_args;
        new_args.reserve(t_struct->args.size());

        bool all_resolved = true;

        for (auto* arg : t_struct->args) {
            auto* resolved = inst_type_param(params, args, arg);

            if (!resolved) {
                return nullptr;
            }

            if (!resolved->llvm_type) {
                all_resolved = false;
            }

            new_args.push_back(resolved);
        }

        if (all_resolved) {
            return inst_generic_struct(t_struct->type, new_args);
        }

        m_named_types.push_back(
            std::make_unique<types::GenericStructInst>(
                t_struct->type, new_args));

        return m_named_types.back().get();
    }

    if (auto* t_union = dyn_cast<types::GenericUnionInst>(base_type)) {
        std::vector<Type*> new_args;
        new_args.reserve(t_union->args.size());

        bool all_resolved = true;

        for (auto* arg : t_union->args) {
            auto* resolved = inst_type_param(params, args, arg);

            if (!resolved) {
                return nullptr;
            }

            if (!resolved->llvm_type) {
                all_resolved = false;
            }

            new_args.push_back(resolved);
        }

        if (all_resolved) {
            return inst_generic_union(t_union->type, new_args);
        }

        m_named_types.push_back(
            std::make_unique<types::GenericUnionInst>(t_union->type, new_args));

        return m_named_types.back().get();
    }

    if (auto* ptr = dyn_cast<types::Pointer>(base_type)) {
        return get_ptr_type(
            inst_type_param(params, args, ptr->type), ptr->is_mutable);
    }

    if (auto* optional = dyn_cast<types::Optional>(base_type)) {
        return get_optional_type(inst_type_param(params, args, optional->type));
    }

    if (auto* range = dyn_cast<types::Range>(base_type)) {
        return get_range_type(
            inst_type_param(params, args, range->type), range->inclusive);
    }

    if (auto* array = dyn_cast<types::Array>(base_type)) {
        return get_array_type(
            inst_type_param(params, args, array->type), array->size);
    }

    if (auto* slice = dyn_cast<types::Slice>(base_type)) {
        return get_slice_type(
            inst_type_param(params, args, slice->type), slice->is_mutable);
    }

    if (auto* tuple = dyn_cast<types::Tuple>(base_type)) {
        std::vector<Type*> types;
        types.reserve(tuple->types.size());

        for (auto& element : tuple->types) {
            types.push_back(inst_type_param(params, args, element));
        }

        return get_tuple_type(types);
    }

    if (auto* func = dyn_cast<types::Function>(base_type)) {
        Type* return_type = inst_type_param(params, args, func->return_type);

        std::vector<Type*> param_types;
        param_types.reserve(func->param_types.size());

        for (auto& param_type : func->param_types) {
            param_types.push_back(inst_type_param(params, args, param_type));
        }

        return get_fn_type(
            return_type, param_types, func->default_args, func->variadic,
            func->has_params);
    }

    return type;
}

types::Struct* Codegen::inst_generic_struct(
    GenericStruct* type, const std::vector<Type*>& types) {
    auto& result = m_generic_struct_inst[type][types];

    if (result) {
        return result.get();
    }

    auto name = type->name + type_args_to_string(types);
    auto* llvm_struct_type = llvm::StructType::create(m_context, name);

    result = std::make_unique<types::Struct>(
        llvm_struct_type, name, std::vector<Type*>{}, false, type, types);

    struct Field {
        Type* type;
        std::string_view name;
        std::size_t size;
    };

    std::vector<Field> fields;
    fields.reserve(type->fields.size());

    for (const auto& field : type->fields) {
        auto* field_type =
            inst_type_param(type->type_params, types, field.type);

        auto size =
            m_module->getDataLayout().getTypeAllocSize(field_type->llvm_type);

        fields.emplace_back(field_type, field.name, size);
    }

    std::ranges::sort(fields, [](const auto& left, const auto& right) {
        return left.size > right.size;
    });

    std::vector<llvm::Type*> llvm_fields;
    std::vector<Type*> type_fields;
    llvm_fields.reserve(fields.size());
    type_fields.reserve(fields.size());

    std::size_t max_element = 0;
    std::size_t total_size = 0;

    for (std::size_t i = 0; i < fields.size(); ++i) {
        const auto& field = fields[i];

        llvm_fields.push_back(field.type->llvm_type);
        type_fields.push_back(field.type);

        max_element = std::max<std::size_t>(
            std::min<std::size_t>(
                field.size, m_module->getDataLayout().getTypeAllocSize(m_size)),
            max_element);

        total_size += field.size;
        m_members[llvm_struct_type][field.name] = i;
    }

    if (max_element > 0) {
        auto rem = total_size % max_element;

        if (rem != 0) {
            llvm_fields.push_back(
                llvm::ArrayType::get(
                    llvm::Type::getInt8Ty(m_context), max_element - rem));
        }
    }

    llvm_struct_type->setBody(llvm_fields, false);

    result->fields = type_fields;
    result->has_tail = llvm_fields.size() != type_fields.size();

    return result.get();
}

types::Union* Codegen::inst_generic_union(
    GenericUnion* type, const std::vector<Type*>& types) {
    auto& result = m_generic_union_inst[type][types];

    if (result) {
        return result.get();
    }

    auto name = type->name + type_args_to_string(types);

    auto* llvm_struct_type = llvm::StructType::create(m_context, name);

    std::vector<Type*> fields;
    fields.reserve(type->fields.size());

    for (std::size_t i = 0; i < type->fields.size(); ++i) {
        const auto& field = type->fields[i];

        auto* field_type =
            inst_type_param(type->type_params, types, field.type);

        fields.push_back(field_type);
        m_members[llvm_struct_type][field.name] = i;
    }

    std::size_t max = 0;
    llvm::Type* max_type = nullptr;

    auto layout = m_module->getDataLayout();

    for (const auto& field : fields) {
        auto size = layout.getTypeAllocSize(field->llvm_type);

        if (size > max) {
            max = size;
            max_type = field->llvm_type;
        }
    }

    if (!type->tag_type) {
        llvm_struct_type->setBody(max_type);

        result = std::make_unique<types::Union>(
            llvm_struct_type, name, std::move(fields), nullptr, type->implicit,
            type, types);

        return result.get();
    }

    llvm_struct_type->setBody({max_type, type->tag_type->llvm_type});

    result = std::make_unique<types::Union>(
        llvm_struct_type, name, std::move(fields), type->tag_type,
        type->implicit, type, types);

    return result.get();
}

Value Codegen::inst_generic_fn(
    GenericFunction* function, const std::vector<Type*>& types,
    const std::vector<Type*>& parent_types) {
    std::vector<Type*> type_args;

    type_args.reserve(parent_types.size() + types.size());

    type_args.insert(type_args.end(), parent_types.begin(), parent_types.end());
    type_args.insert(type_args.end(), types.begin(), types.end());

    auto& generic_fn_inst = m_generic_fns_inst[function];

    auto result = generic_fn_inst.find(type_args);

    if (result != generic_fn_inst.end()) {
        return result->second;
    }

    std::vector<types::TypeParam*> type_params;

    type_params.reserve(
        function->parent_type_params.size() + function->type_params.size());

    type_params.insert(
        type_params.end(), function->parent_type_params.begin(),
        function->parent_type_params.end());

    type_params.insert(
        type_params.end(), function->type_params.begin(),
        function->type_params.end());

    std::vector<Type*> param_types;
    param_types.reserve(function->params.size());

    for (const auto& param : function->params) {
        param_types.push_back(
            inst_type_param(type_params, type_args, param.type));
    }

    if (function->has_params &&
        (param_types.empty() || !is<types::Slice>(param_types.back()))) {
        error(function->offset, "params parameter must be of slice type");
        return Value::poisoned();
    }

    std::vector<llvm::Constant*> default_args;
    default_args.reserve(function->default_args.size());

    for (std::size_t i = 0; i < function->default_args.size(); ++i) {
        const auto* arg = function->default_args[i];
        auto value = arg->codegen(*this);

        if (!value.ok()) {
            return Value::poisoned();
        }

        auto* type =
            param_types[i + param_types.size() - function->default_args.size()];

        auto val = cast_or_error(arg->offset, type, value);

        if (!val.ok()) {
            return Value::poisoned();
        }

        auto* constant = get_constant(val);

        if (!constant) {
            error(arg->offset, "not a constant");
            return Value::poisoned();
        }

        default_args.push_back(constant);
    }

    auto name = prefix_join(
        function->prefix + type_args_to_string(parent_types),
        function->name + type_args_to_string(types));

    auto* fn_type = get_fn_type(
        inst_type_param(type_params, type_args, function->return_type),
        std::move(param_types), std::move(default_args), false,
        function->has_params);

    auto* llvm_fn_type = static_cast<llvm::FunctionType*>(fn_type->llvm_type);

    auto* llvm_function = llvm::Function::Create(
        llvm_fn_type, llvm::Function::PrivateLinkage, name, *m_module);

    add_fn_attrs(llvm_function, fn_type, false);

    auto* entry = llvm::BasicBlock::Create(m_context, "", llvm_function);

    auto* insert_point = m_builder.GetInsertBlock();
    m_builder.SetInsertPoint(entry);

    auto* current_function = m_current_function;
    auto* current_scope = m_current_scope;

    auto current_scope_names = m_current_scope->names;
    auto current_scope_types = m_current_scope->types;

    m_current_function = fn_type;

    if (function->scope) {
        m_current_scope = function->scope;
    }

    for (std::size_t i = 0; i < function->params.size(); ++i) {
        const auto& param = function->params[i];

        auto* variable =
            alloca_arg(fn_type->sret ? i + 1 : i, fn_type->param_types[i]);

        m_current_scope->names[param.name] = {
            .element =
                {.type = fn_type->param_types[i],
                 .value = variable,
                 .ptr_depth = 1,
                 .is_mutable = param.is_mutable},
            .unit = m_current_unit};
    }

    for (std::size_t i = 0; i < function->parent_type_params.size(); ++i) {
        m_named_types.push_back(
            std::make_unique<types::Alias>(
                type_args[i]->llvm_type, function->parent_type_params[i]->name,
                type_args[i], false));

        m_current_scope->types[function->parent_type_params[i]->name] = {
            .element = m_named_types.back().get(), .is_public = true};
    }

    for (std::size_t i = 0; i < function->type_params.size(); ++i) {
        auto index = function->parent_type_params.size() + i;

        m_named_types.push_back(
            std::make_unique<types::Alias>(
                type_args[index]->llvm_type, function->type_params[i]->name,
                type_args[index], false));

        m_current_scope->types[function->type_params[i]->name] = {
            .element = m_named_types.back().get(), .is_public = true};
    }

    if (function->self_type) {
        m_current_scope->types["Self"] = {
            .element =
                inst_type_param(type_params, type_args, function->self_type),
            .is_public = true};
    }

    auto filename = m_filename;

    if (!function->source_file.empty()) {
        m_filename = function->source_file;
    }

    auto defer_scopes = std::move(m_defer_scopes);
    auto scope_prefix = m_current_scope_prefix;

    function->block->codegen(*this);

    m_defer_scopes = std::move(defer_scopes);

    m_current_scope_prefix = scope_prefix;
    m_filename = filename;

    m_current_scope = current_scope;

    m_current_scope->names = current_scope_names;
    m_current_scope->types = current_scope_types;

    m_current_function = current_function;

    if (m_builder.GetInsertBlock()->getTerminator()) {
        m_builder.SetInsertPoint(insert_point);
        generic_fn_inst[type_args] =
            Value{.type = fn_type, .value = llvm_function};

        return generic_fn_inst[type_args];
    }

    if (!m_current_fn_had_error &&
        !is<types::Void, types::Never>(fn_type->return_type)) {
        error(function->offset, "non-void function does not return a value");
        m_builder.SetInsertPoint(insert_point);
        return Value::poisoned();
    }

    if (is<types::Never>(fn_type->return_type)) {
        m_builder.CreateUnreachable();
    } else {
        m_builder.CreateRetVoid();
    }

    m_builder.SetInsertPoint(insert_point);

    generic_fn_inst[types] = Value{.type = fn_type, .value = llvm_function};
    return generic_fn_inst[types];
}

Value Codegen::primitive_cast_constant(
    Type* type, const Value& value, bool implicit) {
    auto* constant = llvm::dyn_cast<llvm::ConstantInt>(value.value);

    if (!constant) {
        return Value::poisoned();
    }

    auto* base_type = unwrap_type(type, !implicit);
    auto* base_value_type = unwrap_type(value.type, !implicit);

    bool value_is_sint = base_value_type->is_sint();

    bool value_is_uint =
        base_value_type->is_uint() ||
        (!implicit && is<types::Rune, types::Bool>(base_value_type));

    bool type_is_sint = base_type->is_sint();

    bool type_is_uint =
        base_type->is_uint() || (!implicit && is<types::Rune>(base_type));

    if (!type_is_sint && !type_is_uint) {
        return Value::poisoned();
    }

    auto size_bits = base_type->llvm_type->getIntegerBitWidth();
    const auto& val = constant->getValue();

    bool non_lossy = [&] {
        if (value_is_uint && type_is_uint && val.isIntN(size_bits)) {
            return true;
        }

        if (value_is_sint && type_is_sint && val.isSignedIntN(size_bits)) {
            return true;
        }

        if (value_is_sint && type_is_uint && val.isNonNegative() &&
            val.isIntN(size_bits)) {
            return true;
        }

        return value_is_uint && type_is_sint && val.isSignedIntN(size_bits);
    }();

    if (!non_lossy) {
        return Value::poisoned();
    }

    return {
        .type = type,
        .value = llvm::ConstantInt::get(
            base_type->llvm_type,
            type_is_sint ? static_cast<std::uint64_t>(val.getSExtValue())
                         : val.getZExtValue())};
}

Value Codegen::primitive_cast(Type* type, const Value& value, bool implicit) {
    using enum llvm::Instruction::CastOps;

    auto* base_type = unwrap_type(type, !implicit);
    auto* base_value_type = unwrap_type(value.type, !implicit);

    bool value_is_float = base_value_type->is_float();
    bool value_is_sint = base_value_type->is_sint();
    bool value_is_ptr = is<types::Pointer>(base_value_type);

    bool value_is_uint =
        base_value_type->is_uint() ||
        (!implicit && is<types::Rune, types::Bool>(base_value_type));

    if (!implicit) {
        if (auto* type = dyn_cast<types::Enum>(base_value_type)) {
            value_is_sint = type->type->is_sint();
            value_is_uint = type->type->is_uint();
        }
    }

    if (!value_is_float && !value_is_sint && !value_is_uint && !value_is_ptr) {
        return Value::poisoned();
    }

    bool type_is_float = base_type->is_float();
    bool type_is_sint = base_type->is_sint();
    bool type_is_ptr = is<types::Pointer>(base_type);

    bool type_is_uint =
        base_type->is_uint() || (!implicit && is<types::Rune>(base_type));

    if (!implicit) {
        if (auto* type = dyn_cast<types::Enum>(base_type)) {
            type_is_sint = type->type->is_sint();
            type_is_uint = type->type->is_uint();
        }
    }

    auto constant_result = primitive_cast_constant(type, value, implicit);

    if (constant_result.ok()) {
        return constant_result;
    }

    auto layout = m_module->getDataLayout();

    auto from_size = layout.getTypeAllocSize(base_value_type->llvm_type);
    auto to_size = layout.getTypeAllocSize(base_type->llvm_type);

    llvm::Instruction::CastOps cast_op = CastOpsEnd;

    if (value_is_float) {
        if (type_is_float) {
            if (to_size > from_size) {
                cast_op = FPExt;
            } else if (!implicit) {
                cast_op = FPTrunc;
            }
        } else if (!implicit && type_is_sint) {
            cast_op = FPToSI;
        } else if (!implicit && type_is_uint) {
            cast_op = FPToUI;
        }
    } else if (value_is_sint) {
        if (type_is_float) {
            cast_op = SIToFP;
        } else if (type_is_sint || (!implicit && type_is_uint)) {
            if (to_size > from_size) {
                cast_op = SExt;
            } else if (to_size < from_size) {
                if (!implicit) {
                    cast_op = Trunc;
                }
            } else {
                return {.type = type, .value = load_rvalue(value).value};
            }
        } else if (!implicit && type_is_ptr) {
            cast_op = IntToPtr;
        }
    } else if (value_is_uint) {
        if (type_is_float) {
            cast_op = UIToFP;
        } else if (type_is_uint || type_is_sint) {
            if (to_size > from_size) {
                cast_op = ZExt;
            } else if (to_size < from_size) {
                if (!implicit) {
                    cast_op = Trunc;
                }
            } else {
                return {.type = type, .value = load_rvalue(value).value};
            }
        } else if (!implicit && type_is_ptr) {
            cast_op = IntToPtr;
        }
    } else if (value_is_ptr) {
        if (!implicit && (type_is_sint || type_is_uint)) {
            cast_op = PtrToInt;
        } else if (type_is_ptr) {
            if (!implicit) {
                return {
                    .type = type,
                    .value = value.value,
                    .ptr_depth = value.ptr_depth};
            }

            auto* value_ptr = static_cast<types::Pointer*>(base_value_type);
            auto* type_ptr = static_cast<types::Pointer*>(base_type);

            if ((value_ptr->is_mutable || !type_ptr->is_mutable) &&
                unwrap_type(value_ptr->type, !implicit) ==
                    unwrap_type(type_ptr->type, !implicit)) {
                return {
                    .type = type,
                    .value = value.value,
                    .ptr_depth = value.ptr_depth};
            }
        }
    }

    if (cast_op == CastOpsEnd) {
        return Value::poisoned();
    }

    return {
        .type = type,
        .value = m_builder.CreateCast(
            cast_op, load_rvalue(value).value, base_type->llvm_type)};
}

std::int8_t Codegen::cast_score(Type* base_type, const Value& value) {
    enum : std::int8_t { Invalid = -1, DiffKind, SimilarKind, SameKind, Exact };

    auto* base_value_type = unwrap_type(value.type);

    if (is<types::Never>(base_value_type)) {
        return Exact;
    }

    if (base_type == base_value_type) {
        return Exact;
    }

    if (is<types::Void, types::Null, types::Never>(base_type)) {
        return Invalid;
    }

    if (const auto* optional = dyn_cast<types::Optional>(base_type)) {
        auto* opt_contained_type = unwrap_type(optional->type);

        if (is<types::Null>(base_value_type)) {
            return Exact;
        }

        if (opt_contained_type == base_value_type) {
            return SimilarKind;
        }

        auto* value_optional = dyn_cast<types::Optional>(base_value_type);

        if (!value_optional) {
            return Invalid;
        }

        auto* value_ptr =
            dyn_cast<types::Pointer>(unwrap_type(value_optional->type));

        auto* type_ptr = dyn_cast<types::Pointer>(opt_contained_type);

        if (!value_ptr || !type_ptr) {
            return Invalid;
        }

        if (((!value_ptr->is_mutable && type_ptr->is_mutable) ||
             unwrap_type(value_ptr->type) != unwrap_type(type_ptr->type))) {
            return Invalid;
        }

        return SimilarKind;
    }

    if (const auto* result = dyn_cast<types::Result>(base_type)) {
        auto* success = unwrap_type(result->success);
        auto* error = unwrap_type(result->error);

        if (success == error ||
            (success != base_value_type && error != base_value_type)) {
            return Invalid;
        }

        return SimilarKind;
    }

    if (auto* slice = dyn_cast<types::Slice>(base_type)) {
        auto* slice_contained_type = unwrap_type(slice->type);

        if (auto* slice_value = dyn_cast<types::Slice>(base_value_type)) {
            if (slice_contained_type != unwrap_type(slice_value->type)) {
                return Invalid;
            }

            if (slice->is_mutable && !slice_value->is_mutable) {
                return Invalid;
            }

            return slice->is_mutable == slice_value->is_mutable ? Exact
                                                                : SameKind;
        }

        if (auto* array = dyn_cast<types::VarLenArray>(base_value_type)) {
            if (slice_contained_type != unwrap_type(array->type)) {
                return Invalid;
            }

            if (slice->is_mutable && !value.is_mutable) {
                return Invalid;
            }

            return SameKind;
        }

        auto* array = dyn_cast<types::Array>(base_value_type);

        if (!array) {
            return Invalid;
        }

        if (slice_contained_type != unwrap_type(array->type)) {
            return Invalid;
        }

        if (slice->is_mutable && !value.is_mutable) {
            return Invalid;
        }

        return SameKind;
    }

    if (auto* type_ptr = dyn_cast<types::Pointer>(base_type)) {
        auto* value_ptr = dyn_cast<types::Pointer>(base_value_type);

        if (!value_ptr) {
            return Invalid;
        }

        if (unwrap_type(value_ptr->type) != unwrap_type(type_ptr->type)) {
            return Invalid;
        }

        if (type_ptr->is_mutable && !value_ptr->is_mutable) {
            return Invalid;
        }

        return value_ptr->is_mutable == type_ptr->is_mutable ? Exact : SameKind;
    }

    bool value_is_float = base_value_type->is_float();
    bool value_is_sint = base_value_type->is_sint();
    bool value_is_uint = base_value_type->is_uint();

    bool type_is_float = base_type->is_float();
    bool type_is_sint = base_type->is_sint();
    bool type_is_uint = base_type->is_uint();

    if (primitive_cast_constant(base_type, value).ok()) {
        if ((value_is_sint && type_is_sint) ||
            (value_is_uint && type_is_uint)) {
            return Exact;
        }

        return SameKind;
    }

    if ((value_is_sint || value_is_uint) && type_is_float) {
        return DiffKind;
    }

    auto layout = m_module->getDataLayout();

    auto from_size = layout.getTypeAllocSize(base_value_type->llvm_type);
    auto to_size = layout.getTypeAllocSize(base_type->llvm_type);

    if (to_size < from_size) {
        return Invalid;
    }

    if (value_is_float && type_is_float) {
        return SameKind;
    }

    if (value_is_sint && type_is_sint) {
        return SameKind;
    }

    if (value_is_uint && type_is_uint) {
        return SameKind;
    }

    if (to_size > from_size && value_is_uint && type_is_sint) {
        return SimilarKind;
    }

    return Invalid;
}

Value Codegen::cast(Type* type, const Value& value, bool implicit) {
    auto* base_type = unwrap_type(type, !implicit);
    auto* base_value_type = unwrap_type(value.type, !implicit);

    if (is<types::Never>(base_value_type)) {
        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateUnreachable();
        }

        if (is<types::Void, types::Never>(base_type)) {
            return {.type = type, .value = nullptr};
        }

        return {.type = type, .value = llvm::UndefValue::get(type->llvm_type)};
    }

    if (base_type == base_value_type) {
        return {
            .type = type,
            .value = value.value,
            .ptr_depth = value.ptr_depth,
            .memcpy = value.memcpy};
    }

    if (is<types::Void, types::Null, types::Never>(base_type)) {
        return Value::poisoned();
    }

    if (const auto* optional = dyn_cast<types::Optional>(base_type)) {
        auto* opt_contained_type = unwrap_type(optional->type, !implicit);

        if (is<types::Null>(base_value_type)) {
            return {
                .type = type,
                .value = llvm::Constant::getNullValue(base_type->llvm_type)};
        }

        if (opt_contained_type != base_value_type) {
            auto* value_optional = dyn_cast<types::Optional>(base_value_type);

            if (!value_optional) {
                return Value::poisoned();
            }

            auto* value_ptr = dyn_cast<types::Pointer>(
                unwrap_type(value_optional->type, !implicit));

            auto* type_ptr = dyn_cast<types::Pointer>(opt_contained_type);

            if (!value_ptr || !type_ptr) {
                return Value::poisoned();
            }

            if (implicit && ((!value_ptr->is_mutable && type_ptr->is_mutable) ||
                             unwrap_type(value_ptr->type, !implicit) !=
                                 unwrap_type(type_ptr->type, !implicit))) {
                return Value::poisoned();
            }

            return {
                .type = type,
                .value = value.value,
                .ptr_depth = value.ptr_depth,
                .memcpy = value.memcpy};
        }

        if (is<types::Pointer>(opt_contained_type)) {
            return {
                .type = type,
                .value =
                    is<types::Null>(base_value_type)
                        ? llvm::Constant::getNullValue(base_type->llvm_type)
                        : value.value,
                .ptr_depth = value.ptr_depth,
                .memcpy = value.memcpy};
        }

        if (auto* val = get_constant(value)) {
            return {
                .type = type,
                .value = llvm::ConstantStruct::get(
                    static_cast<llvm::StructType*>(base_type->llvm_type),
                    {val, llvm::ConstantInt::get(
                              m_primitive_types["bool"]->llvm_type, true)})};
        }

        auto* variable = create_alloca(base_type);

        if (!variable) {
            return Value::poisoned();
        }

        auto* bool_ptr = m_builder.CreateStructGEP(
            base_type->llvm_type, variable, optional_member_bool);

        auto* value_ptr = m_builder.CreateStructGEP(
            base_type->llvm_type, variable, optional_member_value);

        create_store(value, value_ptr);

        m_builder.CreateStore(
            llvm::ConstantInt::get(m_primitive_types["bool"]->llvm_type, true),
            bool_ptr);

        return {
            .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
    }

    if (const auto* result = dyn_cast<types::Result>(base_type)) {
        auto* success = unwrap_type(result->success, !implicit);
        auto* error = unwrap_type(result->error, !implicit);

        if (success == error ||
            (success != base_value_type && error != base_value_type)) {
            return Value::poisoned();
        }

        auto* variable = create_alloca(base_type);

        if (!variable) {
            return Value::poisoned();
        }

        auto* value_ptr = m_builder.CreateStructGEP(
            base_type->llvm_type, variable, union_member_value);

        auto* tag_ptr = m_builder.CreateStructGEP(
            base_type->llvm_type, variable, union_member_tag);

        create_store(value, value_ptr);

        m_builder.CreateStore(
            llvm::ConstantInt::get(
                m_primitive_types["bool"]->llvm_type,
                error == base_value_type ? 1 : 0),
            tag_ptr);

        return {
            .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
    }

    if (const auto* slice = dyn_cast<types::Slice>(base_type)) {
        auto* slice_contained_type = unwrap_type(slice->type, !implicit);

        if (auto* slice_value = dyn_cast<types::Slice>(base_value_type)) {
            if (slice_contained_type !=
                    unwrap_type(slice_value->type, !implicit) ||
                (slice->is_mutable && !slice_value->is_mutable)) {
                return Value::poisoned();
            }

            return {
                .type = type,
                .value = value.value,
                .ptr_depth = value.ptr_depth,
                .memcpy = value.memcpy};
        }

        if (auto* array = dyn_cast<types::VarLenArray>(base_value_type)) {
            if (slice_contained_type != unwrap_type(array->type, !implicit)) {
                return Value::poisoned();
            }

            if (slice->is_mutable && !value.is_mutable) {
                return Value::poisoned();
            }

            auto* variable = create_alloca(base_type);

            if (!variable) {
                return Value::poisoned();
            }

            auto* ptr_member = m_builder.CreateStructGEP(
                base_type->llvm_type, variable, slice_member_ptr);

            auto* len_member = m_builder.CreateStructGEP(
                base_type->llvm_type, variable, slice_member_len);

            m_builder.CreateStore(load_lvalue(value).value, ptr_member);
            m_builder.CreateStore(array->size, len_member);

            return {
                .type = type,
                .value = variable,
                .ptr_depth = 1,
                .memcpy = true};
        }

        const auto* array_type = dyn_cast<types::Array>(base_value_type);

        if (!array_type) {
            return Value::poisoned();
        }

        if (slice_contained_type != unwrap_type(array_type->type, !implicit)) {
            return Value::poisoned();
        }

        if (slice->is_mutable && !value.is_mutable) {
            return Value::poisoned();
        }

        auto array_value = materialize(value);

        if (!array_value.ok()) {
            return Value::poisoned();
        }

        auto* variable = create_alloca(base_type);

        if (!variable) {
            return Value::poisoned();
        }

        auto* ptr_member = m_builder.CreateStructGEP(
            base_type->llvm_type, variable, slice_member_ptr);

        auto* len_member = m_builder.CreateStructGEP(
            base_type->llvm_type, variable, slice_member_len);

        auto* ptr_value = m_builder.CreateGEP(
            slice_contained_type->llvm_type, load_lvalue(array_value).value,
            llvm::ConstantInt::get(m_size, 0));

        m_builder.CreateStore(ptr_value, ptr_member);

        m_builder.CreateStore(
            llvm::ConstantInt::get(m_size, array_type->size), len_member);

        return {
            .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
    }

    if (auto* union_type = dyn_cast<types::Union>(base_type)) {
        if (!union_type->implicit) {
            return Value::poisoned();
        }

        std::size_t best_index = 0;
        std::int8_t best_score = -1;

        bool ambiguous = false;

        for (std::size_t i = 0; i < union_type->fields.size(); ++i) {
            auto* field_type = unwrap_type(union_type->fields[i]);
            auto score = cast_score(field_type, value);

            if (score > best_score) {
                best_index = i;
                best_score = score;
                ambiguous = false;
            } else if (score == best_score) {
                ambiguous = true;
            }
        }

        if (ambiguous || best_score < 0) {
            return Value::poisoned();
        }

        auto result = cast(union_type->fields[best_index], value);
        auto* variable = create_alloca(type);

        if (!variable) {
            return Value::poisoned();
        }

        auto* value_ptr = m_builder.CreateStructGEP(
            type->llvm_type, variable, union_member_value);

        create_store(result, value_ptr);

        if (union_type->tag_type) {
            auto* tag_ptr = m_builder.CreateStructGEP(
                type->llvm_type, variable, union_member_tag);

            m_builder.CreateStore(
                llvm::ConstantInt::get(
                    union_type->tag_type->llvm_type, best_index),
                tag_ptr);
        }

        return {
            .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
    }

    return primitive_cast(type, value, implicit);
}

Value Codegen::cast_or_error(
    std::size_t offset, Type* type, const Value& value, bool implicit) {
    auto result = cast(type, value, implicit);

    if (!result.ok()) {
        type_mismatch(offset, type, value.type);
    }

    return result;
}

Value Codegen::create_call(
    std::size_t offset, types::Function* type, llvm::Value* function,
    const std::vector<OffsetValue<Value>>& arguments) {
    auto params_size = type->param_types.size();
    auto args_size = arguments.size();
    auto default_args_size = type->default_args.size();

    auto min_args = params_size - default_args_size;

    if (type->has_params && min_args > 0) {
        --min_args;
    }

    const bool exact_args =
        !type->has_params && !type->variadic && min_args == params_size;

    auto argument_suffix = [](std::size_t count) {
        return count == 1 ? "" : "s";
    };

    if (args_size < min_args) {
        if (exact_args) {
            error(
                offset, "expected {} argument{}, got {}", params_size,
                argument_suffix(params_size), args_size);
        } else {
            error(
                offset, "expected at least {} argument{}, got {}", min_args,
                argument_suffix(min_args), args_size);
        }

        return Value::poisoned();
    }

    if (!type->has_params && !type->variadic && args_size > params_size) {
        if (exact_args) {
            error(
                offset, "expected {} argument{}, got {}", params_size,
                argument_suffix(params_size), args_size);
        } else {
            error(
                offset, "expected at most {} argument{}, got {}", params_size,
                argument_suffix(params_size), args_size);
        }

        return Value::poisoned();
    }

    std::vector<llvm::Value*> llvm_args;
    llvm::Value* sret_result = nullptr;

    if (type->sret) {
        sret_result = create_alloca(type->return_type);

        llvm_args.reserve(params_size + 1);
        llvm_args.push_back(sret_result);
    } else {
        llvm_args.reserve(params_size);
    }

    for (std::size_t i = 0; i < args_size; ++i) {
        auto value = arguments[i].value;

        if (!value.ok()) {
            return Value::poisoned();
        }

        if (type->variadic && i >= params_size) {
            llvm_args.push_back(get_variadic_arg(arguments[i].offset, value));
            continue;
        }

        if (type->has_params && i == params_size - 1) {
            auto* params_type = type->param_types[i];
            auto* element = static_cast<types::Slice*>(params_type)->type;

            if (args_size - i == 1) {
                auto val = cast(params_type, value, true);

                if (val.ok()) {
                    llvm_args.push_back(get_abi_arg(val));
                    continue;
                }
            }

            auto slice = create_params_slice(element, arguments, i);

            if (!slice.ok()) {
                return Value::poisoned();
            }

            llvm_args.push_back(get_abi_arg(slice));
            break;
        }

        auto val =
            cast_or_error(arguments[i].offset, type->param_types[i], value);

        if (!val.ok()) {
            return Value::poisoned();
        }

        llvm_args.push_back(get_abi_arg(val));
    }

    if (type->has_params) {
        if (args_size < params_size) {
            const auto missing = params_size - 1 - args_size;

            for (std::size_t i = 0; i < missing; ++i) {
                auto* arg = type->default_args[default_args_size - missing + i];

                llvm_args.push_back(
                    get_abi_const_arg(type->param_types[args_size + i], arg));
            }

            auto* element =
                static_cast<types::Slice*>(type->param_types[params_size - 1])
                    ->type;

            auto slice = create_empty_slice(element);
            llvm_args.push_back(get_abi_arg(slice));
        }
    } else if (args_size < params_size) {
        const auto missing = params_size - args_size;

        for (std::size_t i = 0; i < missing; ++i) {
            auto* arg = type->default_args[default_args_size - missing + i];

            llvm_args.push_back(
                get_abi_const_arg(type->param_types[args_size + i], arg));
        }
    }

    auto* call = m_builder.CreateCall(
        static_cast<llvm::FunctionType*>(type->llvm_type), function, llvm_args);

    if (!g_options.release) {
        if (is<types::Never>(type->return_type)) {
            create_panic("`never` function returned");
        }
    }

    if (sret_result) {
        return {
            .type = type->return_type,
            .value = sret_result,
            .ptr_depth = 1,
            .memcpy = type->sret};
    }

    if (is<types::Void, types::Never>(type->return_type)) {
        return {.type = type->return_type};
    }

    if (call->getType() == type->return_type->llvm_type) {
        return {.type = type->return_type, .value = call};
    }

    auto* variable = create_alloca(type->return_type->llvm_type);
    m_builder.CreateStore(call, variable);

    return {.type = type->return_type, .value = variable, .ptr_depth = 1};
}

Value Codegen::create_intrinsic_call(
    std::size_t offset, GenericFunction* function,
    const std::vector<Type*>& types,
    const std::vector<OffsetValue<Value>>& arguments) {
    if (function->params.size() != arguments.size()) {
        error(
            offset, "expected {} argument{}, got {}", function->params.size(),
            function->params.size() == 1 ? "" : "s", arguments.size());

        return Value::poisoned();
    }

    if (function->kind == GenericFunction::FnKind::Sizeof) {
        auto* usize = m_primitive_types["usize"].get();

        auto size =
            m_module->getDataLayout().getTypeAllocSize(types[0]->llvm_type);

        return {
            .type = usize,
            .value = llvm::ConstantInt::get(usize->llvm_type, size)};
    }

    std::vector<Type*> param_types;
    param_types.reserve(function->params.size());

    for (const auto& param : function->params) {
        param_types.push_back(
            inst_type_param(function->type_params, types, param.type));
    }

    std::vector<Value> args;
    args.reserve(arguments.size());

    for (std::size_t i = 0; i < arguments.size(); ++i) {
        auto val = cast_or_error(
            arguments[i].offset, param_types[i], arguments[i].value);

        if (!val.ok()) {
            return Value::poisoned();
        }

        args.push_back(val);
    }

    auto* slice_type = get_slice_type(
        types[0], function->kind == GenericFunction::FnKind::AsMutSlice);

    auto* variable = create_alloca(slice_type);

    auto* ptr_field =
        m_builder.CreateStructGEP(m_slice_type, variable, slice_member_ptr);

    auto* len_field =
        m_builder.CreateStructGEP(m_slice_type, variable, slice_member_len);

    create_store(args[0], ptr_field);
    create_store(args[1], len_field);

    return {
        .type = slice_type, .value = variable, .ptr_depth = 1, .memcpy = true};
}

Value Codegen::load_rvalue(const Value& value) {
    auto result = load_lvalue(value);

    if (result.ptr_depth == 1) {
        result.value =
            m_builder.CreateLoad(value.type->llvm_type, result.value);

        --result.ptr_depth;
        result.memcpy = false;
    }

    return result;
}

Value Codegen::load_lvalue(const Value& value) {
    auto result = value;

    while (result.ptr_depth > 1) {
        result.value = m_builder.CreateLoad(
            llvm::PointerType::getUnqual(m_context), result.value);

        --result.ptr_depth;
    }

    return result;
}

Value Codegen::materialize(const Value& value) {
    if (value.ptr_depth != 0 || !value.type->llvm_type ||
        !value.type->llvm_type->isAggregateType()) {
        return value;
    }

    if (auto* constant = get_constant(value)) {
        auto& global = m_constant_globals[constant];

        if (!global) {
            global = new llvm::GlobalVariable{
                *m_module, value.type->llvm_type, true,
                llvm::GlobalValue::PrivateLinkage, constant};

            global->setAlignment(
                m_module->getDataLayout().getPreferredAlign(global));

            global->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
        }

        return {
            .type = value.type,
            .value = global,
            .ptr_depth = 1,
            .is_mutable = value.is_mutable,
            .memcpy = true};
    }

    auto* variable = create_alloca(value.type);

    if (!variable) {
        return Value::poisoned();
    }

    create_store(value, variable);

    return {
        .type = value.type,
        .value = variable,
        .ptr_depth = 1,
        .is_mutable = value.is_mutable,
        .memcpy = true};
}

llvm::Value* Codegen::create_alloca(llvm::Type* type, llvm::Value* size) {
    auto* insert_point = m_builder.GetInsertBlock();

    if (!insert_point) {
        return nullptr;
    }

    m_builder.SetInsertPointPastAllocas(insert_point->getParent());
    auto* result = m_builder.CreateAlloca(type, size);

    m_builder.SetInsertPoint(insert_point);
    return result;
}

llvm::Value* Codegen::create_alloca(Type* type) {
    if (auto* array = dyn_cast<types::VarLenArray>(type)) {
        return m_builder.CreateAlloca(array->type->llvm_type, array->size);
    }

    return create_alloca(type->llvm_type);
}

void Codegen::create_store(const Value& src, llvm::Value* dest) {
    if (src.memcpy) {
        const auto& layout = m_module->getDataLayout();

        m_builder.CreateMemCpy(
            dest, std::nullopt, src.value,
            layout.getPrefTypeAlign(src.type->llvm_type),
            layout.getTypeAllocSize(src.type->llvm_type));

        return;
    }

    m_builder.CreateStore(load_rvalue(src).value, dest);
}

void Codegen::zero_init(llvm::Value* value, Type* type) {
    if (auto* array = dyn_cast<types::VarLenArray>(type)) {
        const auto& layout = m_module->getDataLayout();

        auto* bytes = m_builder.CreateMul(
            array->size,
            llvm::ConstantInt::get(
                m_size, layout.getTypeAllocSize(array->type->llvm_type)));

        m_builder.CreateMemSet(
            value, llvm::ConstantInt::get(llvm::Type::getInt8Ty(m_context), 0),
            bytes, layout.getPrefTypeAlign(array->type->llvm_type));

        return;
    }

    m_builder.CreateStore(llvm::Constant::getNullValue(type->llvm_type), value);
}

void Codegen::create_out_of_bounds_check(
    llvm::Value* index, llvm::Value* len, bool inclusive) {
    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* out_of_bounds = llvm::BasicBlock::Create(m_context, "", function);

    auto* end = llvm::BasicBlock::Create(m_context, "", function);

    m_builder.CreateCondBr(
        inclusive ? m_builder.CreateICmpULE(index, len)
                  : m_builder.CreateICmpULT(index, len),
        end, out_of_bounds);

    m_builder.SetInsertPoint(out_of_bounds);

    create_panic("out of bounds access");

    m_builder.SetInsertPoint(end);
}

void Codegen::create_panic(std::string_view message) {
    auto* arg = llvm::ConstantStruct::get(
        m_slice_type,
        {m_builder.CreateGlobalString(message, "", 0, m_module.get(), false),
         llvm::ConstantInt::get(m_size, message.size())});

    m_builder.CreateCall(
        static_cast<llvm::Function*>(
            m_core_module.names["panic"].element.value),
        {arg});

    if (!m_builder.GetInsertBlock()->getTerminator()) {
        m_builder.CreateUnreachable();
    }
}

llvm::Value* Codegen::create_alloca_or_error(
    std::size_t offset, llvm::Type* type, llvm::Value* size) {
    if (auto* result = create_alloca(type, size)) {
        return result;
    }

    error(offset, "could not allocate outside of function");
    return nullptr;
}

llvm::Value* Codegen::create_alloca_or_error(std::size_t offset, Type* type) {
    if (auto* result = create_alloca(type)) {
        return result;
    }

    error(offset, "could not allocate outside of function");
    return nullptr;
}

llvm::Value* Codegen::get_optional_bool(const Value& value) {
    auto* optional = static_cast<types::Optional*>(unwrap_aliases(value.type));

    if (is<types::Pointer>(optional->type)) {
        auto* null = llvm::Constant::getNullValue(optional->type->llvm_type);
        return m_builder.CreateICmpNE(load_rvalue(value).value, null);
    }

    auto* tag = load_struct_member(
        m_primitive_types["bool"]->llvm_type, value, optional_member_bool);

    return to_condition(tag);
}

llvm::Value* Codegen::to_condition(llvm::Value* value) {
    if (value->getType()->isIntegerTy(1)) {
        return value;
    }

    return m_builder.CreateICmpNE(
        value, llvm::ConstantInt::get(value->getType(), 0));
}

llvm::Value* Codegen::from_condition(llvm::Value* value) {
    auto* bool_type = m_primitive_types["bool"].get();

    if (value->getType() == bool_type->llvm_type) {
        return value;
    }

    return m_builder.CreateZExt(value, bool_type->llvm_type);
}

llvm::Value* Codegen::get_optional_value(const Value& value) {
    auto* optional = static_cast<types::Optional*>(unwrap_aliases(value.type));

    if (is<types::Pointer>(optional->type)) {
        return load_rvalue(value).value;
    }

    return load_struct_member(
        optional->type->llvm_type, value, optional_member_value);
}

Value Codegen::get_struct_member(
    Type* member_type, const Value& value, std::uint32_t index) {
    if (value.ptr_depth == 0) {
        return {
            .type = member_type,
            .value = m_builder.CreateExtractValue(value.value, index)};
    }

    auto val = load_lvalue(value);

    return {
        .type = member_type,
        .value =
            m_builder.CreateStructGEP(val.type->llvm_type, val.value, index),
        .ptr_depth = 1,
        .is_mutable = value.is_mutable};
}

llvm::Value* Codegen::load_struct_member(
    llvm::Type* member_type, const Value& value, std::uint32_t index) {
    if (value.ptr_depth == 0) {
        return m_builder.CreateExtractValue(value.value, index);
    }

    auto val = load_lvalue(value);

    return m_builder.CreateLoad(
        member_type,
        m_builder.CreateStructGEP(val.type->llvm_type, val.value, index));
}

GenericStruct* Codegen::get_generic_struct(
    std::size_t offset, std::string_view name, Scope& parent) {
    auto type = parent.generic_structs.find(name);

    if (type == parent.generic_structs.end()) {
        return nullptr;
    }

    if (!is_accessible(type->second, m_current_unit)) {
        error(offset, "{} is private", log::quoted(name));
    }

    return type->second.element;
}

GenericUnion* Codegen::get_generic_union(
    std::size_t offset, std::string_view name, Scope& parent) {
    auto type = parent.generic_unions.find(name);

    if (type == parent.generic_unions.end()) {
        return nullptr;
    }

    if (!is_accessible(type->second, m_current_unit)) {
        error(offset, "{} is private", log::quoted(name));
    }

    return type->second.element;
}

GenericFunction* Codegen::get_generic_fn(
    std::size_t offset, std::string_view name, Scope& parent) {
    auto func = parent.generic_fns.find(name);

    if (func == parent.generic_fns.end()) {
        return nullptr;
    }

    if (!is_accessible(func->second, m_current_unit)) {
        error(offset, "{} is private", log::quoted(name));
    }

    return func->second.element;
}

Type* Codegen::get_type(
    std::size_t offset, std::string_view name, Scope& parent) {
    auto primitive = m_primitive_types.find(name);

    if (primitive != m_primitive_types.end()) {
        return primitive->second.get();
    }

    auto user = parent.types.find(name);

    if (user == parent.types.end()) {
        if (auto hint =
                did_you_mean_hint(name, parent.types, m_primitive_types)) {
            error_hint(offset, *hint, "undeclared type: {}", log::quoted(name));
        } else {
            error(offset, "undeclared type: {}", log::quoted(name));
        }

        return nullptr;
    }

    if (is_accessible(user->second, m_current_unit)) {
        return user->second.element;
    }

    error(offset, "{} is private", log::quoted(name));
    return nullptr;
}

Value*
Codegen::get_name(std::size_t offset, std::string_view name, Scope& parent) {
    auto iterator = parent.names.find(name);

    if (iterator == parent.names.end()) {
        if (auto hint = did_you_mean_hint(name, parent.names)) {
            error_hint(
                offset, *hint, "undeclared identifier: {}", log::quoted(name));
        } else {
            error(offset, "undeclared identifier: {}", log::quoted(name));
        }

        return nullptr;
    }

    if (is_accessible(iterator->second, m_current_unit)) {
        return &iterator->second.element;
    }

    error(offset, "{} is private", log::quoted(name));
    return nullptr;
}

Scope*
Codegen::get_scope(std::size_t offset, std::string_view name, Scope& parent) {
    auto iterator = parent.scopes.find(name);

    if (iterator == parent.scopes.end()) {
        if (auto hint = did_you_mean_hint(name, parent.scopes)) {
            error_hint(offset, *hint, "could not find {}", log::quoted(name));
        } else {
            error(offset, "could not find {}", log::quoted(name));
        }

        return nullptr;
    }

    return &iterator->second;
}

Scope*
Codegen::resolve_scope(const std::vector<OffsetValue<std::string>>& value) {
    auto* scope = m_current_scope;

    for (std::size_t i = 0; i < value.size() - 1; ++i) {
        scope = get_scope(value[i].offset, value[i].value, *scope);

        if (!scope) {
            return nullptr;
        }
    }

    return scope;
}

void Codegen::add_fn_attrs(
    llvm::Function* function, types::Function* type, bool alwaysinline) {
    if (alwaysinline) {
        function->addFnAttr(llvm::Attribute::AlwaysInline);
    }

    if (is<types::Never>(type->return_type)) {
        function->addFnAttr(llvm::Attribute::NoReturn);
    }

    if (type->sret) {
        function->addParamAttr(
            0, llvm::Attribute::getWithStructRetType(
                   m_context, type->return_type->llvm_type));
    }

    for (std::size_t i = 0; i < type->param_types.size(); ++i) {
        auto* pointer =
            dyn_cast<types::Pointer>(unwrap_type(type->param_types[i], true));

        if (pointer && !pointer->is_mutable) {
            function->addParamAttr(
                static_cast<std::uint32_t>(type->sret ? i + 1 : i),
                llvm::Attribute::ReadOnly);
        }
    }
}

void Codegen::copy_import(const ast::NamedImport& imp, Scope& scope) {
    const auto& name = imp.name.value;
    const auto& alias = imp.alias ? imp.alias->value : name;

    bool found = false;

    if (auto type_it = m_current_scope->types.find(name);
        type_it != m_current_scope->types.end()) {
        scope.types[alias] = type_it->second;
        found = true;
    }

    if (auto name_it = m_current_scope->names.find(name);
        name_it != m_current_scope->names.end()) {
        scope.names[alias] = name_it->second;
        found = true;
    }

    if (auto fn_it = m_current_scope->generic_fns.find(name);
        fn_it != m_current_scope->generic_fns.end()) {
        scope.generic_fns[alias] = fn_it->second;
        found = true;
    }

    if (auto struct_it = m_current_scope->generic_structs.find(name);
        struct_it != m_current_scope->generic_structs.end()) {
        scope.generic_structs[alias] = struct_it->second;
        found = true;
    }

    if (auto union_it = m_current_scope->generic_unions.find(name);
        union_it != m_current_scope->generic_unions.end()) {
        scope.generic_unions[alias] = union_it->second;
        found = true;
    }

    if (auto scope_it = m_current_scope->scopes.find(name);
        scope_it != m_current_scope->scopes.end()) {
        scope.scopes[alias] = scope_it->second;
        found = true;
    }

    if (!found) {
        error(imp.name.offset, "no such name: {}", log::quoted(name));
    }
}

llvm::Value* Codegen::get_variadic_arg(std::size_t offset, const Value& value) {
    auto* base_type = unwrap_type(value.type, true);

    if (auto* optional = dyn_cast<types::Optional>(base_type)) {
        if (is<types::Pointer>(unwrap_type(optional->type, true))) {
            return load_rvalue(value).value;
        }
    }

    if (is<types::Pointer, types::F64>(base_type)) {
        return load_rvalue(value).value;
    }

    if (is<types::Bool>(base_type)) {
        return primitive_cast(m_primitive_types["i32"].get(), value, false)
            .value;
    }

    if (is<types::F32>(base_type)) {
        return primitive_cast(m_primitive_types["f64"].get(), value).value;
    }

    if (!base_type->is_sint() && !base_type->is_uint()) {
        warning(
            offset,
            "passing argument of type {} to a variadic function is undefined "
            "behavior",
            log::quoted(value.type->to_string()));

        return load_rvalue(value).value;
    }

    auto bitwidth = base_type->llvm_type->getIntegerBitWidth();

    if (bitwidth >= 32) {
        return load_rvalue(value).value;
    }

    auto val = primitive_cast(m_primitive_types["i32"].get(), value);

    if (!val.ok()) {
        val = primitive_cast(m_primitive_types["u32"].get(), value);
    }

    return val.value;
}

llvm::Value* Codegen::get_abi_arg(const Value& value) {
    auto by_ref = [&] {
        auto val = load_lvalue(value);

        if (val.ptr_depth == 1) {
            return val.value;
        }

        auto* variable = create_alloca(val.type->llvm_type);
        create_store(val, variable);

        return variable;
    };

    auto layout = m_module->getDataLayout();
    llvm::Type* lowered = nullptr;

    switch (get_abi(m_triple)) {
    case Abi::Unknown:
        return load_rvalue(value).value;
    case Abi::SysV: {
        auto classification = sysv::classify(value.type->llvm_type, layout);

        if (classification.first == sysv::RegClass::Memory) {
            return by_ref();
        }

        lowered = sysv::lower(value.type, classification, layout, m_context);
        break;
    }
    case Abi::Win64:
        if (win64::pass_by_ref(value.type->llvm_type, layout)) {
            return by_ref();
        }

        lowered = win64::lower(value.type, layout, m_context);
        break;
    }

    if (value.type->llvm_type == lowered) {
        return load_rvalue(value).value;
    }

    auto* variable = create_alloca(lowered);
    create_store(value, variable);

    return m_builder.CreateLoad(lowered, variable);
}

llvm::Value* Codegen::get_abi_const_arg(Type* type, llvm::Constant* constant) {
    auto by_ref = [&] {
        auto* variable = create_alloca(type->llvm_type);
        m_builder.CreateStore(constant, variable);
        return variable;
    };

    auto layout = m_module->getDataLayout();
    llvm::Type* lowered = nullptr;

    switch (get_abi(m_triple)) {
    case Abi::Unknown:
        return constant;
    case Abi::SysV: {
        auto classification = sysv::classify(type->llvm_type, layout);

        if (classification.first == sysv::RegClass::Memory) {
            return by_ref();
        }

        lowered = sysv::lower(type, classification, layout, m_context);
        break;
    }
    case Abi::Win64:
        if (win64::pass_by_ref(type->llvm_type, layout)) {
            return by_ref();
        }

        lowered = win64::lower(type, layout, m_context);
        break;
    }

    if (constant->getType() == lowered) {
        return constant;
    }

    auto* variable = create_alloca(lowered);
    m_builder.CreateStore(constant, variable);

    return m_builder.CreateLoad(lowered, variable);
}

Value Codegen::create_params_slice(
    Type* element, const std::vector<OffsetValue<Value>>& args,
    std::size_t start) {
    auto* len_val = llvm::ConstantInt::get(m_size, args.size() - start);
    auto* params = create_alloca(element->llvm_type, len_val);

    for (std::size_t j = 0; j < args.size() - start; ++j) {
        const auto& arg = args[start + j];

        if (!arg.value.ok()) {
            return Value::poisoned();
        }

        auto casted = cast_or_error(args[start + j].offset, element, arg.value);

        if (!casted.ok()) {
            return Value::poisoned();
        }

        auto* ptr = m_builder.CreateGEP(
            element->llvm_type, params, llvm::ConstantInt::get(m_size, j));

        create_store(casted, ptr);
    }

    auto* slice_type = get_slice_type(element, false);

    auto* variable = create_alloca(slice_type->llvm_type);

    auto* ptr = m_builder.CreateStructGEP(
        slice_type->llvm_type, variable, slice_member_ptr);

    auto* len = m_builder.CreateStructGEP(
        slice_type->llvm_type, variable, slice_member_len);

    m_builder.CreateStore(params, ptr);
    m_builder.CreateStore(len_val, len);

    return {.type = slice_type, .value = variable, .ptr_depth = 1};
}

Value Codegen::create_empty_slice(Type* element) {
    auto* slice_type = get_slice_type(element, false);
    auto* variable = create_alloca(slice_type->llvm_type);

    auto* ptr = m_builder.CreateStructGEP(
        slice_type->llvm_type, variable, slice_member_ptr);

    auto* len = m_builder.CreateStructGEP(
        slice_type->llvm_type, variable, slice_member_len);

    m_builder.CreateStore(
        llvm::Constant::getNullValue(llvm::PointerType::getUnqual(m_context)),
        ptr);

    m_builder.CreateStore(llvm::ConstantInt::get(m_size, 0), len);

    return {.type = slice_type, .value = variable, .ptr_depth = 1};
}

llvm::Value* Codegen::alloca_arg(std::size_t index, Type* type) {
    auto layout = m_module->getDataLayout();
    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* value = function->getArg(static_cast<std::uint32_t>(index));
    auto* variable = create_alloca(type);

    bool by_ref = false;

    switch (get_abi(m_triple)) {
    case Abi::Win64:
        by_ref = win64::pass_by_ref(type->llvm_type, layout);
        break;
    case Abi::SysV:
        by_ref = sysv::classify(type->llvm_type, layout).first ==
                 sysv::RegClass::Memory;
        break;
    default:
        break;
    }

    if (by_ref) {
        m_builder.CreateMemCpy(
            variable, std::nullopt, value,
            layout.getPrefTypeAlign(type->llvm_type),
            layout.getTypeAllocSize(type->llvm_type));
    } else {
        m_builder.CreateStore(value, variable);
    }

    return variable;
}

void Codegen::type_mismatch(
    std::size_t offset, const Type* expected, const Type* got) {
    error(
        offset, "expected {} but got {}", log::quoted(expected->to_string()),
        log::quoted(got->to_string()));
}

void Codegen::report_invalid_attrs(
    const std::vector<ast::Attribute>& attrs,
    std::initializer_list<std::string_view> allowed) {
    for (const auto& attribute : attrs) {
        const auto& [name, offset] = attribute.name;

        if (!attr_to_os_types(name).empty() || attr_to_arch_type(name) ||
            attr_to_env_type(name)) {
            continue;
        }

        bool valid = false;

        for (const auto& attr : allowed) {
            if (name == attr) {
                valid = true;
                break;
            }
        }

        if (!valid) {
            error(offset, "unexpected attribute {}", log::quoted(name));
        }
    }
}

bool Codegen::matches_target(const std::vector<ast::Attribute>& attrs) {
    std::optional<bool> os_matches = std::nullopt;
    std::optional<bool> arch_matches = std::nullopt;
    std::optional<bool> env_matches = std::nullopt;

    for (const auto& attr : attrs) {
        if (auto os_types = attr_to_os_types(attr.name.value);
            !os_types.empty()) {
            if (!os_matches.has_value()) {
                os_matches = false;
            }

            for (auto type : os_types) {
                if (type == m_triple.getOS()) {
                    os_matches = true;
                    break;
                }
            }

            continue;
        }

        if (auto env_type = attr_to_env_type(attr.name.value)) {
            if (!env_matches.has_value()) {
                env_matches = false;
            }

            if (env_type == m_triple.getEnvironment()) {
                env_matches = true;
            }

            continue;
        }

        if (auto arch_type = attr_to_arch_type(attr.name.value)) {
            if (!arch_matches.has_value()) {
                arch_matches = false;
            }

            if (arch_type == m_triple.getArch()) {
                arch_matches = true;
            }
        }
    }

    if (os_matches.has_value()) {
        if (!*os_matches) {
            return false;
        }
    }

    if (env_matches.has_value()) {
        if (!*env_matches) {
            return false;
        }
    }

    if (arch_matches.has_value()) {
        if (!*arch_matches) {
            return false;
        }
    }

    return true;
}

std::optional<OffsetValue<std::optional<std::string>>> Codegen::get_attr(
    const std::vector<ast::Attribute>& attrs, std::string_view attr) {
    for (const auto& attribute : attrs) {
        if (attribute.name.value == attr) {
            if (attribute.value) {
                return OffsetValue{
                    .value = std::optional{attribute.value},
                    .offset = attribute.name.offset};
            }

            return OffsetValue<std::optional<std::string>>{
                .value = std::nullopt, .offset = attribute.name.offset};
        }
    }

    return std::nullopt;
}

Codegen::GenericMethod
Codegen::get_generic_method(Type* type, std::string_view name) {
    if (auto* ptr = dyn_cast<types::Pointer>(type)) {
        type = ptr->type;
    }

    if (auto* struct_type = dyn_cast<types::Struct>(type)) {
        if (struct_type->origin) {
            auto method = struct_type->origin->associated_fns.find(name);

            if (method != struct_type->origin->associated_fns.end()) {
                return {
                    .function = &method->second,
                    .parent_args = struct_type->origin_args};
            }
        }
    } else if (auto* union_type = dyn_cast<types::Union>(type)) {
        if (union_type->origin) {
            auto method = union_type->origin->associated_fns.find(name);

            if (method != union_type->origin->associated_fns.end()) {
                return {
                    .function = &method->second,
                    .parent_args = union_type->origin_args};
            }
        }
    } else if (auto* t_struct = dyn_cast<types::GenericStructInst>(type)) {
        auto method = t_struct->type->associated_fns.find(name);

        if (method != t_struct->type->associated_fns.end()) {
            return {.function = &method->second, .parent_args = t_struct->args};
        }
    } else if (auto* t_union = dyn_cast<types::GenericUnionInst>(type)) {
        auto method = t_union->type->associated_fns.find(name);

        if (method != t_union->type->associated_fns.end()) {
            return {.function = &method->second, .parent_args = t_union->args};
        }
    }

    auto method = type->generic_methods.find(name);

    if (method != type->generic_methods.end()) {
        return {.function = &method->second, .parent_args = {}};
    }

    return {.function = nullptr, .parent_args = {}};
}

llvm::Constant* Codegen::get_constant(const Value& value) {
    if (value.ptr_depth != 0) {
        return nullptr;
    }

    return llvm::dyn_cast_or_null<llvm::Constant>(value.value);
}

} // namespace cent::backend
