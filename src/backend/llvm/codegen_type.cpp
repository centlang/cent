#include <cstddef>

#include <llvm/IR/Constants.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Instructions.h>

#include "ast/type/array_type.h"
#include "ast/type/fn_pointer.h"
#include "ast/type/named_type.h"
#include "ast/type/optional.h"
#include "ast/type/pointer.h"
#include "ast/type/result.h"
#include "ast/type/slice_type.h"
#include "ast/type/tuple_type.h"

#include "backend/llvm/types/alias.h"
#include "backend/llvm/types/generic.h"

#include "backend/llvm/abi.h"
#include "backend/llvm/codegen.h"

namespace cent::backend {

Type* Codegen::generate(const ast::NamedType& type) {
    auto* scope = resolve_scope(type.value);

    if (!scope) {
        return nullptr;
    }

    auto [name, offset] = type.value.back();

    if (!type.type_params.empty()) {
        std::vector<Type*> args;
        args.reserve(type.type_params.size());

        bool has_generic_arg = false;

        for (const auto& arg : type.type_params) {
            auto* type = arg->codegen(*this);

            if (!type) {
                return nullptr;
            }

            type = unwrap_type(type);

            if (!type->llvm_type) {
                has_generic_arg = true;
            }

            args.push_back(type);
        }

        if (auto* gen = get_generic_struct(offset, name, *scope)) {
            if (gen->type_params.size() != type.type_params.size()) {
                error(offset, "incorrect number of type arguments");
                return nullptr;
            }

            if (has_generic_arg) {
                m_named_types.push_back(
                    std::make_unique<types::GenericStructInst>(
                        gen, std::move(args)));

                return m_named_types.back().get();
            }

            return inst_generic_struct(gen, args);
        }

        if (auto* gen = get_generic_union(offset, name, *scope)) {
            if (gen->type_params.size() != type.type_params.size()) {
                error(offset, "incorrect number of type arguments");
                return nullptr;
            }

            if (has_generic_arg) {
                m_named_types.push_back(
                    std::make_unique<types::GenericUnionInst>(
                        gen, std::move(args)));

                return m_named_types.back().get();
            }

            return inst_generic_union(gen, args);
        }

        if (auto hint = did_you_mean_hint(
                name, scope->generic_unions, scope->generic_structs)) {
            error_hint(
                offset, *hint, "undeclared generic type: {}",
                log::quoted(name));
        } else {
            error(offset, "undeclared generic type: {}", log::quoted(name));
        }

        return nullptr;
    }

    return get_type(offset, name, *scope);
}

Type* Codegen::generate(const ast::Pointer& type) {
    auto* points_to = type.type->codegen(*this);

    if (!points_to) {
        return nullptr;
    }

    return get_ptr_type(points_to, type.is_mutable);
}

Type* Codegen::generate(const ast::Optional& type) {
    auto* contained = type.type->codegen(*this);

    if (!contained) {
        return nullptr;
    }

    return get_optional_type(contained);
}

Type* Codegen::generate(const ast::Result& type) {
    auto* success = type.success->codegen(*this);

    if (!success) {
        return nullptr;
    }

    auto* error = type.error->codegen(*this);

    if (!error) {
        return nullptr;
    }

    return get_result_type(success, error);
}

Type* Codegen::generate(const ast::ArrayType& type) {
    auto* contained = type.type->codegen(*this);

    if (!contained) {
        return nullptr;
    }

    if (!type.size) {
        error(type.offset, "cannot infer array size");
        return nullptr;
    }

    auto size = type.size->codegen(*this);

    if (!size.ok()) {
        return nullptr;
    }

    auto value = cast_or_error(
        type.size->offset, m_primitive_types["usize"].get(), size);

    if (!value.ok()) {
        return nullptr;
    }

    if (auto* constant = llvm::dyn_cast<llvm::ConstantInt>(value.value)) {
        return get_array_type(contained, constant->getZExtValue());
    }

    return get_var_len_array_type(contained, load_rvalue(value).value);
}

Type* Codegen::generate(const ast::ArrayType& type, std::size_t size) {
    auto* contained = type.type->codegen(*this);

    if (!contained) {
        return nullptr;
    }

    return get_array_type(contained, size);
}

Type* Codegen::generate(const ast::SliceType& type) {
    auto* contained = type.type->codegen(*this);

    if (!contained) {
        return nullptr;
    }

    return get_slice_type(contained, type.is_mutable);
}

Type* Codegen::generate(const ast::TupleType& type) {
    std::vector<Type*> types;
    types.reserve(type.types.size());

    for (const auto& element_type : type.types) {
        auto* el_type = element_type->codegen(*this);

        if (!el_type) {
            return nullptr;
        }

        types.push_back(el_type);
    }

    return get_tuple_type(types);
}

Type* Codegen::generate(const ast::FnPointer& type) {
    auto* fn_type = generate_fn_type(type.proto);

    if (!fn_type) {
        return nullptr;
    }

    return get_ptr_type(fn_type, false);
}

types::Function* Codegen::generate_fn_type(const ast::FnProto& proto) {
    Type* return_type = m_void_type.get();

    if (proto.return_type) {
        return_type = proto.return_type->codegen(*this);

        if (!return_type) {
            return nullptr;
        }
    }

    std::vector<Type*> param_types;
    std::vector<llvm::Constant*> default_args;

    param_types.reserve(proto.params.size());

    for (std::size_t i = 0; i < proto.params.size(); ++i) {
        const auto& parameter = proto.params[i];
        auto* type = parameter.type->codegen(*this);

        if (!type) {
            return nullptr;
        }

        if (proto.has_params && i == proto.params.size() - 1) {
            if (!is<types::Slice>(type)) {
                error(
                    parameter.name.offset,
                    "params parameter must be of slice type");

                return nullptr;
            }
        }

        param_types.push_back(type);

        if (!parameter.value) {
            continue;
        }

        auto value = parameter.value->codegen(*this);

        if (!value.ok()) {
            return nullptr;
        }

        auto val = cast_or_error(parameter.value->offset, type, value);

        if (!val.ok()) {
            return nullptr;
        }

        auto* constant = get_constant(val);

        if (!constant) {
            error(parameter.value->offset, "not a constant");
            return nullptr;
        }

        default_args.push_back(constant);
    }

    return get_fn_type(
        return_type, std::move(param_types), std::move(default_args),
        proto.variadic, proto.has_params);
}

types::Function* Codegen::get_fn_type(
    Type* return_type, std::vector<Type*> param_types,
    std::vector<llvm::Constant*> default_args, bool variadic, bool has_params) {
    auto& result = m_fn_types[std::make_tuple(
        return_type, param_types, default_args, variadic, has_params)];

    if (result) {
        return result.get();
    }

    bool sret = false;
    std::vector<llvm::Type*> llvm_param_types;

    const auto& layout = m_module->getDataLayout();
    Abi abi = get_abi(m_triple);

    switch (abi) {
    case Abi::SysV:
        sret = sysv::should_sret(return_type->llvm_type, layout);
        break;
    case Abi::Win64:
        sret = win64::pass_by_ref(return_type->llvm_type, layout);
        break;
    case Abi::Unknown:
        break;
    }

    llvm_param_types.reserve(
        sret ? param_types.size() + 1 : param_types.size());

    if (sret) {
        llvm_param_types.push_back(llvm::PointerType::getUnqual(m_context));
    }

    for (const auto& parameter : param_types) {
        switch (abi) {
        case Abi::SysV:
            llvm_param_types.push_back(
                sysv::lower(
                    parameter, sysv::classify(parameter->llvm_type, layout),
                    layout, m_context));

            break;
        case Abi::Win64:
            llvm_param_types.push_back(
                win64::lower(parameter, layout, m_context));

            break;
        case Abi::Unknown:
            llvm_param_types.push_back(parameter->llvm_type);
            break;
        }
    }

    auto* llvm_return = m_void_type->llvm_type;

    if (!sret && !is<types::Void, types::Never>(return_type)) {
        switch (abi) {
        case Abi::SysV:
            llvm_return = sysv::lower(
                return_type, sysv::classify(return_type->llvm_type, layout),
                layout, m_context);

            break;
        case Abi::Win64:
            llvm_return = win64::lower(return_type, layout, m_context);
            break;
        case Abi::Unknown:
            break;
        }
    }

    auto* llvm_type =
        llvm::FunctionType::get(llvm_return, llvm_param_types, variadic);

    result = std::make_unique<types::Function>(
        llvm_type, return_type, std::move(param_types), std::move(default_args),
        variadic, sret, has_params);

    return result.get();
}

types::Pointer* Codegen::get_ptr_type(Type* type, bool is_mutable) {
    auto& result = m_ptr_types[std::make_pair(type, is_mutable)];

    if (!result) {
        result = std::make_unique<types::Pointer>(
            type->llvm_type ? llvm::PointerType::getUnqual(m_context) : nullptr,
            type, is_mutable);
    }

    return result.get();
}

types::Slice* Codegen::get_slice_type(Type* type, bool is_mutable) {
    auto& result = m_slice_types[std::make_pair(type, is_mutable)];

    if (!result) {
        result = std::make_unique<types::Slice>(
            type->llvm_type ? m_slice_type : nullptr, type, is_mutable);
    }

    return result.get();
}

types::Array* Codegen::get_array_type(Type* type, std::size_t size) {
    auto& result = m_array_types[std::make_pair(type, size)];

    if (!result) {
        result = std::make_unique<types::Array>(
            type->llvm_type ? llvm::ArrayType::get(type->llvm_type, size)
                            : nullptr,
            type, size);
    }

    return result.get();
}

types::Tuple* Codegen::get_tuple_type(const std::vector<Type*>& types) {
    auto& result = m_tuple_types[types];

    if (!result) {
        std::vector<llvm::Type*> llvm_types;
        llvm_types.reserve(types.size());

        bool has_nullptr = false;

        for (auto* element_type : types) {
            if (!element_type->llvm_type) {
                has_nullptr = true;
                break;
            }

            llvm_types.push_back(element_type->llvm_type);
        }

        result = std::make_unique<types::Tuple>(
            has_nullptr ? nullptr : llvm::StructType::create(llvm_types),
            types);
    }

    return result.get();
}

types::Optional* Codegen::get_optional_type(Type* type) {
    auto& result = m_optional_types[type];

    if (!result) {
        if (is<types::Pointer>(type)) {
            result = std::make_unique<types::Optional>(type->llvm_type, type);
        } else {
            result = std::make_unique<types::Optional>(
                type->llvm_type ? llvm::StructType::create(
                                      {type->llvm_type,
                                       m_primitive_types["bool"]->llvm_type})
                                : nullptr,
                type);
        }
    }

    return result.get();
}

types::Result* Codegen::get_result_type(Type* success, Type* error) {
    auto& result = m_result_types[std::make_pair(success, error)];

    if (!result) {
        if (!success->llvm_type || !error->llvm_type) {
            result = std::make_unique<types::Result>(nullptr, success, error);
            return result.get();
        }

        auto layout = m_module->getDataLayout();

        auto* max_type = layout.getTypeAllocSize(success->llvm_type) >=
                                 layout.getTypeAllocSize(error->llvm_type)
                             ? success->llvm_type
                             : error->llvm_type;

        result = std::make_unique<types::Result>(
            llvm::StructType::create(
                {max_type, m_primitive_types["bool"]->llvm_type}),
            success, error);
    }

    return result.get();
}

types::Range* Codegen::get_range_type(Type* type, bool inclusive) {
    auto& result = m_range_types[std::make_pair(type, inclusive)];

    if (!result) {
        result = std::make_unique<types::Range>(
            type->llvm_type
                ? llvm::StructType::create({type->llvm_type, type->llvm_type})
                : nullptr,
            inclusive, type);
    }

    return result.get();
}

types::VarLenArray*
Codegen::get_var_len_array_type(Type* type, llvm::Value* size) {
    auto& result = m_var_len_array_types[std::make_pair(type, size)];

    if (!result) {
        result = std::make_unique<types::VarLenArray>(
            type->llvm_type ? llvm::PointerType::getUnqual(m_context) : nullptr,
            type, size);
    }

    return result.get();
}

Type* Codegen::unwrap_type(Type* type, bool ignore_distinct) {
    if (!type) {
        return nullptr;
    }

    if (auto* alias = dyn_cast<types::Alias>(type)) {
        if (alias->distinct && !ignore_distinct) {
            return type;
        }

        return unwrap_type(alias->type);
    }

    if (auto* ptr = dyn_cast<types::Pointer>(type)) {
        return get_ptr_type(unwrap_type(ptr->type), ptr->is_mutable);
    }

    if (auto* optional = dyn_cast<types::Optional>(type)) {
        return get_optional_type(unwrap_type(optional->type));
    }

    if (auto* result = dyn_cast<types::Result>(type)) {
        return get_result_type(
            unwrap_type(result->success), unwrap_type(result->error));
    }

    if (auto* range = dyn_cast<types::Range>(type)) {
        return get_range_type(unwrap_type(range->type), range->inclusive);
    }

    if (auto* array = dyn_cast<types::Array>(type)) {
        return get_array_type(unwrap_type(array->type), array->size);
    }

    if (auto* slice = dyn_cast<types::Slice>(type)) {
        return get_slice_type(unwrap_type(slice->type), slice->is_mutable);
    }

    if (auto* tuple = dyn_cast<types::Tuple>(type)) {
        std::vector<Type*> types;
        types.reserve(tuple->types.size());

        for (auto& element : tuple->types) {
            types.push_back(unwrap_type(element));
        }

        return get_tuple_type(types);
    }

    if (auto* func = dyn_cast<types::Function>(type)) {
        Type* return_type = unwrap_type(func->return_type);

        std::vector<Type*> param_types;
        param_types.reserve(func->param_types.size());

        for (auto& param_type : func->param_types) {
            param_types.push_back(unwrap_type(param_type));
        }

        return get_fn_type(
            return_type, param_types, func->default_args, func->variadic,
            func->has_params);
    }

    return type;
}

Type* Codegen::unwrap_aliases(Type* type) {
    while (auto* alias = dyn_cast<types::Alias>(type)) {
        type = alias->type;
    }

    return type;
}

} // namespace cent::backend
