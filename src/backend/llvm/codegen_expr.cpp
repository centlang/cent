#include <charconv>
#include <cstddef>
#include <cstdint>
#include <limits>

#include <llvm/IR/Constants.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Instructions.h>

#include "ast/expr/as_expr.h"
#include "ast/expr/binary_expr.h"
#include "ast/expr/call_expr.h"
#include "ast/expr/except_expr.h"
#include "ast/expr/identifier.h"
#include "ast/expr/index_expr.h"
#include "ast/expr/literals.h"
#include "ast/expr/member_expr.h"
#include "ast/expr/method_expr.h"
#include "ast/expr/slice_expr.h"
#include "ast/expr/unary_expr.h"
#include "ast/expr/unwrap_expr.h"

#include "ast/type/array_type.h"
#include "ast/type/named_type.h"

#include "backend/llvm/types/struct.h"
#include "backend/llvm/types/union.h"

#include "backend/llvm/codegen.h"

namespace cent::backend {

Value Codegen::generate(const ast::BinaryExpr& expr) {
    return generate_bin_logical_expr(*expr.lhs, *expr.rhs, expr.oper);
}

Value Codegen::generate(const ast::UnaryExpr& expr) {
    using enum frontend::Token::Type;

    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto* base_type = unwrap_type(value.type);

    switch (expr.oper.value) {
    case Minus:
        if (base_type->is_float()) {
            return Value{
                .type = value.type,
                .value = m_builder.CreateFNeg(load_rvalue(value).value)};
        }

        if (!base_type->is_sint() && !base_type->is_uint()) {
            error(expr.offset, "cannot apply `-` to a non-number type");
            return Value::poisoned();
        }

        return Value{
            .type = value.type,
            .value = m_builder.CreateNeg(load_rvalue(value).value)};
    case Bang:
        if (!is<types::Bool>(base_type)) {
            error(expr.offset, "cannot apply `!` to a non-boolean type");
            return Value::poisoned();
        }

        return Value{
            .type = value.type,
            .value = from_condition(m_builder.CreateICmpEQ(
                load_rvalue(value).value,
                llvm::ConstantInt::get(
                    m_primitive_types["bool"]->llvm_type, 0)))};
    case Star: {
        auto* pointer = dyn_cast<types::Pointer>(base_type);

        if (!pointer) {
            error(expr.offset, "dereference of a non-pointer type");
            return Value::poisoned();
        }

        if (is<types::Function>(pointer->type)) {
            error(expr.offset, "cannot dereference a function pointer");
            return Value::poisoned();
        }

        return Value{
            .type = pointer->type,
            .value = value.value,
            .ptr_depth = static_cast<std::uint8_t>(value.ptr_depth + 1),
            .is_mutable = pointer->is_mutable};
    }
    case And:
        if (!llvm::isa_and_nonnull<llvm::AllocaInst>(value.value) &&
            !llvm::isa_and_nonnull<llvm::GetElementPtrInst>(value.value) &&
            !llvm::isa_and_nonnull<llvm::GlobalVariable>(value.value)) {
            error(expr.offset, "taking the reference of a non-variable value");
            return Value::poisoned();
        }

        return Value{
            .type = get_ptr_type(value.type, value.is_mutable),
            .value = value.value,
            .ptr_depth = static_cast<std::uint8_t>(value.ptr_depth - 1)};
    case Not:
        if (!base_type->is_sint() && !base_type->is_uint()) {
            error(expr.offset, "cannot apply `~` to a non-integer type");
            return Value::poisoned();
        }

        return Value{
            .type = value.type,
            .value = m_builder.CreateNot(load_rvalue(value).value)};
    default:
        return Value::poisoned();
    }
}

Value Codegen::generate(const ast::ExceptExpr& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto* base_type = unwrap_type(value.type);
    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* success_block = llvm::BasicBlock::Create(m_context, "", function);
    auto* handler_block = llvm::BasicBlock::Create(m_context, "", function);

    auto must_diverge = [&] {
        error(expr.block->offset, "except handler must diverge");
    };

    if (auto* optional = dyn_cast<types::Optional>(base_type)) {
        auto* optional_bool = get_optional_bool(value);
        m_builder.CreateCondBr(optional_bool, success_block, handler_block);

        m_builder.SetInsertPoint(handler_block);

        if (expr.name) {
            error(expr.name->offset, "optional has no error value to capture");
            return Value::poisoned();
        }

        expr.block->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            must_diverge();
            return Value::poisoned();
        }

        m_builder.SetInsertPoint(success_block);
        auto* optional_value = get_optional_value(value);

        return {.type = optional->type, .value = optional_value};
    }

    auto* result_type = dyn_cast<types::Result>(base_type);

    if (!result_type) {
        error(expr.offset, "except requires an optional or result type");
        return Value::poisoned();
    }

    auto* tag = load_struct_member(
        m_primitive_types["bool"]->llvm_type, value, union_member_tag);

    m_builder.CreateCondBr(to_condition(tag), handler_block, success_block);
    m_builder.SetInsertPoint(handler_block);

    if (expr.name) {
        auto error =
            get_struct_member(result_type->error, value, union_member_value);

        auto names = m_current_scope->names;

        m_current_scope->names[expr.name->value] = {
            .element = error, .is_public = true};

        expr.block->codegen(*this);

        m_current_scope->names = std::move(names);
    } else {
        expr.block->codegen(*this);
    }

    if (!m_builder.GetInsertBlock()->getTerminator()) {
        must_diverge();
        return Value::poisoned();
    }

    m_builder.SetInsertPoint(success_block);
    return get_struct_member(result_type->success, value, union_member_value);
}

Value Codegen::generate(const ast::UnwrapExpr& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto* optional = dyn_cast<types::Optional>(unwrap_type(value.type));

    if (!optional) {
        error(expr.offset, "cannot apply `.!` to a non-optional type");
        return Value::poisoned();
    }

    if (g_options.release) {
        return Value{
            .type = optional->type, .value = get_optional_value(value)};
    }

    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* bool_false = llvm::BasicBlock::Create(m_context, "", function);
    auto* end = llvm::BasicBlock::Create(m_context, "", function);

    auto* optional_bool = get_optional_bool(value);
    m_builder.CreateCondBr(optional_bool, end, bool_false);

    m_builder.SetInsertPoint(bool_false);

    create_panic("`.!` used on `null` optional value");

    m_builder.SetInsertPoint(end);

    return Value{.type = optional->type, .value = get_optional_value(value)};
}

Value Codegen::generate(const ast::IntLiteral& expr) {
    std::string_view literal = expr.value;

    std::uint8_t base = [&] {
        enum : std::uint8_t { Bin = 2, Dec = 10, Oct = 8, Hex = 16 };

        if (literal.starts_with("0x")) {
            literal = literal.substr(2);

            return Hex;
        }

        if (literal.starts_with("0b")) {
            literal = literal.substr(2);

            return Bin;
        }

        if (literal.starts_with("0o")) {
            literal = literal.substr(2);

            return Oct;
        }

        return Dec;
    }();

    std::uint64_t value{};

    auto [pointer, result] = std::from_chars(
        literal.data(), literal.data() + literal.size(), value, base);

    if (result == std::errc::result_out_of_range) {
        error(expr.offset, "integer out of range");
        return Value::poisoned();
    }

    if (value <= (std::numeric_limits<std::int32_t>::max)()) {
        return Value{
            .type = m_primitive_types["i32"].get(),
            .value = llvm::ConstantInt::getSigned(
                llvm::Type::getInt32Ty(m_context),
                static_cast<std::int32_t>(value))};
    }

    if (value <= (std::numeric_limits<std::int64_t>::max)()) {
        return Value{
            .type = m_primitive_types["i64"].get(),
            .value = llvm::ConstantInt::getSigned(
                llvm::Type::getInt64Ty(m_context),
                static_cast<std::int64_t>(value))};
    }

    return Value{
        .type = m_primitive_types["u64"].get(),
        .value =
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(m_context), value)};
}

Value Codegen::generate(const ast::FloatLiteral& expr) {
    double value{};

    auto [pointer, result] = std::from_chars(
        expr.value.data(), expr.value.data() + expr.value.size(), value);

    if (result == std::errc::result_out_of_range) {
        error(expr.offset, "float out of range");
        return Value::poisoned();
    }

    return Value{
        .type = m_primitive_types["f64"].get(),
        .value =
            llvm::ConstantFP::get(llvm::Type::getDoubleTy(m_context), value)};
}

Value Codegen::generate(const ast::StrLiteral& expr) {
    return Value{
        .type =
            get_array_type(m_primitive_types["u8"].get(), expr.value.size()),
        .value =
            llvm::ConstantDataArray::getString(m_context, expr.value, false)};
}

Value Codegen::generate(const ast::RuneLiteral& expr) {
    auto* rune = m_primitive_types["rune"].get();

    return Value{
        .type = rune,
        .value = llvm::ConstantInt::get(rune->llvm_type, expr.value)};
}

Value Codegen::generate(const ast::BoolLiteral& expr) {
    return Value{
        .type = m_primitive_types["bool"].get(),
        .value = llvm::ConstantInt::get(
            m_primitive_types["bool"]->llvm_type, expr.value)};
}

Value Codegen::generate([[maybe_unused]] const ast::NullLiteral& expr) {
    return Value{.type = m_null_type.get(), .value = nullptr};
}

Value Codegen::generate([[maybe_unused]] const ast::Undefined& expr) {
    return Value{.type = m_undefined_type.get(), .value = nullptr};
}

Value Codegen::generate(const ast::RangeLiteral& expr) {
    auto begin = expr.begin->codegen(*this);
    auto end = expr.end->codegen(*this);

    if (!begin.ok() || !end.ok()) {
        return Value::poisoned();
    }

    auto begin_value = load_rvalue(begin);
    auto end_value = load_rvalue(end);

    auto value_x = begin_value;
    auto value_y = cast(begin_value.type, end_value);

    if (!value_y.ok()) {
        value_x = cast_or_error(expr.end->offset, end_value.type, begin_value);

        if (!value_x.ok()) {
            return Value::poisoned();
        }

        value_y = end_value;
    }

    auto* type = get_range_type(value_x.type, expr.inclusive);

    if (auto* begin_constant = llvm::dyn_cast<llvm::Constant>(value_x.value)) {
        if (auto* end_constant =
                llvm::dyn_cast<llvm::Constant>(value_y.value)) {
            return Value{
                .type = type,
                .value = llvm::ConstantStruct::get(
                    static_cast<llvm::StructType*>(type->llvm_type),
                    {begin_constant, end_constant})};
        }
    }

    auto* variable = create_alloca_or_error(expr.offset, type);

    if (!variable) {
        return Value::poisoned();
    }

    auto* begin_ptr = m_builder.CreateStructGEP(
        type->llvm_type, variable, range_member_begin);

    auto* end_ptr =
        m_builder.CreateStructGEP(type->llvm_type, variable, range_member_end);

    create_store(value_x, begin_ptr);
    create_store(value_y, end_ptr);

    return Value{
        .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
}

Value Codegen::generate(const ast::StructLiteral& expr) {
    auto* type = unwrap_type(expr.type->codegen(*this));

    if (!type) {
        return Value::poisoned();
    }

    auto get_index = [&](const std::map<std::string_view, std::size_t>& members,
                         const ast::StructLiteral::Field& field)
        -> std::optional<std::size_t> {
        auto iterator = members.find(field.name.value);

        if (iterator == members.end()) {
            error(
                field.name.offset, "no such member: {}",
                log::quoted(field.name.value));

            return std::nullopt;
        }

        return iterator->second;
    };

    if (auto* union_type = dyn_cast<types::Union>(type)) {
        if (expr.fields.size() != 1) {
            error(
                expr.type->offset,
                "union literals must have exactly one field");

            return Value::poisoned();
        }

        const auto& field = expr.fields[0];
        auto value = field.value->codegen(*this);

        if (!value.ok()) {
            return Value::poisoned();
        }

        auto* variable = create_alloca_or_error(expr.offset, union_type);

        if (!variable) {
            return Value::poisoned();
        }

        auto index = get_index(
            m_members[static_cast<llvm::StructType*>(union_type->llvm_type)],
            field);

        if (!index) {
            return Value::poisoned();
        }

        auto* value_ptr = m_builder.CreateStructGEP(
            union_type->llvm_type, variable, union_member_value);

        auto val = cast_or_error(
            field.value->offset, union_type->fields[*index], value);

        if (!val.ok()) {
            return Value::poisoned();
        }

        create_store(val, value_ptr);

        if (union_type->tag_type) {
            auto* tag_member = m_builder.CreateStructGEP(
                union_type->llvm_type, variable, union_member_tag);

            m_builder.CreateStore(
                llvm::ConstantInt::get(union_type->tag_type->llvm_type, *index),
                tag_member);
        }

        return Value{
            .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
    }

    auto* struct_type = dyn_cast<types::Struct>(type);

    if (!struct_type) {
        error(expr.type->offset, "not a structure");
        return Value::poisoned();
    }

    bool is_const = true;

    if (expr.fields.size() != struct_type->fields.size()) {
        error(expr.type->offset, "incorrect number of fields initialized");
        return Value::poisoned();
    }

    std::vector<Value> values;
    values.reserve(expr.fields.size());

    for (const auto& field : expr.fields) {
        auto value = field.value->codegen(*this);

        if (!value.ok()) {
            return Value::poisoned();
        }

        value = load_rvalue(value);

        auto index = get_index(
            m_members[static_cast<llvm::StructType*>(struct_type->llvm_type)],
            field);

        if (!index) {
            return Value::poisoned();
        }

        auto val = cast_or_error(
            field.value->offset, struct_type->fields[*index], value);

        if (!val.ok()) {
            return Value::poisoned();
        }

        if (!get_constant(val)) {
            is_const = false;
        }

        values.push_back(val);
    }

    if (is_const) {
        std::vector<llvm::Constant*> llvm_values(struct_type->fields.size());

        for (std::size_t i = 0; i < expr.fields.size(); ++i) {
            auto index = get_index(
                m_members[static_cast<llvm::StructType*>(
                    struct_type->llvm_type)],
                expr.fields[i]);

            if (!index) {
                return Value::poisoned();
            }

            llvm_values[*index] = get_constant(values[i]);
        }

        if (struct_type->has_tail) {
            llvm_values.push_back(
                llvm::UndefValue::get(
                    static_cast<llvm::StructType*>(struct_type->llvm_type)
                        ->getElementType(
                            static_cast<std::uint32_t>(
                                struct_type->fields.size()))));
        }

        return Value{
            .type = type,
            .value = llvm::ConstantStruct::get(
                static_cast<llvm::StructType*>(struct_type->llvm_type),
                llvm_values)};
    }

    auto* variable = create_alloca_or_error(expr.offset, struct_type);

    if (!variable) {
        return Value::poisoned();
    }

    for (std::size_t i = 0; i < expr.fields.size(); ++i) {
        auto index = get_index(
            m_members[static_cast<llvm::StructType*>(struct_type->llvm_type)],
            expr.fields[i]);

        if (!index) {
            return Value::poisoned();
        }

        auto* member = m_builder.CreateStructGEP(
            struct_type->llvm_type, variable,
            static_cast<std::uint32_t>(*index));

        create_store(values[i], member);
    }

    return Value{
        .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
}

Value Codegen::generate(const ast::ArrayLiteral& expr) {
    auto* type = static_cast<ast::ArrayType*>(expr.type.get());

    auto* array_type = static_cast<types::Array*>(
        type->size ? type->codegen(*this)
                   : type->codegen(*this, expr.elements.size()));

    bool is_const = true;

    if (expr.elements.size() != array_type->size) {
        error(expr.type->offset, "incorrect number of elements");
        return Value::poisoned();
    }

    std::vector<Value> values;
    values.reserve(expr.elements.size());

    for (const auto& element : expr.elements) {
        auto value = element->codegen(*this);

        if (!value.ok()) {
            return Value::poisoned();
        }

        auto val = cast_or_error(element->offset, array_type->type, value);

        if (!val.ok()) {
            return Value::poisoned();
        }

        if (!get_constant(val)) {
            is_const = false;
        }

        values.push_back(val);
    }

    if (is_const) {
        std::vector<llvm::Constant*> llvm_values;
        llvm_values.reserve(expr.elements.size());

        for (auto& value : values) {
            llvm_values.push_back(get_constant(value));
        }

        return Value{
            .type = array_type,
            .value = llvm::ConstantArray::get(
                static_cast<llvm::ArrayType*>(array_type->llvm_type),
                llvm_values)};
    }

    auto* variable = create_alloca_or_error(expr.offset, array_type);

    if (!variable) {
        return Value::poisoned();
    }

    for (std::size_t i = 0; i < expr.elements.size(); ++i) {
        auto* ptr = m_builder.CreateGEP(
            array_type->llvm_type, variable,
            {llvm::ConstantInt::get(m_size, 0),
             llvm::ConstantInt::get(m_size, i)});

        create_store(values[i], ptr);
    }

    return Value{
        .type = array_type, .value = variable, .ptr_depth = 1, .memcpy = true};
}

Value Codegen::generate(const ast::TupleLiteral& expr) {
    bool is_const = true;

    std::vector<Value> values;
    values.reserve(expr.elements.size());

    std::vector<Type*> types;
    types.reserve(expr.elements.size());

    for (const auto& element : expr.elements) {
        auto value = element->codegen(*this);

        if (!value.ok()) {
            return Value::poisoned();
        }

        if (!get_constant(value)) {
            is_const = false;
        }

        values.push_back(value);
        types.push_back(value.type);
    }

    auto* type = get_tuple_type(types);

    if (!type->llvm_type) {
        error(expr.offset, "cannot infer tuple type");
        return Value::poisoned();
    }

    auto* struct_type = static_cast<llvm::StructType*>(type->llvm_type);

    if (is_const) {
        std::vector<llvm::Constant*> llvm_values;
        llvm_values.reserve(expr.elements.size());

        for (auto& value : values) {
            llvm_values.push_back(get_constant(value));
        }

        return Value{
            .type = type,
            .value = llvm::ConstantStruct::get(struct_type, llvm_values)};
    }

    auto* variable = create_alloca_or_error(expr.offset, type);

    if (!variable) {
        return Value::poisoned();
    }

    for (std::size_t i = 0; i < values.size(); ++i) {
        auto* ptr = m_builder.CreateStructGEP(
            struct_type, variable, static_cast<std::uint32_t>(i));

        create_store(values[i], ptr);
    }

    return Value{
        .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
}

Value Codegen::generate(const ast::Identifier& expr) {
    auto* scope = resolve_scope(expr.value);

    if (!scope) {
        return Value::poisoned();
    }

    auto [name, offset] = expr.value.back();

    auto* value = get_name(offset, name, *scope);

    if (!value) {
        return Value::poisoned();
    }

    auto result = *value;

    if (is<types::Function>(result.type)) {
        result.type = get_ptr_type(result.type, false);
    }

    return result;
}

Value Codegen::generate(const ast::CallExpr& expr) {
    auto not_a_function = [&] {
        error(expr.identifier->offset, "not a function");
    };

    if (const auto* identifier =
            dynamic_cast<const ast::Identifier*>(expr.identifier.get())) {
        auto [name, offset] = identifier->value.back();
        auto* scope = resolve_scope(identifier->value);

        if (scope) {
            auto* gen = get_generic_fn(offset, name, *scope);

            if (gen && gen->parent_type_params.empty()) {
                std::vector<OffsetValue<Value>> arguments;
                arguments.reserve(expr.arguments.size());

                for (const auto& argument : expr.arguments) {
                    auto arg_value = argument->codegen(*this);

                    arguments.push_back(
                        {.value = arg_value, .offset = argument->offset});
                }

                std::vector<Type*> type_args;
                type_args.resize(gen->type_params.size(), nullptr);

                for (std::size_t i = 0;
                     i < gen->params.size() && i < arguments.size(); ++i) {
                    auto* param_type = gen->params[i].type;
                    auto* arg_type = arguments[i].value.type;

                    if (!deduce_type_arg(
                            param_type, arg_type, gen->type_params,
                            type_args)) {
                        error(
                            offset, "could not deduce type for parameter {}",
                            log::quoted(gen->params[i].name));

                        return Value::poisoned();
                    }
                }

                for (auto* arg : type_args) {
                    if (!arg) {
                        error(
                            offset,
                            "could not deduce type arguments for generic "
                            "function "
                            "{}",
                            log::quoted(name));

                        return Value::poisoned();
                    }
                }

                if (gen->kind != GenericFunction::FnKind::Normal) {
                    return create_intrinsic_call(
                        offset, gen, type_args, arguments);
                }

                auto result = inst_generic_fn(gen, type_args);

                if (!result.ok()) {
                    return Value::poisoned();
                }

                auto* fn_type = static_cast<types::Function*>(result.type);

                return create_call(
                    offset, fn_type, static_cast<llvm::Function*>(result.value),
                    arguments);
            }
        }
    }

    auto value = expr.identifier->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    value = load_rvalue(value);

    if (!value.value) {
        return Value{.type = m_void_type.get(), .value = {}};
    }

    auto* base_type = unwrap_type(value.type);

    std::vector<OffsetValue<Value>> arguments;
    arguments.reserve(expr.arguments.size());

    for (const auto& argument : expr.arguments) {
        auto value = argument->codegen(*this);
        arguments.push_back({.value = value, .offset = argument->offset});
    }

    if (auto* type = dyn_cast<types::Function>(base_type)) {
        return create_call(
            expr.identifier->offset, type, value.value, arguments);
    }

    if (auto* pointer = dyn_cast<types::Pointer>(base_type)) {
        base_type = unwrap_type(pointer->type);

        if (auto* type = dyn_cast<types::Function>(base_type)) {
            return create_call(
                expr.identifier->offset, type, value.value, arguments);
        }
    }

    not_a_function();
    return Value::poisoned();
}

Value Codegen::generate(const ast::CallExprGeneric& expr) {
    auto [name, offset] = expr.identifier->value.back();

    std::vector<Type*> parent_type_args;
    parent_type_args.reserve(expr.parent_type_args.size());

    for (const auto& arg : expr.parent_type_args) {
        auto* type = arg->codegen(*this);

        if (!type) {
            return Value::poisoned();
        }

        parent_type_args.push_back(type);
    }

    std::vector<Type*> fn_type_args;
    fn_type_args.reserve(expr.type_args.size());

    for (const auto& arg : expr.type_args) {
        auto* type = arg->codegen(*this);

        if (!type) {
            return Value::poisoned();
        }

        fn_type_args.push_back(type);
    }

    std::vector<OffsetValue<Value>> arguments;
    fn_type_args.reserve(expr.arguments.size());

    for (const auto& argument : expr.arguments) {
        auto arg_value = argument->codegen(*this);
        arguments.push_back({.value = arg_value, .offset = argument->offset});
    }

    GenericFunction* gen = nullptr;
    auto* scope = resolve_scope(expr.identifier->value);

    if (scope) {
        gen = get_generic_fn(offset, name, *scope);
    }

    auto get_generic_associated =
        [&](auto& associated_fns) -> GenericFunction* {
        auto func = associated_fns.find(name);

        if (func != associated_fns.end()) {
            return &func->second;
        }

        if (auto hint = did_you_mean_hint(name, associated_fns)) {
            error_hint(
                offset, *hint, "no such function: {}", log::quoted(name));
        } else {
            error(offset, "no such function: {}", log::quoted(name));
        }

        return nullptr;
    };

    if (!gen && !parent_type_args.empty() &&
        expr.identifier->value.size() >= 2) {
        auto& ident = expr.identifier->value;

        Scope* scope = m_current_scope;

        for (std::size_t i = 0; i < ident.size() - 2; ++i) {
            scope = get_scope(ident[i].offset, ident[i].value, *scope);

            if (!scope) {
                break;
            }
        }

        auto type = ident[ident.size() - 2].value;

        auto* gen_struct = get_generic_struct(offset, type, *scope);

        if (gen_struct) {
            gen = get_generic_associated(gen_struct->associated_fns);

            if (!gen) {
                return Value::poisoned();
            }
        } else {
            auto* gen_union = get_generic_union(offset, type, *scope);

            if (!gen_union) {
                if (auto hint = did_you_mean_hint(
                        type, scope->generic_structs, scope->generic_unions)) {
                    error_hint(
                        offset, *hint, "no such generic type: {}",
                        log::quoted(type));
                } else {
                    error(
                        offset, "no such generic type: {}", log::quoted(type));
                }

                return Value::poisoned();
            }

            gen = get_generic_associated(gen_union->associated_fns);

            if (!gen) {
                return Value::poisoned();
            }
        }
    }

    if (!gen) {
        if (auto hint = did_you_mean_hint(name, scope->generic_fns)) {
            error_hint(
                offset, *hint, "no such generic function: {}",
                log::quoted(name));
        } else {
            error(offset, "no such generic function: {}", log::quoted(name));
        }

        return Value::poisoned();
    }

    if (expr.type_args.size() > gen->type_params.size()) {
        error(offset, "too many type arguments");
        return Value::poisoned();
    }

    if (gen->kind != GenericFunction::FnKind::Normal) {
        return create_intrinsic_call(offset, gen, fn_type_args, arguments);
    }

    if (gen->parent_type_params.empty()) {
        auto result = inst_generic_fn(gen, fn_type_args);

        if (!result.ok()) {
            return Value::poisoned();
        }

        return create_call(
            offset, static_cast<types::Function*>(result.type),
            static_cast<llvm::Function*>(result.value), arguments);
    }

    if (parent_type_args.empty()) {
        error(
            offset,
            "no type arguments for generictype of associated function {} "
            "provided",
            log::quoted(name));

        return Value::poisoned();
    }

    if (parent_type_args.size() > gen->parent_type_params.size()) {
        error(offset, "too many type arguments");
        return Value::poisoned();
    }

    if (expr.type_args.empty()) {
        fn_type_args.resize(gen->type_params.size(), nullptr);

        for (std::size_t i = 0; i < gen->params.size() && i < arguments.size();
             ++i) {
            auto* param_type = gen->params[i].type;

            if (auto* resolved = inst_type_param(
                    gen->parent_type_params, parent_type_args, param_type)) {
                param_type = resolved;
            }

            if (!deduce_type_arg(
                    param_type, arguments[i].value.type, gen->type_params,
                    fn_type_args)) {
                error(
                    offset, "could not deduce type for parameter {}",
                    log::quoted(gen->params[i].name));

                return Value::poisoned();
            }
        }

        for (auto* arg : fn_type_args) {
            if (!arg) {
                error(
                    offset,
                    "could not deduce type arguments for generic function {}",
                    log::quoted(name));

                return Value::poisoned();
            }
        }
    }

    auto result = inst_generic_fn(gen, fn_type_args, parent_type_args);

    if (!result.ok()) {
        return Value::poisoned();
    }

    return create_call(
        offset, static_cast<types::Function*>(result.type),
        static_cast<llvm::Function*>(result.value), arguments);
}

Value Codegen::generate_self(
    const Value& value, Type* first_param_type, std::size_t offset,
    std::string_view name) {
    if (auto* type = dyn_cast<types::Pointer>(first_param_type)) {
        bool value_is_mutable = value.is_mutable;
        auto* pointer = dyn_cast<types::Pointer>(value.type);

        if (pointer) {
            value_is_mutable = pointer->is_mutable;
        }

        if (!value_is_mutable && type->is_mutable) {
            error(
                offset, "cannot call method {} on an immutable value",
                log::quoted(name));

            return Value::poisoned();
        }

        if (pointer) {
            return value;
        }

        if (value.ptr_depth < 1) {
            error(offset, "type mismatch");
            return Value::poisoned();
        }

        return {
            .type = get_ptr_type(value.type, value_is_mutable),
            .value = load_lvalue(value).value};
    }

    if (auto* pointer = dyn_cast<types::Pointer>(value.type)) {
        return {
            .type = pointer->type,
            .value = m_builder.CreateLoad(
                pointer->type->llvm_type, load_rvalue(value).value)};
    }

    return value;
}

Value Codegen::call_generic_fn_with_self(
    const std::vector<OffsetValue<Value>>& args, GenericFunction* func,
    const std::vector<Type*>& type_args, std::size_t offset,
    std::string_view name, const std::vector<Type*>& parent_types) {
    auto fn_inst = inst_generic_fn(func, type_args, parent_types);

    if (!fn_inst.ok()) {
        return Value::poisoned();
    }

    auto* fn_type = static_cast<types::Function*>(fn_inst.type);

    std::vector<OffsetValue<Value>> arguments;
    arguments.reserve(args.size());

    auto self =
        generate_self(args[0].value, fn_type->param_types[0], offset, name);

    if (!self.ok()) {
        return Value::poisoned();
    }

    arguments.push_back({.value = self, .offset = args[0].offset});

    for (std::size_t i = 1; i < args.size(); ++i) {
        arguments.push_back(args[i]);
    }

    return create_call(
        offset, fn_type, static_cast<llvm::Function*>(fn_inst.value),
        arguments);
}

Value Codegen::generate(const ast::MethodExpr& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    Type* type = value.type;
    auto method = type->methods.find(expr.name.value);

    if (method == type->methods.end()) {
        if (auto* ptr = dyn_cast<types::Pointer>(type)) {
            type = ptr->type;
            method = type->methods.find(expr.name.value);
        }
    }

    if (method != type->methods.end()) {
        auto self = generate_self(
            value, method->second.type->param_types[0], expr.name.offset,
            expr.name.value);

        if (!self.ok()) {
            return Value::poisoned();
        }

        std::vector<OffsetValue<Value>> arguments;
        arguments.reserve(expr.arguments.size() + 1);

        arguments.push_back({.value = self, .offset = expr.value->offset});

        for (const auto& arg : expr.arguments) {
            auto arg_value = arg->codegen(*this);
            arguments.push_back({.value = arg_value, .offset = arg->offset});
        }

        return create_call(
            expr.name.offset, method->second.type, method->second.function,
            arguments);
    }

    auto gen_method = get_generic_method(value.type, expr.name.value);

    if (!gen_method.function) {
        error(
            expr.name.offset, "no such method: {}",
            log::quoted(expr.name.value));

        return Value::poisoned();
    }

    auto* func = gen_method.function;

    std::vector<OffsetValue<Value>> args;

    args.reserve(expr.arguments.size() + 1);
    args.push_back({.value = value, .offset = expr.value->offset});

    for (const auto& arg : expr.arguments) {
        auto arg_value = arg->codegen(*this);

        if (!arg_value.ok()) {
            return Value::poisoned();
        }

        args.push_back({.value = arg_value, .offset = arg->offset});
    }

    std::vector<Type*> deduced(func->type_params.size(), nullptr);

    auto could_not_deduce = [&] {
        error(
            expr.name.offset, "could not deduce type arguments for method {}",
            log::quoted(expr.name.value));
    };

    for (std::size_t i = 1; i < func->params.size() && i < args.size(); ++i) {
        auto* param_type = func->params[i].type;

        if (!gen_method.parent_args.empty()) {
            param_type = inst_type_param(
                func->parent_type_params, gen_method.parent_args, param_type);

            if (!param_type) {
                could_not_deduce();
                return Value::poisoned();
            }
        }

        if (!deduce_type_arg(
                param_type, args[i].value.type, func->type_params, deduced)) {
            error(
                expr.name.offset, "could not deduce type for parameter {}",
                log::quoted(func->params[i].name));

            return Value::poisoned();
        }
    }

    for (auto* arg : deduced) {
        if (!arg) {
            could_not_deduce();
        }
    }

    return call_generic_fn_with_self(
        args, func, deduced, expr.name.offset, expr.name.value,
        gen_method.parent_args);
}

Value Codegen::generate(const ast::MethodExprGeneric& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto method = get_generic_method(value.type, expr.name.value);

    if (!method.function) {
        error(
            expr.name.offset, "no such method: {}",
            log::quoted(expr.name.value));

        return Value::poisoned();
    }

    if (expr.type_args.size() > method.function->type_params.size()) {
        error(expr.offset, "too many type arguments");
        return Value::poisoned();
    }

    std::vector<Type*> type_args;
    type_args.reserve(expr.type_args.size());

    for (const auto& arg : expr.type_args) {
        auto* type = arg->codegen(*this);

        if (!type) {
            return Value::poisoned();
        }

        type_args.push_back(type);
    }

    std::vector<OffsetValue<Value>> args;

    args.reserve(expr.arguments.size() + 1);
    args.push_back({.value = value, .offset = expr.value->offset});

    for (const auto& arg : expr.arguments) {
        auto arg_value = arg->codegen(*this);

        if (!arg_value.ok()) {
            return Value::poisoned();
        }

        args.push_back({.value = arg_value, .offset = arg->offset});
    }

    return call_generic_fn_with_self(
        args, method.function, type_args, expr.name.offset, expr.name.value,
        method.parent_args);
}

Value Codegen::generate(const ast::MemberExpr& expr) {
    auto parent = expr.parent->codegen(*this);

    if (!parent.ok()) {
        return Value::poisoned();
    }

    auto no_such_member = [&] {
        error(
            expr.member.offset, "no such member: {}",
            log::quoted(expr.member.value));
    };

    auto get_member =
        [&](llvm::StructType* type) -> std::optional<std::size_t> {
        auto iterator = m_members[type].find(expr.member.value);

        if (iterator == m_members[type].end()) {
            no_such_member();
            return std::nullopt;
        }

        return iterator->second;
    };

    auto* base_type = unwrap_type(parent.type);

    if (auto* tuple = dyn_cast<types::Tuple>(base_type)) {
        if (expr.member.type != frontend::Token::Type::IntLiteral) {
            no_such_member();
            return Value::poisoned();
        }

        std::size_t value{};
        std::string_view literal = expr.member.value;

        std::from_chars(literal.data(), literal.data() + literal.size(), value);

        if (value >= tuple->types.size()) {
            no_such_member();
            return Value::poisoned();
        }

        return get_struct_member(
            tuple->types[value], parent, static_cast<std::uint32_t>(value));
    }

    auto not_a_struct = [&] {
        error(expr.member.offset, "member access of a non-structure type");
    };

    parent = load_lvalue(parent);

    if (auto* slice = dyn_cast<types::Slice>(base_type)) {
        if (expr.member.value == "ptr") {
            return get_struct_member(
                get_ptr_type(slice->type, slice->is_mutable), parent,
                slice_member_ptr);
        }

        if (expr.member.value != "len") {
            not_a_struct();
            return Value::poisoned();
        }

        return get_struct_member(
            m_primitive_types["usize"].get(), parent, slice_member_len);
    }

    if (auto* array = dyn_cast<types::Array>(base_type)) {
        if (expr.member.value == "ptr") {
            parent = materialize(parent);

            if (!parent.ok()) {
                return Value::poisoned();
            }

            return Value{
                .type = get_ptr_type(array->type, parent.is_mutable),
                .value = m_builder.CreateGEP(
                    array->llvm_type, parent.value,
                    {llvm::ConstantInt::get(m_size, 0),
                     llvm::ConstantInt::get(m_size, 0)})};
        }

        if (expr.member.value != "len") {
            not_a_struct();
            return Value::poisoned();
        }

        auto* usize = m_primitive_types["usize"].get();

        return Value{
            .type = usize,
            .value = llvm::ConstantInt::get(usize->llvm_type, array->size)};
    }

    if (auto* array = dyn_cast<types::VarLenArray>(base_type)) {
        if (expr.member.value == "ptr") {
            return Value{
                .type = get_ptr_type(array->type, parent.is_mutable),
                .value = m_builder.CreateGEP(
                    array->type->llvm_type, parent.value,
                    llvm::ConstantInt::get(m_size, 0))};
        }

        if (expr.member.value != "len") {
            not_a_struct();
            return Value::poisoned();
        }

        auto* usize = m_primitive_types["usize"].get();
        return Value{.type = usize, .value = array->size};
    }

    if (auto* pointer = dyn_cast<types::Pointer>(base_type)) {
        parent = {
            .type = pointer->type,
            .value = load_rvalue(parent).value,
            .ptr_depth = 1,
            .is_mutable = pointer->is_mutable,
            .memcpy = true};

        base_type = parent.type;
    }

    if (auto* union_type = dyn_cast<types::Union>(base_type)) {
        auto index =
            get_member(static_cast<llvm::StructType*>(union_type->llvm_type));

        if (!index) {
            return Value::poisoned();
        }

        return get_struct_member(
            union_type->fields[*index], parent, union_member_value);
    }

    auto* struct_type = dyn_cast<types::Struct>(base_type);

    if (!struct_type) {
        not_a_struct();
        return Value::poisoned();
    }

    auto index =
        get_member(static_cast<llvm::StructType*>(struct_type->llvm_type));

    if (!index) {
        return Value::poisoned();
    }

    return get_struct_member(
        struct_type->fields[*index], parent,
        static_cast<std::uint32_t>(*index));
}

Value Codegen::generate(const ast::IndexExpr& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    value = load_lvalue(value);

    auto index = expr.index->codegen(*this);

    if (!index.ok()) {
        return Value::poisoned();
    }

    auto index_val = cast_or_error(
        expr.index->offset, m_primitive_types["usize"].get(),
        load_rvalue(index));

    if (!index_val.ok()) {
        return Value::poisoned();
    }

    auto* value_type = unwrap_type(value.type);

    if (auto* slice = dyn_cast<types::Slice>(value_type)) {
        if (!g_options.release) {
            auto* len_value =
                load_struct_member(m_size, value, slice_member_len);

            create_out_of_bounds_check(index_val.value, len_value);
        }

        auto* ptr_value = load_struct_member(
            llvm::PointerType::getUnqual(m_context), value, slice_member_ptr);

        return Value{
            .type = slice->type,
            .value = m_builder.CreateGEP(
                slice->type->llvm_type, ptr_value, index_val.value),
            .ptr_depth = 1,
            .is_mutable = slice->is_mutable};
    }

    if (auto* array = dyn_cast<types::VarLenArray>(value_type)) {
        if (!g_options.release) {
            create_out_of_bounds_check(index_val.value, array->size);
        }

        return Value{
            .type = array->type,
            .value = m_builder.CreateGEP(
                array->type->llvm_type, value.value, index_val.value),
            .ptr_depth = 1,
            .is_mutable = value.is_mutable};
    }

    auto* array = dyn_cast<types::Array>(value_type);

    if (!array) {
        error(expr.value->offset, "index access of a non-array type");
        return Value::poisoned();
    }

    value = materialize(value);

    if (!value.ok()) {
        return Value::poisoned();
    }

    if (!g_options.release) {
        auto* len_value = llvm::ConstantInt::get(m_size, array->size);
        create_out_of_bounds_check(index_val.value, len_value);
    }

    return Value{
        .type = array->type,
        .value = m_builder.CreateGEP(
            array->llvm_type, value.value,
            {llvm::ConstantInt::get(m_size, 0), index_val.value}),
        .ptr_depth = 1,
        .is_mutable = value.is_mutable};
}

Value Codegen::generate(const ast::SliceExpr& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    value = load_lvalue(value);

    Value low = Value::poisoned();

    if (expr.low) {
        low = expr.low->codegen(*this);

        if (!low.ok()) {
            return Value::poisoned();
        }

        low = load_rvalue(low);

        low = cast_or_error(
            expr.low->offset, m_primitive_types["usize"].get(), low);

        if (!low.ok()) {
            return Value::poisoned();
        }
    } else {
        low = {
            .type = m_primitive_types["usize"].get(),
            .value = llvm::ConstantInt::get(m_size, 0)};
    }

    Value high = Value::poisoned();

    if (expr.high) {
        high = expr.high->codegen(*this);

        if (!high.ok()) {
            return Value::poisoned();
        }

        high = load_rvalue(high);

        high = cast_or_error(
            expr.high->offset, m_primitive_types["usize"].get(), high);

        if (!high.ok()) {
            return Value::poisoned();
        }
    }

    auto high_low_check = [&] {
        if (!g_options.release) {
            auto* function = m_builder.GetInsertBlock()->getParent();

            auto* high_is_lower_than_low =
                llvm::BasicBlock::Create(m_context, "", function);

            auto* end = llvm::BasicBlock::Create(m_context, "", function);

            m_builder.CreateCondBr(
                m_builder.CreateICmpULE(low.value, high.value), end,
                high_is_lower_than_low);

            m_builder.SetInsertPoint(high_is_lower_than_low);

            create_panic("high index is smaller than low index");

            m_builder.SetInsertPoint(end);
        }
    };

    auto* value_type = unwrap_type(value.type);

    if (auto* type = dyn_cast<types::Array>(value_type)) {
        value = materialize(value);

        if (!value.ok()) {
            return Value::poisoned();
        }

        if (!high.ok()) {
            high = {
                .type = m_primitive_types["usize"].get(),
                .value = llvm::ConstantInt::get(m_size, type->size)};
        }

        high_low_check();

        if (!g_options.release) {
            create_out_of_bounds_check(
                high.value, llvm::ConstantInt::get(m_size, type->size), true);
        }

        auto* ptr_value =
            m_builder.CreateGEP(type->type->llvm_type, value.value, low.value);

        auto* len_value = m_builder.CreateSub(high.value, low.value);

        auto* variable = create_alloca_or_error(expr.offset, m_slice_type);

        if (!variable) {
            return Value::poisoned();
        }

        auto* ptr_member =
            m_builder.CreateStructGEP(m_slice_type, variable, slice_member_ptr);

        auto* len_member =
            m_builder.CreateStructGEP(m_slice_type, variable, slice_member_len);

        m_builder.CreateStore(ptr_value, ptr_member);
        m_builder.CreateStore(len_value, len_member);

        return Value{
            .type = get_slice_type(type->type, value.is_mutable),
            .value = variable,
            .ptr_depth = 1,
            .memcpy = true};
    }

    if (auto* type = dyn_cast<types::VarLenArray>(value_type)) {
        if (!high.ok()) {
            high = {
                .type = m_primitive_types["usize"].get(), .value = type->size};
        }

        high_low_check();

        if (!g_options.release) {
            create_out_of_bounds_check(high.value, type->size, true);
        }

        auto* ptr_value =
            m_builder.CreateGEP(type->type->llvm_type, value.value, low.value);

        auto* len_value = m_builder.CreateSub(high.value, low.value);

        auto* variable = create_alloca_or_error(expr.offset, m_slice_type);

        if (!variable) {
            return Value::poisoned();
        }

        auto* ptr_member =
            m_builder.CreateStructGEP(m_slice_type, variable, slice_member_ptr);

        auto* len_member =
            m_builder.CreateStructGEP(m_slice_type, variable, slice_member_len);

        m_builder.CreateStore(ptr_value, ptr_member);
        m_builder.CreateStore(len_value, len_member);

        return Value{
            .type = get_slice_type(type->type, value.is_mutable),
            .value = variable,
            .ptr_depth = 1,
            .memcpy = true};
    }

    auto* type = dyn_cast<types::Slice>(value_type);

    if (!type) {
        error(expr.value->offset, "slice expression of a non-slice type");
        return Value::poisoned();
    }

    value = materialize(value);

    if (!value.ok()) {
        return Value::poisoned();
    }

    if (!high.ok()) {
        auto* len_member = m_builder.CreateStructGEP(
            type->llvm_type, value.value, slice_member_len);

        high = {
            .type = m_primitive_types["usize"].get(),
            .value = m_builder.CreateLoad(m_size, len_member)};
    }

    high_low_check();

    if (!g_options.release) {
        auto* len_value = load_struct_member(m_size, value, slice_member_len);
        create_out_of_bounds_check(high.value, len_value, true);
    }

    auto* ptr_value = load_struct_member(
        llvm::PointerType::getUnqual(m_context), value, slice_member_ptr);

    auto* new_ptr_value =
        m_builder.CreateGEP(type->type->llvm_type, ptr_value, low.value);

    auto* new_len_value = m_builder.CreateSub(high.value, low.value);

    auto* variable = create_alloca_or_error(expr.offset, type);

    if (!variable) {
        return Value::poisoned();
    }

    auto* new_ptr_member =
        m_builder.CreateStructGEP(type->llvm_type, variable, slice_member_ptr);

    auto* new_len_member =
        m_builder.CreateStructGEP(type->llvm_type, variable, slice_member_len);

    m_builder.CreateStore(new_ptr_value, new_ptr_member);
    m_builder.CreateStore(new_len_value, new_len_member);

    return Value{
        .type = type, .value = variable, .ptr_depth = 1, .memcpy = true};
}

Value Codegen::generate(const ast::AsExpr& expr) {
    auto value = expr.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto* type = expr.type->codegen(*this);

    if (!type) {
        return Value::poisoned();
    }

    return cast_or_error(expr.type->offset, type, value, false);
}

Value Codegen::generate_bin_logical_expr(
    const ast::Expression& lhs, const ast::Expression& rhs,
    OffsetValue<frontend::Token::Type> oper) {
    using enum frontend::Token::Type;

    auto lhs_value = lhs.codegen(*this);

    if (!lhs_value.ok()) {
        return Value::poisoned();
    }

    auto* lhs_base_type = unwrap_type(lhs_value.type);

    if (oper.value == AndAnd || oper.value == OrOr) {
        if (!is<types::Bool>(lhs_base_type)) {
            error(lhs.offset, "type mismatch");
            return Value::poisoned();
        }

        auto* root = m_builder.GetInsertBlock();
        auto* function = root->getParent();

        auto* next = llvm::BasicBlock::Create(m_context, "", function);
        auto* end = llvm::BasicBlock::Create(m_context, "", function);

        if (oper.value == AndAnd) {
            m_builder.CreateCondBr(
                to_condition(load_rvalue(lhs_value).value), next, end);
        } else {
            m_builder.CreateCondBr(
                to_condition(load_rvalue(lhs_value).value), end, next);
        }

        m_builder.SetInsertPoint(next);

        auto rhs_value = rhs.codegen(*this);

        if (!rhs_value.ok()) {
            return Value::poisoned();
        }

        auto value_y =
            cast_or_error(rhs.offset, lhs_value.type, load_rvalue(rhs_value));

        if (!value_y.ok()) {
            return Value::poisoned();
        }

        auto* rhs_pred = m_builder.GetInsertBlock();

        if (rhs_pred->getTerminator()) {
            m_builder.SetInsertPoint(end);

            return {
                .type = lhs_value.type,
                .value = llvm::ConstantInt::get(
                    lhs_base_type->llvm_type, oper.value == OrOr)};
        }

        m_builder.CreateBr(end);
        m_builder.SetInsertPoint(end);

        auto* phi = m_builder.CreatePHI(lhs_base_type->llvm_type, 2);

        phi->addIncoming(
            llvm::ConstantInt::get(
                lhs_base_type->llvm_type, oper.value == OrOr),
            root);

        phi->addIncoming(value_y.value, rhs_pred);

        return Value{.type = lhs_value.type, .value = phi};
    }

    if (oper.value == QuestionQuestion) {
        auto* optional = dyn_cast<types::Optional>(lhs_base_type);

        if (!optional) {
            error(lhs.offset, "type mismatch");
            return Value::poisoned();
        }

        auto* root = m_builder.GetInsertBlock();
        auto* function = root->getParent();

        auto* bool_true = llvm::BasicBlock::Create(m_context, "", function);
        auto* bool_false = llvm::BasicBlock::Create(m_context, "", function);
        auto* end = llvm::BasicBlock::Create(m_context, "", function);

        auto* optional_bool = get_optional_bool(lhs_value);

        m_builder.CreateCondBr(optional_bool, bool_true, bool_false);

        m_builder.SetInsertPoint(bool_true);

        auto* optional_value = get_optional_value(lhs_value);

        m_builder.CreateBr(end);

        m_builder.SetInsertPoint(bool_false);

        auto rhs_value = rhs.codegen(*this);

        if (!rhs_value.ok()) {
            return Value::poisoned();
        }

        auto value_y =
            cast_or_error(rhs.offset, optional->type, load_rvalue(rhs_value));

        if (!value_y.ok()) {
            return Value::poisoned();
        }

        auto* rhs_pred = m_builder.GetInsertBlock();

        if (rhs_pred->getTerminator()) {
            m_builder.SetInsertPoint(end);
            return Value{.type = optional->type, .value = optional_value};
        }

        m_builder.CreateBr(end);

        m_builder.SetInsertPoint(end);

        auto* phi = m_builder.CreatePHI(optional->type->llvm_type, 2);

        phi->addIncoming(optional_value, bool_true);
        phi->addIncoming(value_y.value, rhs_pred);

        return Value{.type = optional->type, .value = phi};
    }

    auto rhs_value = rhs.codegen(*this);

    if (!rhs_value.ok()) {
        return Value::poisoned();
    }

    return generate_bin_expr(
        OffsetValue<const Value&>{.value = lhs_value, .offset = lhs.offset},
        OffsetValue<const Value&>{.value = rhs_value, .offset = rhs.offset},
        oper);
}

Value Codegen::generate_bin_expr(
    OffsetValue<const Value&> lhs, OffsetValue<const Value&> rhs,
    OffsetValue<frontend::Token::Type> oper) {
    using enum frontend::Token::Type;

    auto* lhs_base_type = unwrap_type(lhs.value.type);
    auto* rhs_base_type = unwrap_type(rhs.value.type);

    if (oper.value == EqualEqual || oper.value == BangEqual) {
        Value value = Value::poisoned();

        if (is<types::Optional>(lhs_base_type) &&
            is<types::Null>(rhs_base_type)) {
            value = lhs.value;
        } else if (
            is<types::Optional>(rhs_base_type) &&
            is<types::Null>(lhs_base_type)) {
            value = rhs.value;
        }

        if (value.ok()) {
            auto* val = get_optional_bool(value);

            if (oper.value == EqualEqual) {
                val = m_builder.CreateNot(val);
            }

            return Value{
                .type = m_primitive_types["bool"].get(),
                .value = from_condition(val)};
        }
    }

    auto lhs_value = load_rvalue(lhs.value);
    auto rhs_value = load_rvalue(rhs.value);

    auto* value_base_type = lhs_base_type;
    auto* value_type = lhs.value.type;

    auto value_x = lhs_value;
    auto value_y = cast(lhs_base_type, rhs_value);

    if (!value_y.ok()) {
        value_x = cast_or_error(rhs.offset, rhs_base_type, lhs_value);

        if (!value_x.ok()) {
            return Value::poisoned();
        }

        value_y = rhs_value;
        value_base_type = rhs_base_type;
        value_type = rhs.value.type;
    }

    switch (oper.value) {
    case Plus:
    case Minus:
    case Star:
    case Slash:
    case Less:
    case Greater:
    case GreaterEqual:
    case LessEqual: {
        if (!value_base_type->is_sint() && !value_base_type->is_uint() &&
            !value_base_type->is_float()) {
            error(lhs.offset, "type mismatch");
            return Value::poisoned();
        }

        break;
    }
    case Percent:
    case LessLess:
    case GreaterGreater:
        if (!value_base_type->is_sint() && !value_base_type->is_uint()) {
            error(lhs.offset, "type mismatch");
            return Value::poisoned();
        }

        break;
    case And:
    case Or:
    case Xor:
        if (!value_base_type->is_sint() && !value_base_type->is_uint() &&
            !is<types::Enum>(value_base_type)) {
            error(lhs.offset, "type mismatch");
            return Value::poisoned();
        }

        break;
    default:
        break;
    };

    switch (oper.value) {
    case Plus:
        return Value{
            .type = value_type,
            .value = value_base_type->is_float()
                         ? m_builder.CreateFAdd(value_x.value, value_y.value)
                         : m_builder.CreateAdd(value_x.value, value_y.value)};
    case Minus:
        return Value{
            .type = value_type,
            .value = value_base_type->is_float()
                         ? m_builder.CreateFSub(value_x.value, value_y.value)
                         : m_builder.CreateSub(value_x.value, value_y.value)};
    case Star:
        return Value{
            .type = value_type,
            .value = value_base_type->is_float()
                         ? m_builder.CreateFMul(value_x.value, value_y.value)
                         : m_builder.CreateMul(value_x.value, value_y.value)};
    case Slash:
        if (value_base_type->is_float()) {
            return Value{
                .type = value_type,
                .value = m_builder.CreateFDiv(value_x.value, value_y.value)};
        }

        return Value{
            .type = value_type,
            .value = value_base_type->is_sint()
                         ? m_builder.CreateSDiv(value_x.value, value_y.value)
                         : m_builder.CreateUDiv(value_x.value, value_y.value)};
    case Percent:
        return Value{
            .type = value_type,
            .value = value_base_type->is_sint()
                         ? m_builder.CreateSRem(value_x.value, value_y.value)
                         : m_builder.CreateURem(value_x.value, value_y.value)};
    case And:
        return Value{
            .type = value_type,
            .value = m_builder.CreateAnd(value_x.value, value_y.value)};
    case Or:
        return Value{
            .type = value_type,
            .value = m_builder.CreateOr(value_x.value, value_y.value)};
    case Xor:
        return Value{
            .type = value_type,
            .value = m_builder.CreateXor(value_x.value, value_y.value)};
    case LessLess:
        return Value{
            .type = value_type,
            .value = m_builder.CreateShl(value_x.value, value_y.value)};
    case GreaterGreater:
        return Value{
            .type = value_type,
            .value = value_base_type->is_sint()
                         ? m_builder.CreateAShr(value_x.value, value_y.value)
                         : m_builder.CreateLShr(value_x.value, value_y.value)};
    case Less:
        if (value_base_type->is_float()) {
            return Value{
                .type = m_primitive_types["bool"].get(),
                .value = from_condition(
                    m_builder.CreateFCmpOLT(value_x.value, value_y.value))};
        }

        return Value{
            .type = m_primitive_types["bool"].get(),
            .value = from_condition(
                value_base_type->is_sint()
                    ? m_builder.CreateICmpSLT(value_x.value, value_y.value)
                    : m_builder.CreateICmpULT(value_x.value, value_y.value))};
    case Greater:
        if (value_base_type->is_float()) {
            return Value{
                .type = m_primitive_types["bool"].get(),
                .value = from_condition(
                    m_builder.CreateFCmpOGT(value_x.value, value_y.value))};
        }

        return Value{
            .type = m_primitive_types["bool"].get(),
            .value = from_condition(
                value_base_type->is_sint()
                    ? m_builder.CreateICmpSGT(value_x.value, value_y.value)
                    : m_builder.CreateICmpUGT(value_x.value, value_y.value))};
    case EqualEqual:
        return Value{
            .type = m_primitive_types["bool"].get(),
            .value = from_condition(
                value_base_type->is_float()
                    ? m_builder.CreateFCmpOEQ(value_x.value, value_y.value)
                    : m_builder.CreateICmpEQ(value_x.value, value_y.value))};
    case BangEqual:
        return Value{
            .type = m_primitive_types["bool"].get(),
            .value = from_condition(
                value_base_type->is_float()
                    ? m_builder.CreateFCmpUNE(value_x.value, value_y.value)
                    : m_builder.CreateICmpNE(value_x.value, value_y.value))};
    case GreaterEqual:
        if (value_base_type->is_float()) {
            return Value{
                .type = m_primitive_types["bool"].get(),
                .value = from_condition(
                    m_builder.CreateFCmpOGE(value_x.value, value_y.value))};
        }

        return Value{
            .type = m_primitive_types["bool"].get(),
            .value = from_condition(
                value_base_type->is_sint()
                    ? m_builder.CreateICmpSGE(value_x.value, value_y.value)
                    : m_builder.CreateICmpUGE(value_x.value, value_y.value))};
    case LessEqual:
        if (value_base_type->is_float()) {
            return Value{
                .type = m_primitive_types["bool"].get(),
                .value = from_condition(
                    m_builder.CreateFCmpOLE(value_x.value, value_y.value))};
        }

        return Value{
            .type = m_primitive_types["bool"].get(),
            .value = from_condition(
                value_base_type->is_sint()
                    ? m_builder.CreateICmpSLE(value_x.value, value_y.value)
                    : m_builder.CreateICmpULE(value_x.value, value_y.value))};
    default:
        return Value::poisoned();
    }
}

} // namespace cent::backend
