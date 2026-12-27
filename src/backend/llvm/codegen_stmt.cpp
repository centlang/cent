#include <llvm/IR/Constants.h>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/Instructions.h>

#include "ast/stmt/assignment.h"
#include "ast/stmt/block_stmt.h"
#include "ast/stmt/break_stmt.h"
#include "ast/stmt/continue_stmt.h"
#include "ast/stmt/defer_stmt.h"
#include "ast/stmt/for_loop.h"
#include "ast/stmt/if_else.h"
#include "ast/stmt/return_stmt.h"
#include "ast/stmt/switch.h"
#include "ast/stmt/unreachable.h"
#include "ast/stmt/while_loop.h"

#include "backend/llvm/types/union.h"

#include "backend/llvm/codegen.h"

namespace cent::backend {

Value Codegen::generate([[maybe_unused]] const ast::Assignment& stmt) {
    auto var = stmt.variable->codegen(*this);

    if (!var.ok()) {
        return Value::poisoned();
    }

    var = load_lvalue(var);

    auto value = stmt.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto without_equal = [](frontend::Token::Type type) {
        using enum frontend::Token::Type;

        switch (type) {
        case PlusEqual:
            return Plus;
        case MinusEqual:
            return Minus;
        case StarEqual:
            return Star;
        case SlashEqual:
            return Slash;
        case PercentEqual:
            return Percent;
        case AndEqual:
            return And;
        case OrEqual:
            return Or;
        case XorEqual:
            return Xor;
        case LessLessEqual:
            return LessLess;
        case GreaterGreaterEqual:
            return GreaterGreater;
        default:
            return Eof;
        }
    };

    if (stmt.oper.value != frontend::Token::Type::Equal) {
        value = generate_bin_expr(
            OffsetValue<const Value&>{
                .value = var, .offset = stmt.variable->offset},
            OffsetValue<const Value&>{
                .value = value, .offset = stmt.value->offset},
            OffsetValue{
                .value = without_equal(stmt.oper.value),
                .offset = stmt.oper.offset});

        if (!value.ok()) {
            return Value::poisoned();
        }
    }

    if (var.ptr_depth < 1) {
        error(stmt.variable->offset, "cannot assign to an rvalue");
        return Value::poisoned();
    }

    if (!var.is_mutable) {
        error(stmt.value->offset, "cannot assign to an immutable value");
        return Value::poisoned();
    }

    auto val = cast_or_error(stmt.value->offset, var.type, value);

    if (val.ok()) {
        create_store(val, var.value);
    }

    return Value::poisoned();
}

void Codegen::push_defer_scope() { m_defer_scopes.emplace_back(); }

void Codegen::pop_defer_scope() {
    auto scope = std::move(m_defer_scopes.back());
    m_defer_scopes.pop_back();

    for (std::size_t i = scope.size(); i > 0; --i) {
        scope[i - 1]->codegen(*this);
    }
}

void Codegen::consume_deferred(std::size_t depth) {
    for (std::size_t i = m_defer_scopes.size(); i-- > depth;) {
        auto scope = std::move(m_defer_scopes[i]);

        for (std::size_t j = scope.size(); j > 0; --j) {
            scope[j - 1]->codegen(*this);
        }
    }
}

Value Codegen::generate([[maybe_unused]] const ast::DeferStmt& stmt) {
    m_defer_scopes.back().push_back(stmt.stmt.get());
    return Value::poisoned();
}

Value Codegen::generate(const ast::BlockStmt& stmt) {
    push_defer_scope();

    auto current_names = m_current_scope->names;
    auto current_types = m_current_scope->types;

    for (const auto& statement : stmt.body) {
        statement->codegen(*this);
    }

    pop_defer_scope();

    m_current_scope->names = std::move(current_names);
    m_current_scope->types = std::move(current_types);

    return Value::poisoned();
}

Value Codegen::generate(const ast::IfElse& stmt) {
    auto condition = stmt.condition->codegen(*this);

    if (!condition.ok()) {
        return Value::poisoned();
    }

    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* if_block = llvm::BasicBlock::Create(m_context, "", function);

    if (!stmt.else_block) {
        auto* end = llvm::BasicBlock::Create(m_context, "", function);

        m_builder.CreateCondBr(
            to_condition(load_rvalue(condition).value), if_block, end);

        m_builder.SetInsertPoint(if_block);
        stmt.if_block->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateBr(end);
        }

        m_builder.SetInsertPoint(end);

        return Value::poisoned();
    }

    auto* else_block = llvm::BasicBlock::Create(m_context, "", function);
    m_builder.CreateCondBr(
        to_condition(load_rvalue(condition).value), if_block, else_block);

    m_builder.SetInsertPoint(if_block);
    stmt.if_block->codegen(*this);

    llvm::BasicBlock* end = nullptr;

    if (!m_builder.GetInsertBlock()->getTerminator()) {
        end = llvm::BasicBlock::Create(m_context, "", function);
        m_builder.CreateBr(end);
    }

    m_builder.SetInsertPoint(else_block);
    stmt.else_block->codegen(*this);

    if (m_builder.GetInsertBlock()->getTerminator()) {
        if (end) {
            m_builder.SetInsertPoint(end);
        }

        return Value::poisoned();
    }

    if (!end) {
        end = llvm::BasicBlock::Create(m_context, "", function);
    }

    m_builder.CreateBr(end);
    m_builder.SetInsertPoint(end);

    return Value::poisoned();
}

Value Codegen::generate(const ast::Switch& stmt) {
    auto value = stmt.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    if (auto* union_type = dyn_cast<types::Union>(value.type)) {
        if (!union_type->tag_type) {
            error(stmt.value->offset, "switch on an untagged union");
            return Value::poisoned();
        }

        auto* tag_member = load_struct_member(
            union_type->tag_type->llvm_type, value, union_member_tag);

        value = {.type = union_type->tag_type, .value = tag_member};
    } else {
        value = load_rvalue(value);
    }

    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* end = llvm::BasicBlock::Create(m_context, "", function);

    auto* else_block = stmt.else_block
                           ? llvm::BasicBlock::Create(m_context, "", function)
                           : nullptr;

    auto* switch_inst = m_builder.CreateSwitch(
        value.value, else_block ? else_block : end,
        static_cast<std::uint32_t>(stmt.cases.size()));

    bool all_terminate = stmt.else_block != nullptr;

    for (const auto& case_stmt : stmt.cases) {
        auto* block = llvm::BasicBlock::Create(m_context, "", function);

        m_builder.SetInsertPoint(block);
        case_stmt.block->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateBr(end);
            all_terminate = false;
        }

        for (const auto& case_value : case_stmt.values) {
            auto case_val = case_value->codegen(*this);

            if (!case_val.ok()) {
                continue;
            }

            auto val = cast_or_error(stmt.offset, value.type, case_val);

            if (!val.ok()) {
                return Value::poisoned();
            }

            if (auto* constant = llvm::dyn_cast<llvm::ConstantInt>(val.value)) {
                switch_inst->addCase(constant, block);
                continue;
            }

            error(case_value->offset, "not a constant");
        }
    }

    if (stmt.else_block) {
        m_builder.SetInsertPoint(else_block);
        stmt.else_block->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateBr(end);
            all_terminate = false;
        }
    }

    if (!all_terminate) {
        m_builder.SetInsertPoint(end);
    } else {
        end->eraseFromParent();
    }

    return Value::poisoned();
}

Value Codegen::generate(const ast::ReturnStmt& stmt) {
    auto* function = m_builder.GetInsertBlock()->getParent();

    if (!stmt.value) {
        if (!is<types::Void>(m_current_function->return_type)) {
            error(stmt.offset, "type mismatch");
            return Value::poisoned();
        }

        consume_deferred();

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateRetVoid();
        }

        return Value::poisoned();
    }

    auto value = stmt.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto val =
        cast_or_error(stmt.offset, m_current_function->return_type, value);

    if (!val.ok()) {
        return Value::poisoned();
    }

    consume_deferred();

    if (m_builder.GetInsertBlock()->getTerminator()) {
        return Value::poisoned();
    }

    if (!val.value) {
        m_builder.CreateRetVoid();
        return Value::poisoned();
    }

    if (m_current_function->sret) {
        create_store(val, function->getArg(0));
        m_builder.CreateRetVoid();

        return Value::poisoned();
    }

    val = load_lvalue(val);

    auto* return_type = function->getReturnType();

    if (val.ptr_depth == 1) {
        m_builder.CreateRet(m_builder.CreateLoad(return_type, val.value));
        return Value::poisoned();
    }

    if (return_type == val.type->llvm_type) {
        m_builder.CreateRet(val.value);
        return Value::poisoned();
    }

    auto* result = create_alloca(return_type);

    m_builder.CreateStore(val.value, result);
    m_builder.CreateRet(m_builder.CreateLoad(return_type, result));

    return Value::poisoned();
}

Value Codegen::generate(const ast::WhileLoop& stmt) {
    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* loop_continue = m_loop_continue;
    auto* loop_end = m_loop_end;
    auto loop_defer_depth = m_loop_defer_depth;

    m_loop_defer_depth = m_defer_scopes.size();
    m_loop_continue = llvm::BasicBlock::Create(m_context, "", function);
    m_loop_end = llvm::BasicBlock::Create(m_context, "", function);

    auto* loop_body = llvm::BasicBlock::Create(m_context, "", function);

    m_builder.CreateBr(m_loop_continue);
    m_builder.SetInsertPoint(m_loop_continue);

    auto condition = stmt.condition->codegen(*this);

    if (!condition.ok()) {
        return Value::poisoned();
    }

    m_builder.CreateCondBr(
        to_condition(load_rvalue(condition).value), loop_body, m_loop_end);

    m_builder.SetInsertPoint(loop_body);

    stmt.body->codegen(*this);

    if (!m_builder.GetInsertBlock()->getTerminator()) {
        m_builder.CreateBr(m_loop_continue);
    }

    m_builder.SetInsertPoint(m_loop_end);

    m_loop_defer_depth = loop_defer_depth;
    m_loop_continue = loop_continue;
    m_loop_end = loop_end;

    return Value::poisoned();
}

Value Codegen::generate(const ast::ForLoop& stmt) {
    auto value = stmt.value->codegen(*this);

    if (!value.ok()) {
        return Value::poisoned();
    }

    auto* function = m_builder.GetInsertBlock()->getParent();

    auto* loop_continue = m_loop_continue;
    auto* loop_end = m_loop_end;
    auto loop_defer_depth = m_loop_defer_depth;

    auto* loop_body = llvm::BasicBlock::Create(m_context, "", function);

    m_loop_defer_depth = m_defer_scopes.size();
    m_loop_continue = llvm::BasicBlock::Create(m_context, "", function);
    m_loop_end = llvm::BasicBlock::Create(m_context, "", function);

    auto* value_type = unwrap_type(value.type);

    if (auto* type = dyn_cast<types::Slice>(value_type)) {
        if (stmt.is_mutable && !type->is_mutable) {
            error(stmt.value->offset, "slice is not mutable");
            return Value::poisoned();
        }

        auto* usize_null = llvm::ConstantInt::get(m_size, 0);

        auto* index = create_alloca(m_size);
        m_builder.CreateStore(usize_null, index);

        auto* length = load_struct_member(m_size, value, slice_member_len);

        m_builder.CreateCondBr(
            m_builder.CreateICmpULT(usize_null, length), loop_body, m_loop_end);

        m_builder.SetInsertPoint(loop_body);

        auto current_names = m_current_scope->names;
        auto current_types = m_current_scope->types;

        auto* ptr_value = load_struct_member(
            llvm::PointerType::getUnqual(m_context), value, slice_member_ptr);

        auto* index_value = m_builder.CreateLoad(m_size, index);

        m_current_scope->names[stmt.name.value] = {
            .element =
                {.type = type->type,
                 .value = m_builder.CreateGEP(
                     type->type->llvm_type, ptr_value, index_value),
                 .ptr_depth = 1,
                 .is_mutable = stmt.is_mutable},
            .unit = m_current_unit};

        stmt.body->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateBr(m_loop_continue);
        }

        m_current_scope->names = std::move(current_names);
        m_current_scope->types = std::move(current_types);

        m_builder.SetInsertPoint(m_loop_continue);

        auto* incremented =
            m_builder.CreateAdd(index_value, llvm::ConstantInt::get(m_size, 1));

        m_builder.CreateStore(incremented, index);

        m_builder.CreateCondBr(
            m_builder.CreateICmpULT(incremented, length), loop_body,
            m_loop_end);

        m_builder.SetInsertPoint(m_loop_end);

        m_loop_defer_depth = loop_defer_depth;
        m_loop_continue = loop_continue;
        m_loop_end = loop_end;

        return Value::poisoned();
    }

    if (auto* type = dyn_cast<types::Array>(value_type)) {
        if (stmt.is_mutable && !value.is_mutable) {
            error(stmt.value->offset, "array is not mutable");
            return Value::poisoned();
        }

        value = materialize(value);

        if (!value.ok()) {
            return Value::poisoned();
        }

        auto* usize_null = llvm::ConstantInt::get(m_size, 0);

        auto* index = create_alloca(m_size);
        m_builder.CreateStore(usize_null, index);

        auto* length = llvm::ConstantInt::get(m_size, type->size);

        m_builder.CreateCondBr(
            m_builder.CreateICmpULT(usize_null, length), loop_body, m_loop_end);

        m_builder.SetInsertPoint(loop_body);

        auto current_names = m_current_scope->names;
        auto current_types = m_current_scope->types;

        auto* index_value = m_builder.CreateLoad(m_size, index);

        m_current_scope->names[stmt.name.value] = {
            .element =
                {.type = type->type,
                 .value = m_builder.CreateGEP(
                     type->type->llvm_type, value.value, index_value),
                 .ptr_depth = 1,
                 .is_mutable = stmt.is_mutable},
            .unit = m_current_unit};

        stmt.body->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateBr(m_loop_continue);
        }

        m_current_scope->names = std::move(current_names);
        m_current_scope->types = std::move(current_types);

        m_builder.SetInsertPoint(m_loop_continue);

        auto* incremented =
            m_builder.CreateAdd(index_value, llvm::ConstantInt::get(m_size, 1));

        m_builder.CreateStore(incremented, index);

        m_builder.CreateCondBr(
            m_builder.CreateICmpULT(incremented, length), loop_body,
            m_loop_end);

        m_builder.SetInsertPoint(m_loop_end);

        m_loop_defer_depth = loop_defer_depth;
        m_loop_continue = loop_continue;
        m_loop_end = loop_end;

        return Value::poisoned();
    }

    if (auto* type = dyn_cast<types::VarLenArray>(value_type)) {
        if (stmt.is_mutable && !value.is_mutable) {
            error(stmt.value->offset, "array is not mutable");
            return Value::poisoned();
        }

        auto* usize_null = llvm::ConstantInt::get(m_size, 0);

        auto* index = create_alloca(m_size);
        m_builder.CreateStore(usize_null, index);

        m_builder.CreateCondBr(
            m_builder.CreateICmpULT(usize_null, type->size), loop_body,
            m_loop_end);

        m_builder.SetInsertPoint(loop_body);

        auto current_names = m_current_scope->names;
        auto current_types = m_current_scope->types;

        auto* index_value = m_builder.CreateLoad(m_size, index);

        m_current_scope->names[stmt.name.value] = {
            .element =
                {.type = type->type,
                 .value = m_builder.CreateGEP(
                     type->type->llvm_type, value.value, index_value),
                 .ptr_depth = 1,
                 .is_mutable = stmt.is_mutable},
            .unit = m_current_unit};

        stmt.body->codegen(*this);

        if (!m_builder.GetInsertBlock()->getTerminator()) {
            m_builder.CreateBr(m_loop_continue);
        }

        m_current_scope->names = std::move(current_names);
        m_current_scope->types = std::move(current_types);

        m_builder.SetInsertPoint(m_loop_continue);

        auto* incremented =
            m_builder.CreateAdd(index_value, llvm::ConstantInt::get(m_size, 1));

        m_builder.CreateStore(incremented, index);

        m_builder.CreateCondBr(
            m_builder.CreateICmpULT(incremented, type->size), loop_body,
            m_loop_end);

        m_builder.SetInsertPoint(m_loop_end);

        m_loop_defer_depth = loop_defer_depth;
        m_loop_continue = loop_continue;
        m_loop_end = loop_end;

        return Value::poisoned();
    }

    auto* type = dyn_cast<types::Range>(value_type);

    if (!type) {
        error(stmt.value->offset, "not iterable");
        return Value::poisoned();
    }

    if (stmt.is_mutable) {
        error(stmt.value->offset, "ranges are not mutable");
        return Value::poisoned();
    }

    auto* llvm_contained_type = type->type->llvm_type;

    llvm::Value* begin =
        load_struct_member(llvm_contained_type, value, range_member_begin);

    llvm::Value* end =
        load_struct_member(llvm_contained_type, value, range_member_end);

    if (!type->type->is_sint() && !type->type->is_uint()) {
        error(stmt.value->offset, "type mismatch");
        return Value::poisoned();
    }

    auto* variable = create_alloca(type->type);
    m_builder.CreateStore(begin, variable);

    auto create_compare = [&](llvm::Value* begin, llvm::Value* end) {
        if (type->inclusive) {
            return type->type->is_sint() ? m_builder.CreateICmpSLE(begin, end)
                                         : m_builder.CreateICmpULE(begin, end);
        }

        return type->type->is_sint() ? m_builder.CreateICmpSLT(begin, end)
                                     : m_builder.CreateICmpULT(begin, end);
    };

    m_builder.CreateCondBr(create_compare(begin, end), loop_body, m_loop_end);

    m_builder.SetInsertPoint(loop_body);

    auto current_names = m_current_scope->names;
    auto current_types = m_current_scope->types;

    m_current_scope->names[stmt.name.value] = {
        .element = {.type = type->type, .value = variable, .ptr_depth = 1},
        .unit = m_current_unit};

    stmt.body->codegen(*this);

    if (!m_builder.GetInsertBlock()->getTerminator()) {
        m_builder.CreateBr(m_loop_continue);
    }

    m_current_scope->names = std::move(current_names);
    m_current_scope->types = std::move(current_types);

    m_builder.SetInsertPoint(m_loop_continue);

    auto* incremented = m_builder.CreateAdd(
        m_builder.CreateLoad(llvm_contained_type, variable),
        llvm::ConstantInt::get(llvm_contained_type, 1));

    m_builder.CreateStore(incremented, variable);

    m_builder.CreateCondBr(
        create_compare(incremented, end), loop_body, m_loop_end);

    m_builder.SetInsertPoint(m_loop_end);

    m_loop_defer_depth = loop_defer_depth;
    m_loop_continue = loop_continue;
    m_loop_end = loop_end;

    return Value::poisoned();
}

Value Codegen::generate(const ast::BreakStmt& stmt) {
    if (!m_loop_end) {
        error(stmt.offset, "`break` not in loop");

        return Value::poisoned();
    }

    consume_deferred(m_loop_defer_depth);
    m_builder.CreateBr(m_loop_end);

    return Value::poisoned();
}

Value Codegen::generate(const ast::ContinueStmt& stmt) {
    if (!m_loop_continue) {
        error(stmt.offset, "`continue` not in loop");

        return Value::poisoned();
    }

    consume_deferred(m_loop_defer_depth);
    m_builder.CreateBr(m_loop_continue);

    return Value::poisoned();
}

Value Codegen::generate([[maybe_unused]] const ast::Unreachable& stmt) {
    if (!m_builder.GetInsertBlock()->getTerminator()) {
        m_builder.CreateUnreachable();
    }

    return Value::poisoned();
}

} // namespace cent::backend
