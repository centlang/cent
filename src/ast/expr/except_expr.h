#ifndef CENT_AST_EXCEPT_EXPR_H
#define CENT_AST_EXCEPT_EXPR_H

#include <memory>
#include <optional>
#include <utility>

#include "offset_value.h"

#include "ast/node.h"
#include "ast/stmt/block_stmt.h"

namespace cent::ast {

struct ExceptExpr : detail::Expr<ExceptExpr> {
    [[nodiscard]] ExceptExpr(
        std::size_t offset, std::unique_ptr<Expression> value,
        std::optional<OffsetValue<std::string>> name,
        std::unique_ptr<BlockStmt> block)
    : Expr{offset}, value{std::move(value)}, name{std::move(name)},
      block{std::move(block)} {}

    std::unique_ptr<Expression> value;

    std::optional<OffsetValue<std::string>> name;
    std::unique_ptr<BlockStmt> block;
};

} // namespace cent::ast

#endif
