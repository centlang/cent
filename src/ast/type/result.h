#ifndef CENT_AST_RESULT_H
#define CENT_AST_RESULT_H

#include <memory>

#include "ast/node.h"

namespace cent::ast {

struct Result : detail::Type<Result> {
    [[nodiscard]] Result(
        std::size_t offset, std::unique_ptr<ast::Type> success,
        std::unique_ptr<ast::Type> error)
    : Type{offset}, success{std::move(success)}, error{std::move(error)} {}

    std::unique_ptr<ast::Type> success;
    std::unique_ptr<ast::Type> error;
};

} // namespace cent::ast

#endif
