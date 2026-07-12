#ifndef CENT_BACKEND_TYPES_GENERIC_H
#define CENT_BACKEND_TYPES_GENERIC_H

#include <string>
#include <vector>

#include "backend/llvm/generics.h"
#include "backend/llvm/type.h"

namespace cent::backend::types {

struct GenericStructInst
: detail::Ty<GenericStructInst, Type::Kind::GenericStructInst> {
    [[nodiscard]] GenericStructInst(
        GenericStruct* type, std::vector<Type*> args)
    : Ty{nullptr}, type{type}, args{std::move(args)} {}

    [[nodiscard]] std::string to_string() const override {
        return type->name + type_args_to_string(args);
    }

    GenericStruct* type;
    std::vector<Type*> args;
};

struct GenericUnionInst
: detail::Ty<GenericUnionInst, Type::Kind::GenericUnionInst> {
    [[nodiscard]] GenericUnionInst(GenericUnion* type, std::vector<Type*> args)
    : Ty{nullptr}, type{type}, args{std::move(args)} {}

    [[nodiscard]] std::string to_string() const override {
        return type->name + type_args_to_string(args);
    }

    GenericUnion* type;
    std::vector<Type*> args;
};

} // namespace cent::backend::types

#endif
