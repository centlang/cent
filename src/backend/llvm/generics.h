#ifndef CENT_BACKEND_GENERICS_H
#define CENT_BACKEND_GENERICS_H

#include <map>
#include <string>
#include <vector>

#include "backend/llvm/type.h"
#include "backend/llvm/types/enum.h"
#include "backend/llvm/types/type_param.h"

namespace cent::ast {

struct BlockStmt;
struct Expression;

} // namespace cent::ast

namespace cent::backend {

struct Scope;

struct GenericFunction {
    struct Param {
        std::string name;
        Type* type;
        bool is_mutable;
    };

    enum struct FnKind : std::uint8_t { Normal, AsSlice, AsMutSlice, Sizeof };

    std::size_t offset;
    std::string name;

    Type* return_type;

    std::vector<Param> params;
    std::vector<const ast::Expression*> default_args;

    const ast::BlockStmt* block{nullptr};

    std::vector<types::TypeParam*> type_params;
    std::vector<types::TypeParam*> parent_type_params;

    Type* self_type{nullptr};

    FnKind kind{FnKind::Normal};
    bool has_params;

    std::string prefix;

    Scope* scope{nullptr};
    std::string source_file;
};

struct GenericStruct {
    struct Field {
        std::string name;
        Type* type;
    };

    std::string name;
    std::vector<Field> fields;

    std::vector<types::TypeParam*> type_params;

    std::map<std::string_view, GenericFunction> associated_fns;
};

struct GenericUnion {
    struct Field {
        std::string name;
        Type* type;
    };

    std::string name;
    std::vector<Field> fields;

    std::vector<types::TypeParam*> type_params;

    types::Enum* tag_type{nullptr};
    bool implicit{false};

    std::map<std::string_view, GenericFunction> associated_fns;
};

[[nodiscard]] inline std::string
type_args_to_string(const std::vector<Type*>& args) {
    if (args.empty()) {
        return "";
    }

    std::string result = "(<";

    for (std::size_t i = 0; i < args.size(); ++i) {
        if (i > 0) {
            result += ",";
        }

        result += args[i]->to_string();
    }

    return result + ">)";
}

} // namespace cent::backend

#endif
