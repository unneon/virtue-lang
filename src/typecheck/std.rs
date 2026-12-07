use crate::ast;
use crate::codegen::Target;
use crate::parser::parse;
use crate::vir::Type;
use std::sync::LazyLock;

static STD_LINUX_SYSCALL: LazyLock<ast::Module<'static>> = LazyLock::new(|| {
    std_module(
        include_str!("std.virtue"),
        include_str!("std_linux_syscall.virtue"),
    )
});

static STD_LINUX_GLIBC: LazyLock<ast::Module<'static>> = LazyLock::new(|| {
    std_module(
        include_str!("std.virtue"),
        include_str!("std_linux_glibc.virtue"),
    )
});

pub const STRING: Type = Type::Struct(0, Vec::new());

pub fn std_ast(target: Target) -> &'static ast::Module<'static> {
    match target {
        Target::X8664LinuxSyscall => &STD_LINUX_SYSCALL,
        Target::X8664LinuxGlibc => &STD_LINUX_GLIBC,
    }
}

fn std_module<'a>(generic: &'a str, platform: &'a str) -> ast::Module<'a> {
    let generic = parse_main_body(generic);
    let platform = parse_main_body(platform);
    let mut statements = generic.statements;
    statements.extend(platform.statements);
    ast::Module { statements }
}

fn parse_main_body<'a>(source: &'a str) -> ast::Module<'a> {
    let module = parse(source).unwrap();
    let ast::Statement::Function(main) = module.statements.into_iter().next().unwrap() else {
        unreachable!()
    };
    ast::Module {
        statements: main.body,
    }
}
