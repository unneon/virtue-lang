use crate::codegen::Target;
use crate::util::tempfile;
use inkwell::OptimizationLevel;
use inkwell::module::Module;
use inkwell::targets::{
    CodeModel, FileType, InitializationConfig, RelocMode, Target as LlvmTarget, TargetTriple,
};
use std::path::Path;
use std::process::{Command, Stdio};

pub fn compile_ir(ir: &Module, target: Target, output_path: Option<&Path>) -> Result<(), String> {
    let object_file = tempfile();
    ir_to_object(ir, object_file.path(), target);
    match target {
        Target::X8664LinuxSyscall => ld(object_file.path(), output_path)?,
        Target::X8664LinuxGlibc => cc(object_file.path(), output_path)?,
    }
    Ok(())
}

fn ir_to_object(ir: &Module, object_path: &Path, target: Target) {
    LlvmTarget::initialize_x86(&InitializationConfig::default());
    let llvm_target = LlvmTarget::from_name("x86-64").unwrap();
    let (reloc_mode, code_model) = match target {
        Target::X8664LinuxSyscall => (RelocMode::Default, CodeModel::Default),
        Target::X8664LinuxGlibc => (RelocMode::PIC, CodeModel::Small),
    };
    let target_machine = llvm_target
        .create_target_machine(
            &TargetTriple::create("x86_64"),
            "",
            "",
            OptimizationLevel::Default,
            reloc_mode,
            code_model,
        )
        .unwrap();
    target_machine
        .write_to_file(ir, FileType::Object, object_path)
        .unwrap();
}

fn ld(object_path: &Path, output_path: Option<&Path>) -> Result<(), String> {
    let mut command = Command::new("ld");
    command.arg(object_path);
    if let Some(output_path) = output_path {
        command.arg("-o").arg(output_path);
    }
    command.stderr(Stdio::piped());

    let output = command.output().unwrap();
    if !output.status.success() {
        return Err(String::from_utf8(output.stderr).unwrap());
    }
    Ok(())
}

fn cc(object_path: &Path, output_path: Option<&Path>) -> Result<(), String> {
    let mut command = Command::new("cc");
    command.arg(object_path);
    if let Some(output_path) = output_path {
        command.arg("-o").arg(output_path);
    }
    command.stderr(Stdio::piped());

    let output = command.output().unwrap();
    if !output.status.success() {
        return Err(String::from_utf8(output.stderr).unwrap());
    }
    Ok(())
}
