use super::*;

impl Compiler {
    pub(super) fn import(
        &mut self,
        import: crate::ast::Import,
        prelude: BindingPrelude,
    ) -> UiuaResult {
        // Import module
        let module = self.import_module_from_path(&import.path.value, &import.path.span)?;
        // Bind items
        for (item, public) in import.items() {
            if let Some(bind) = module.names.get_last(item.value.as_str()) {
                self.validate_bind(&item.value, bind, &item.span);
                (self.code_meta.global_references).insert(item.span.clone(), bind.index);
                self.scope.names.insert(
                    item.value.clone(),
                    Bind {
                        index: bind.index,
                        public,
                    },
                );
            } else {
                self.add_error(
                    item.span.clone(),
                    format!("`{}` not found in module", item.value),
                );
            }
        }
        // Bind name
        if let Some(name) = import.name {
            self.ignore_diagnostics(prelude.ignore, |comp| {
                comp.validate_binding_name(&name.value, &name.span);
            });
            let global_index = self.next_bindex;
            self.next_bindex += 1;
            let bind = Bind {
                index: global_index,
                public: import.public,
            };
            let meta = BindingMeta {
                comment: prelude
                    .comment
                    .or_else(|| module.comment.clone())
                    .map(|text| DocComment::from(text.as_str())),
                ..Default::default()
            };
            self.asm.add_binding_at(
                bind,
                BindingKind::Module(module),
                Some(name.span.clone()),
                meta,
            );
            self.add_span(name.span);
            self.scope.add_module_name(name.value.clone(), bind);
        }
        Ok(())
    }
    /// Import a module from a path
    pub(crate) fn import_module_from_path(
        &mut self,
        path_str: &str,
        span: &CodeSpan,
    ) -> UiuaResult<Module> {
        // Resolve path
        let (path, file_kind) = if let Some(mut url) =
            (path_str.trim().strip_prefix("git:").map(Into::into)).or_else(|| {
                (path_str.trim().strip_prefix("gh:")).map(|s| format!("github.com/{}", s.trim()))
            }) {
            // Git import
            if url.contains("branch:") && url.contains("commit:") {
                return Err(self.error(
                    span.clone(),
                    "Cannot specify both branch and commit in git import",
                ));
            }
            while url.contains("  ") {
                url = url.replace("  ", " ");
            }
            if url.contains(": ") {
                url = url.replace(": ", ":");
            }
            let mut parts = url.split_whitespace();
            let mut url = parts
                .next()
                .unwrap_or_default()
                .trim()
                .trim_end_matches(".git")
                .trim_end_matches("/")
                .to_string();
            let mut target = GitTarget::Default;
            let mut subfolder = None;
            for part in parts {
                if let Some(br) = part.strip_prefix("branch:") {
                    target = GitTarget::Branch(br.trim().into());
                } else if let Some(com) = part.strip_prefix("commit:") {
                    target = GitTarget::Branch(com.trim().into());
                } else if subfolder.is_some() {
                    self.add_error(span.clone(), "Cannot specify multiple Git repo subfolders");
                } else {
                    subfolder = Some(part)
                }
            }
            if url.ends_with("/uiua") {
                return Err(self.error(span.clone(), "Cannot import what looks like a Uiua fork"));
            }
            if !(url.starts_with("https://") || url.starts_with("http://")) {
                url = format!("https://{url}");
            }
            (self.code_meta.import_srcs).insert(span.clone(), ImportSrc::Git(url.clone()));
            let path = (self.backend().load_git_module(&url, target, subfolder))
                .map_err(|e| self.error(span.clone(), e))?;
            (path, FileScopeKind::Git)
        } else {
            // Normal import
            let path = self.resolve_import_path(Path::new(path_str));
            self.code_meta
                .import_srcs
                .insert(span.clone(), ImportSrc::File(path.clone()));
            (path, FileScopeKind::Source)
        };
        // println!("Import path: {}", path.display());
        let module = if let Some(module) = (self.asm.bindings.iter())
            .filter_map(|binfo| binfo.kind.as_module())
            .find(|m| m.path.as_ref().is_some_and(|p| p == &path))
        {
            // println!("  {} already imported", path.display());
            module.clone()
        } else {
            // println!("  {} not yet imported", path.display());
            let mode = if self.mode == RunMode::Test {
                RunMode::Normal
            } else {
                self.mode
            };

            #[cfg(target_arch = "wasm32")]
            thread_local! {
                static CACHE: RefCell<HashMap<(PathBuf, RunMode), (Assembly, u64)>> = RefCell::new(HashMap::new());
            }
            #[allow(unused_mut)]
            let mut asm = None;
            #[cfg(target_arch = "wasm32")]
            CACHE.with(|cache| {
                if let Some(a) = cache.borrow().get(&(path.clone(), mode)).cloned() {
                    asm = Some(a);
                }
            });

            let hash_bytes = |bytes: &[u8]| -> u64 {
                let mut hasher = DefaultHasher::default();
                crate::VERSION.hash(&mut hasher);
                mode.hash(&mut hasher);
                bytes.hash(&mut hasher);
                hasher.finish()
            };
            let (asm, ua_hash) = if let Some(asm) = asm {
                asm
            } else {
                let bytes = (self.backend().file_read_all(&path))
                    .or_else(|e| {
                        if path.ends_with(Path::new("example.ua")) {
                            Ok(EXAMPLE_UA.as_bytes().to_vec())
                        } else {
                            Err(e)
                        }
                    })
                    .map_err(|e| self.error(span.clone(), e))?;

                // Hash file and determine cache path
                let ua_hash = hash_bytes(&bytes);
                let cache_subpath = match file_kind {
                    FileScopeKind::Source => {
                        let file = format!("{ua_hash:016x}.uasm");
                        let stem = path.with_extension("");
                        let mut components = stem.components();

                        match components.try_fold(0usize, |n, component| match component {
                            Component::ParentDir => ControlFlow::Continue(n + 1),
                            Component::Prefix(_) | Component::RootDir => ControlFlow::Continue(n),
                            first => ControlFlow::Break((n, first)),
                        }) {
                            ControlFlow::Continue(n) => PathBuf::from(n.to_string()).join(file),
                            ControlFlow::Break((n, first)) => PathBuf::from(n.to_string())
                                .join(first)
                                .join(components.as_path())
                                .join(file),
                        }
                    }
                    FileScopeKind::Git => {
                        let mut p = PathBuf::new();
                        if let Some(author) = path.components().nth_back(2) {
                            p = p.join(author);
                        }
                        if let Some(repo) = path.components().nth_back(1) {
                            p = p.join(repo);
                        }
                        p.join(format!("{ua_hash:016x}.uasm"))
                    }
                };
                let cache_dir = PathBuf::from("uiua-modules/cache");
                let cache_path = cache_dir.join(&cache_subpath);
                // println!("  Cache path: {}", cache_path.display());
                let asm = if let Ok(uasm) = self.backend().file_read_all(&cache_path)
                    && let Ok(asm) = Assembly::from_uasm(&String::from_utf8_lossy(&uasm))
                        .inspect_err(|e| {
                            self.emit_diagnostic(
                                format!("Error loading cached assembly: {e}.\nModule will be recompiled."),
                                DiagnosticKind::Warning,
                                span.clone(),
                            )
                        })
                    && asm.dependencies.iter().all(|(path, hash)| {
                        let Ok(bytes) = self.backend().file_read_all(path) else {
                            return false;
                        };
                        let curr_hash = hash_bytes(&bytes);
                        // println!("    {} same: {}", path.display(), curr_hash == *hash);
                        curr_hash == *hash
                    }) {
                    // println!("  Cache Hit!");
                    asm
                } else {
                    // println!("  Cache Miss!");
                    let input: EcoString = String::from_utf8(bytes)
                        .map_err(|e| self.error(span.clone(), format!("Failed to read file: {e}")))?
                        .into();

                    if self.current_imports.iter().any(|p| p == &path) {
                        return Err(self.error(
                            span.clone(),
                            format!("Cycle detected importing {}", path.to_string_lossy()),
                        ));
                    }

                    let mut sub_comp = Compiler::with_backend(self.backend().clone());
                    sub_comp.current_imports = self.current_imports.clone();
                    sub_comp.mode = mode;
                    sub_comp.in_scope(ScopeKind::File(file_kind), |comp| {
                        comp.load_str_src(&input, &path).map(drop)
                    })?;
                    let uasm = sub_comp.asm.to_uasm();
                    if let Some(parent) = cache_path.parent() {
                        _ = self.backend().make_dir(parent);
                    }
                    if let Err(e) = self.backend().file_write_all(&cache_path, uasm.as_bytes()) {
                        self.emit_diagnostic(
                            format!("Unable to cache import: {e}"),
                            DiagnosticKind::Warning,
                            span.clone(),
                        );
                    }
                    sub_comp.asm
                };
                #[cfg(target_arch = "wasm32")]
                if let FileScopeKind::Git = file_kind {
                    CACHE.with(|cache| {
                        cache
                            .borrow_mut()
                            .insert((path.clone(), mode), (asm.clone(), ua_hash));
                    });
                }
                (asm, ua_hash)
            };
            let mut module = asm.module();
            for bind in module.names.0.values_mut().flatten() {
                bind.index += self.asm.bindings.len();
            }
            self.import_assembly(asm);
            (self.asm.dependencies).push((path.clone(), ua_hash));
            module
        };
        if module.experimental {
            self.experimental_error(span, || {
                format!(
                    "Module `{path_str}` is experimental. \
                    To use it, add `# Experimental!` to the top of this file."
                )
            });
        }
        Ok(Module {
            path: Some(path),
            ..module
        })
    }
    /// Resolve a declared import path relative to the path of the file that is being executed
    pub(crate) fn resolve_import_path(&self, path: &Path) -> PathBuf {
        let mut target = if let Some(parent) = self.current_imports.last().and_then(|p| p.parent())
        {
            parent.join(path)
        } else {
            path.to_path_buf()
        };
        if !target.exists() && target.extension().is_none() {
            target = target.with_extension("ua");
        }
        let base = Path::new(".");
        if let (Ok(canon_target), Ok(canon_base)) = (target.canonicalize(), base.canonicalize()) {
            pathdiff::diff_paths(canon_target, canon_base).unwrap_or(target)
        } else {
            pathdiff::diff_paths(&target, base).unwrap_or(target)
        }
    }
    fn import_assembly(&mut self, mut asm: Assembly) {
        fn offset_indices(
            node: &mut Node,
            span_offset: usize,
            bind_offset: usize,
            func_offset: usize,
        ) {
            // Offset span
            if let Some(span) = node.span_mut() {
                *span += span_offset;
            }
            // Offset bindings and functions
            match node {
                Node::Call(f, _) => f.index += func_offset,
                Node::CallGlobal(index, _)
                | Node::CallMacro { index, .. }
                | Node::BindGlobal { index, .. } => *index += bind_offset,
                _ => {}
            }
            // Recur
            node.sub_nodes_mut()
                .for_each(|n| offset_indices(n, span_offset, bind_offset, func_offset));
        }
        // Offset root and functions
        let span_offset = self.asm.spans.len().saturating_sub(1);
        let func_offset = self.asm.functions.len();
        let bind_offset = self.asm.bindings.len();
        offset_indices(&mut asm.root, span_offset, bind_offset, func_offset);
        for node in asm.functions.make_mut() {
            offset_indices(node, span_offset, bind_offset, func_offset);
        }
        // Offset bindings
        for binfo in asm.bindings.make_mut() {
            match &mut binfo.kind {
                BindingKind::Func(f) => {
                    f.index += func_offset;
                    if let FunctionOrigin::Binding(i) = &mut f.origin {
                        *i += bind_offset;
                    }
                }
                BindingKind::Module(module) => (module.names.0.values_mut().flatten())
                    .for_each(|bind| bind.index += bind_offset),
                BindingKind::CodeMacro(node) => {
                    offset_indices(node, span_offset, bind_offset, func_offset)
                }
                _ => {}
            }
        }
        // Offset and append index macros
        Arc::make_mut(&mut self.asm.index_macros).extend(
            (Arc::unwrap_or_clone(asm.index_macros).into_iter()).map(|(i, mut mac)| {
                for (_, index) in mac.scoped.make_mut() {
                    *index += bind_offset
                }
                (i + bind_offset, mac)
            }),
        );
        // Offset and append code macros
        Arc::make_mut(&mut self.asm.code_macros).extend(
            (Arc::unwrap_or_clone(asm.code_macros).into_iter()).map(|(i, mut mac)| {
                offset_indices(&mut mac.root.node, span_offset, bind_offset, func_offset);
                for bind in &mut Arc::make_mut(&mut mac.names).0.values_mut().flatten() {
                    bind.index += bind_offset;
                }
                (i + bind_offset, mac)
            }),
        );
        // Append everything else
        self.next_bindex += asm.bindings.len();
        self.asm.root.extend(asm.root);
        self.asm.spans.extend(asm.spans.into_iter().skip(1));
        self.asm.functions.extend(asm.functions);
        self.asm.bindings.extend(asm.bindings);
        self.asm.inputs.files.extend(asm.inputs.files);
        self.asm.inputs.macros.extend(asm.inputs.macros);
        self.asm.dependencies.extend(asm.dependencies);
        self.asm.test_assert_count += asm.test_assert_count;
    }
}
