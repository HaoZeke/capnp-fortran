(function registerCapnpFortranTools() {
  if (typeof navigator === "undefined") return;
  const modelContext = navigator.modelContext;
  if (!modelContext || typeof modelContext.registerTool !== "function") return;

  const pages = [
    { slug: "index", title: "Overview", url: "/", markdown: "/index.md" },
    { slug: "install", title: "Install", url: "/install.html", markdown: "/install.md" },
    { slug: "tutorial", title: "Tutorial", url: "/tutorial.html", markdown: "/tutorial.md" },
    { slug: "codegen", title: "Codegen", url: "/codegen.html", markdown: "/codegen.md" },
    { slug: "performance", title: "Performance", url: "/performance.html", markdown: "/performance.md" },
    { slug: "interop", title: "Interop", url: "/interop.html", markdown: "/interop.md" },
    { slug: "rpc", title: "RPC", url: "/rpc.html", markdown: "/rpc.md" },
    { slug: "architecture", title: "Architecture", url: "/architecture.html", markdown: "/architecture.md" },
    { slug: "parity", title: "Parity", url: "/parity.html", markdown: "/parity.md" },
    { slug: "security", title: "Limits", url: "/security.html", markdown: "/security.md" },
    { slug: "reference", title: "Reference", url: "/reference.html", markdown: "/reference.md" },
    { slug: "citing", title: "Citing and badges", url: "/citing.html", markdown: "/citing.md" },
  ];

  const endpoints = {
    index: "/llms.txt",
    fullReference: "/llms-full.txt",
    skill: "/.well-known/agent-skills/capnp-fortran/SKILL.md",
    skillIndex: "/.well-known/agent-skills/index.json",
    apiCatalog: "/.well-known/api-catalog",
    codemeta: "/codemeta.json",
    citationCff: "/CITATION.cff",
  };

  function register(tool) {
    try {
      modelContext.registerTool(tool);
    } catch (_error) {
      return;
    }
  }

  register({
    name: "capnp_fortran_list_pages",
    description: "List capnp-fortran documentation chapters, Markdown mirrors, and machine-readable metadata endpoints.",
    inputSchema: { type: "object", properties: {}, additionalProperties: false },
    annotations: { readOnlyHint: true, idempotentHint: true, openWorldHint: false },
    async execute() {
      return {
        project: "capnp-fortran",
        origin: window.location.origin,
        pages,
        endpoints,
      };
    },
  });

  register({
    name: "capnp_fortran_read_markdown",
    description: "Read a capnp-fortran documentation page as clean Markdown from this site.",
    inputSchema: {
      type: "object",
      properties: {
        slug: {
          type: "string",
          description: "Page slug such as install, tutorial, codegen, rpc, reference, or index.",
        },
      },
      additionalProperties: false,
    },
    annotations: { readOnlyHint: true, idempotentHint: true, openWorldHint: false },
    async execute(args) {
      const slug = typeof args?.slug === "string" ? args.slug.trim().toLowerCase() : "index";
      const match = pages.find((entry) => entry.slug === slug);
      const target = match ? match.markdown : "/llms.txt";
      const response = await fetch(target, { headers: { Accept: "text/markdown" } });
      if (!response.ok) {
        return { error: `HTTP ${response.status}`, url: target };
      }
      return {
        url: new URL(target, window.location.origin).toString(),
        markdown: await response.text(),
      };
    },
  });

  register({
    name: "capnp_fortran_get_citation",
    description: "Fetch verified CITATION.cff and CodeMeta JSON metadata for capnp-fortran.",
    inputSchema: { type: "object", properties: {}, additionalProperties: false },
    annotations: { readOnlyHint: true, idempotentHint: true, openWorldHint: false },
    async execute() {
      const [cffResp, metaResp] = await Promise.all([
        fetch("/CITATION.cff"),
        fetch("/codemeta.json"),
      ]);
      return {
        citationCff: cffResp.ok ? await cffResp.text() : null,
        codemeta: metaResp.ok ? await metaResp.json() : null,
      };
    },
  });
})();
