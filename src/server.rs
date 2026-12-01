use rmcp::{
    ErrorData as McpError, RoleServer, ServerHandler,
    handler::server::{prompt::PromptRouter, wrapper::Parameters},
    model::*,
    prompt, prompt_handler, prompt_router,
    schemars::JsonSchema,
    service::RequestContext,
    tool, tool_handler, tool_router,
};
use serde::{Deserialize, Serialize};

#[derive(Clone)]
pub struct RizeServer {
    tool_router: super::tools::RizeTools,
    prompt_router: PromptRouter<RizeServer>,
}

impl RizeServer {
    pub fn new() -> Self {
        Self {
            tool_router: super::tools::RizeTools::new(),
            prompt_router: Self::prompt_router(),
        }
    }
}

#[derive(Debug, Deserialize, Serialize, JsonSchema)]
pub struct StudyPlanArgs {
    /// Topic to study.
    pub topic: String,
    /// Target number of minutes.
    pub minutes: u32,
}

#[prompt_router]
impl RizeServer {
    #[prompt(name = "study_plan", description = "Create a simple study plan for a CMA topic.")]
    async fn study_plan(
        &self,
        Parameters(args): Parameters<StudyPlanArgs>,
    ) -> Result<GetPromptResult, McpError> {
        if args.topic.trim().is_empty() || args.minutes == 0 {
            return Err(McpError::invalid_params("topic and positive minutes are required", None));
        }

        let half = args.minutes / 2;
        Ok(GetPromptResult::new(vec![
            PromptMessage::new_text(
                Role::User,
                format!(
                    "Help me study '{}'. I have {} minutes. Divide the time into learning, recall, and practice. Include one example question.",
                    args.topic, args.minutes
                ),
            ),
            PromptMessage::new_text(
                Role::Assistant,
                format!("Suggested starting point: spend about {half} minutes understanding the topic, then use the remaining time for recall and practice."),
            ),
        ]))
    }
}

#[tool_handler]
#[prompt_handler(router = self.prompt_router)]
impl ServerHandler for RizeServer {
    fn get_info(&self) -> ServerConfig {
        ServerConfig::new(
            ServerCapabilities::builder()
                .enable_tools()
                .enable_resources()
                .enable_prompts()
                .enable_skills_with_directory_read()
                .build(),
        )
        .with_instructions(
            "Rize is a demonstration MCP server for CMA India study material.              It exposes a sample tool, a sample resource, a study prompt, and a sample skill.              The data is fictional and intended only for testing.",
        )
    }

    async fn list_resources(
        &self,
        _request: Option<PaginatedRequestParams>,
        _context: RequestContext<RoleServer>,
    ) -> Result<ListResourcesResult, McpError> {
        Ok(ListResourcesResult::with_all_items(vec![
            RawResource::new("rize://demo/syllabus", "Demo syllabus")
                .with_description("A tiny fictional syllabus resource for MCP testing.")
                .with_mime_type("text/markdown")
                .no_annotation(),
        ]))
    }

    async fn read_resource(
        &self,
        request: ReadResourceRequestParams,
        _context: RequestContext<RoleServer>,
    ) -> Result<ReadResourceResponse, McpError> {
        if request.uri != "rize://demo/syllabus" {
            return Err(McpError::resource_not_found(request.uri, None));
        }

        Ok(ReadResourceResponse::new(vec![ResourceContents::text(
            "# Rize demo syllabus\n\n- Paper: Demo Paper 1\n- Unit 1: Fundamentals\n- Unit 2: Applications\n- Unit 3: Revision and practice\n\nThis is fictional test data, not official ICMAI material.",
            "rize://demo/syllabus",
        )]))
    }
}

#[derive(Debug, Deserialize, Serialize, JsonSchema)]
pub struct ProgressArgs {
    /// Delay in milliseconds between progress events.
    pub delay_ms: Option<u64>,
}
