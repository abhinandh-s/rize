use std::sync::Arc;

use rmcp::{
    ErrorData as McpError, RoleServer, ServerHandler,
    handler::server::{prompt::PromptRouter, skill_catalog::SkillCatalog, wrapper::Parameters},
    model::*,
    prompt, prompt_handler, prompt_router,
    schemars::JsonSchema,
    service::RequestContext,
    tool, tool_handler, tool_router,
};
use serde::{Deserialize, Serialize};
use serde_json::json;

#[derive(Clone)]
pub struct RizeServer {
    skills: Arc<SkillCatalog>,
    tool_router: rmcp::handler::server::router::tool::ToolRouter<RizeServer>,
    prompt_router: PromptRouter<RizeServer>,
}

impl RizeServer {
    pub fn new(skills: Arc<SkillCatalog>) -> Self {
        Self {
            skills,
            tool_router: Self::tool_router(),
            prompt_router: Self::prompt_router(),
        }
    }
}

#[derive(Debug, Deserialize, Serialize, JsonSchema)]
pub struct StudyPlanArgs {
    /// Topic to study.
    pub topic: String,
    /// Total time available, in minutes.
    pub minutes: u32,
}

#[derive(Debug, Deserialize, Serialize, JsonSchema)]
pub struct ProgressArgs {
    /// Delay between progress notifications. Defaults to 400 ms and is capped at 2000 ms.
    pub delay_ms: Option<u64>,
}

#[tool_router]
impl RizeServer {
    #[tool(description = "Return one fictional sample CMA study record.")]
    async fn get_demo_record(&self) -> String {
        "DEMO-001 | Demo Paper 1 | Unit 1: Fundamentals | 10 marks (fictional data)".to_owned()
    }

    #[tool(description = "Simulate a small batch and send MCP progress notifications.")]
    async fn process_demo_batch(
        &self,
        ctx: RequestContext<RoleServer>,
        Parameters(args): Parameters<ProgressArgs>,
    ) -> Result<CallToolResult, McpError> {
        let Some((_, raw_token)) = ctx.meta.get_key_value("progressToken") else {
            return Err(McpError::invalid_params(
                "The client must provide _meta.progressToken to receive progress updates",
                None,
            ));
        };

        let token = serde_json::from_value::<NumberOrString>(raw_token.clone()).map_err(|error| {
            McpError::invalid_params(format!("Invalid progress token: {error}"), None)
        })?;

        let delay_ms = args.delay_ms.unwrap_or(400).min(2_000);
        let steps = [
            "Loading fictional demo records",
            "Validating sample entries",
            "Preparing the summary",
            "Finalizing the batch",
        ];

        for (index, message) in steps.iter().enumerate() {
            let notification = ProgressNotificationParam::new(
                ProgressToken(token.clone()),
                (index + 1) as f64,
            )
            .with_total(steps.len() as f64)
            .with_message(*message);

            ctx.peer.notify_progress(notification).await.map_err(|error| {
                McpError::internal_error(
                    format!("Failed to send progress notification: {error}"),
                    Some(json!({"step": index + 1, "message": message})),
                )
            })?;

            tokio::time::sleep(std::time::Duration::from_millis(delay_ms)).await;
        }

        Ok(CallToolResult::success(vec![ContentBlock::text(
            "Processed 4 fictional demo steps successfully.",
        )]))
    }
}

#[prompt_router]
impl RizeServer {
    #[prompt(name = "study_plan", description = "Create a simple study plan for a CMA topic.")]
    async fn study_plan(
        &self,
        Parameters(args): Parameters<StudyPlanArgs>,
    ) -> Result<GetPromptResult, McpError> {
        if args.topic.trim().is_empty() || args.minutes == 0 {
            return Err(McpError::invalid_params(
                "topic and a positive number of minutes are required",
                None,
            ));
        }

        let learning = args.minutes / 2;
        Ok(GetPromptResult::new(vec![
            PromptMessage::new_text(
                Role::User,
                format!(
                    "Help me study '{}'. I have {} minutes. Divide the time into understanding, active recall, and practice. Include one exam-style question.",
                    args.topic, args.minutes
                ),
            ),
            PromptMessage::new_text(
                Role::Assistant,
                format!("Suggested structure: about {learning} minutes for understanding, then use the remaining time for active recall and exam practice."),
            ),
        ]))
    }
}

#[tool_handler(router = self.tool_router)]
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
            "Rize is a demonstration MCP server for CMA India study workflows.              Its records and syllabus resource are fictional test data, not official ICMAI material.",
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

    async fn list_skills(
        &self,
        _request: Option<PaginatedRequestParams>,
        _context: RequestContext<RoleServer>,
    ) -> Result<ListSkillsResult, McpError> {
        Ok(self.skills.list_skills())
    }

    async fn get_skill(
        &self,
        request: GetSkillRequestParams,
        _context: RequestContext<RoleServer>,
    ) -> Result<GetSkillResult, McpError> {
        self.skills.get_skill(&request.uri)
    }

    async fn read_resource_directory(
        &self,
        request: ReadResourceDirectoryRequestParams,
        _context: RequestContext<RoleServer>,
    ) -> Result<ReadResourceDirectoryResult, McpError> {
        self.skills.read_resource_directory(&request.uri)
    }
}
