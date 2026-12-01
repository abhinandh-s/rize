use std::sync::Arc;

use rmcp::{
    ErrorData as McpError, RoleServer, ServerHandler,
    handler::server::{
        router::{prompt::PromptRouter, tool::ToolRouter},
        skill_catalog::SkillCatalog,
        wrapper::Parameters,
    },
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
    tool_router: ToolRouter<RizeServer>,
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
    /// Total time available, in minutes (sent as a string by MCP prompt clients).
    pub minutes: String,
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

    #[tool(
        description = "Simulate a small batch and send MCP progress notifications when the client requests them."
    )]
    async fn process_demo_batch(
        &self,
        ctx: RequestContext<RoleServer>,
        Parameters(args): Parameters<ProgressArgs>,
    ) -> Result<CallToolResult, McpError> {
        let progress_token = match ctx.meta.get_key_value("progressToken") {
            Some((_, raw_token)) => Some(
                serde_json::from_value::<NumberOrString>(raw_token.clone()).map_err(|error| {
                    McpError::invalid_params(format!("Invalid progress token: {error}"), None)
                })?,
            ),
            None => None,
        };

        let delay_ms = args.delay_ms.unwrap_or(400).min(2_000);
        let steps = [
            "Loading fictional demo records",
            "Validating sample entries",
            "Preparing the summary",
            "Finalizing the batch",
        ];

        for (index, message) in steps.iter().enumerate() {
            if let Some(token) = &progress_token {
                let notification = ProgressNotificationParam::new(
                    ProgressToken(token.clone()),
                    (index + 1) as f64,
                )
                .with_total(steps.len() as f64)
                .with_message(*message);

                ctx.peer
                    .notify_progress(notification)
                    .await
                    .map_err(|error| {
                        McpError::internal_error(
                            format!("Failed to send progress notification: {error}"),
                            Some(json!({"step": index + 1, "message": message})),
                        )
                    })?;
            }

            tokio::time::sleep(std::time::Duration::from_millis(delay_ms)).await;
        }

        let summary = if progress_token.is_some() {
            "Processed 4 fictional demo steps; progress notifications were sent."
        } else {
            "Processed 4 fictional demo steps. No progressToken was supplied, so this client did not receive progress notifications."
        };

        Ok(CallToolResult::success(vec![ContentBlock::text(summary)]))
    }
}

#[prompt_router]
impl RizeServer {
    #[prompt(
        name = "study_plan",
        description = "Create a simple study plan for a CMA topic."
    )]
    async fn study_plan(
        &self,
        Parameters(args): Parameters<StudyPlanArgs>,
    ) -> Result<GetPromptResult, McpError> {
        if args.topic.trim().is_empty() {
            return Err(McpError::invalid_params("topic must not be empty", None));
        }

        let minutes = args.minutes.parse::<u32>().map_err(|_| {
            McpError::invalid_params("minutes must be a positive whole number", None)
        })?;
        if minutes == 0 {
            return Err(McpError::invalid_params(
                "minutes must be greater than zero",
                None,
            ));
        }

        let learning = minutes / 2;
        Ok(GetPromptResult::new(vec![
            PromptMessage::new_text(
                Role::User,
                format!(
                    "Help me study '{}'. I have {} minutes. Divide the time into understanding, active recall, and practice. Include one exam-style question.",
                    args.topic, minutes
                ),
            ),
            PromptMessage::new_text(
                Role::Assistant,
                format!(
                    "Suggested structure: about {learning} minutes for understanding, then use the remaining time for active recall and exam practice."
                ),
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
        let mut resources = vec![
            Resource::new("rize://demo/syllabus", "Demo syllabus".to_owned())
                .with_description("A tiny fictional syllabus resource for MCP testing.")
                .with_mime_type("text/markdown"),
        ];
        resources.extend(self.skills.resources());

        Ok(ListResourcesResult {
            resources,
            ..Default::default()
        })
    }

    async fn read_resource(
        &self,
        request: ReadResourceRequestParams,
        _context: RequestContext<RoleServer>,
    ) -> Result<ReadResourceResponse, McpError> {
        if request.uri == "rize://demo/syllabus" {
            let body = "# Rize demo syllabus\n\n- Paper: Demo Paper 1\n- Unit 1: Fundamentals\n- Unit 2: Applications\n- Unit 3: Revision and practice\n\nThis is fictional test data, not official ICMAI material.";
            return Ok(
                ReadResourceResult::new(vec![ResourceContents::text(body, request.uri)]).into(),
            );
        }

        self.skills
            .read_resource(&request.uri)
            .map(Into::into)
            .ok_or_else(|| McpError::resource_not_found(request.uri, None))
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
