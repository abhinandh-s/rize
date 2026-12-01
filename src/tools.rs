use rmcp::{
    ErrorData as McpError, RoleServer, model::*, service::RequestContext,
    tool, tool_handler, tool_router,
};
use serde_json::json;

#[derive(Clone)]
pub struct RizeTools;

impl RizeTools {
    pub fn new() -> Self {
        Self
    }
}

#[tool_router]
impl RizeTools {
    #[tool(description = "Return one fictional sample CMA study record.")]
    async fn get_demo_record(&self) -> String {
        "DEMO-001 | Demo Paper 1 | Unit 1: Fundamentals | 10 marks (fictional data)".to_owned()
    }

    #[tool(description = "Simulate a batch operation and send MCP progress notifications.")]
    async fn process_demo_batch(
        &self,
        ctx: RequestContext<RoleServer>,
        Parameters(args): Parameters<super::server::ProgressArgs>,
    ) -> Result<CallToolResult, McpError> {
        let progress_token = ctx
            .meta
            .get("progressToken")
            .cloned()
            .ok_or_else(|| McpError::invalid_params("Client must provide _meta.progressToken", None))?;

        let token = serde_json::from_value::<NumberOrString>(progress_token)
            .map_err(|error| McpError::invalid_params(format!("Invalid progress token: {error}"), None))?;

        let delay = args.delay_ms.unwrap_or(400).min(2_000);
        let records = [
            "Loading demo records",
            "Validating sample entries",
            "Preparing summary",
            "Finalizing batch",
        ];

        for (index, message) in records.iter().enumerate() {
            let progress = ProgressNotificationParam::new(
                ProgressToken(token.clone()),
                (index + 1) as f64,
            )
            .with_total(records.len() as f64)
            .with_message(*message);

            ctx.peer.notify_progress(progress).await.map_err(|error| {
                McpError::internal_error(
                    format!("Could not send progress notification: {error}"),
                    Some(json!({"step": index + 1, "message": message})),
                )
            })?;

            tokio::time::sleep(std::time::Duration::from_millis(delay)).await;
        }

        Ok(CallToolResult::success(vec![ContentBlock::text(
            "Processed 4 fictional demo records successfully.",
        )]))
    }
}

#[tool_handler]
impl rmcp::ServerHandler for RizeTools {
    fn get_info(&self) -> ServerConfig {
        ServerConfig::new(ServerCapabilities::builder().enable_tools().build())
    }
}
