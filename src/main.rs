use std::{env, sync::Arc};

use anyhow::Result;
use rmcp::{
    ServiceExt,
    handler::server::skill_catalog::SkillCatalog,
    transport::{
        stdio,
        streamable_http_server::{StreamableHttpService, session::local::LocalSessionManager},
    },
};
use tracing_subscriber::EnvFilter;

mod server;

const HTTP_BIND_ADDRESS: &str = "127.0.0.1:8001";

#[tokio::main]
async fn main() -> Result<()> {
    // MCP owns stdout in stdio mode. Send every diagnostic to stderr.
    tracing_subscriber::fmt()
        .with_env_filter(EnvFilter::from_default_env().add_directive(tracing::Level::INFO.into()))
        .with_writer(std::io::stderr)
        .with_ansi(false)
        .init();

    let mode = env::args()
        .nth(1)
        .or_else(|| env::var("TRANSPORT_MODE").ok())
        .unwrap_or_else(|| "stdio".to_owned());

    match mode.as_str() {
        "stdio" => run_stdio().await,
        "http" | "streamhttp" => run_http().await,
        _ => anyhow::bail!("Usage: rize [stdio|http]"),
    }
}

fn load_skills() -> Result<Arc<SkillCatalog>> {
    let root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("skills");
    Ok(Arc::new(SkillCatalog::from_dir(&root)?))
}

async fn run_stdio() -> Result<()> {
    let service = server::RizeServer::new(load_skills()?)
        .serve(stdio())
        .await
        .inspect_err(|error| tracing::error!(?error, "stdio server error"))?;

    service.waiting().await?;
    Ok(())
}

async fn run_http() -> Result<()> {
    let skills = load_skills()?;
    let service = StreamableHttpService::new(
        move || Ok(server::RizeServer::new(Arc::clone(&skills))),
        LocalSessionManager::default().into(),
        Default::default(),
    );

    let router = axum::Router::new().route_service("/mcp", service);
    let listener = tokio::net::TcpListener::bind(HTTP_BIND_ADDRESS).await?;

    tracing::info!("Rize MCP server listening at http://{HTTP_BIND_ADDRESS}/mcp");
    axum::serve(listener, router)
        .with_graceful_shutdown(async {
            let _ = tokio::signal::ctrl_c().await;
        })
        .await?;

    Ok(())
}
