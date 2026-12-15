# Data sources

These are the dated inputs for the replication. All calculations can run offline from these extracts.

## Models and terms

- Epoch AI, [AI Models](https://epoch.ai/data/ai-models) and [Epoch Capabilities Index](https://epoch.ai/eci), December 12, 2026. Adapted under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The model frame retains the denominator for Table A1. The paper selects language and multimodal releases, groups publishers and reviews access, dates and license terms. The original score snapshot is unchanged.
- The organization lookup combines source classifications with the paper’s publisher aliases. The review files preserve dated evidence, Hub decisions, and licensing judgments. The date file retains three hosted-service records and 58 municipal checks, of which 26 changed dates. Training code and expert counts come from the retained Chinese sample. Two of 84 license cases remain unresolved. The [Qwen collections](https://huggingface.co/Qwen/collections) were checked on December 14, 2026.
- [OpenRouter Models API](https://openrouter.ai/api/v1/models), December 11, 2026. The price file retains all 354 standard listings, including zeros and invalid quotes, for duplicate screening before restricting to positive prices. The separate November spending comparison uses [State of AI 2026](https://openrouter.ai/state-of-ai/2026), Figure IV.8, chart II.6 in the [report data](https://openrouter.ai/state-of-ai-2026.json).

## Use and reuse

- **OECD (2026), [OpenRouter data](https://oecd.ai/en/openrouter-data), OpenRouter (accessed December 11, 2026).** Retain this credit in downstream use. See [OECD terms, section 3](https://www.oecd.org/en/about/terms-conditions.html) and [table metadata](https://observatory.oecdai.org/api/v1/indicators/get-table-metadata/o2__openrouter/tokens_and_costs). The project grouped reported calls by month, requester location, developer country and weight access. The host breakdown is a second view of Chinese model traffic. Adding it to the first would double-count calls. Monthly totals from an ungrouped query check all 19 months from January 2025 through July 2026. Token columns use millions and upstream costs use US dollars.
- Caleb Fahlgren, [Hub Stats snapshot](https://huggingface.co/datasets/cfahlgren1/hub-stats/tree/d7ee08c6953f9b92a2928a572a04bbd82e27af88), December 11, 2026. The source metadata report [Apache 2.0](https://www.apache.org/licenses/LICENSE-2.0). The project selected public single-parent fine-tuning links to eight model families and added classifications. Of 150 nonempty publisher names in the initial study roster, 113 had a unique nonmissing country. Excluding 39 mainland Chinese accounts and two apparent mirrors left [72 eligible accounts](hub_roster.csv). Of these, 37 contributed 242 links.
- The seven [model card checks](card_checks.csv) record revision IDs and hashes. [Configuration records](config_screen.csv) cover 126 candidates among 210 public releases. No models or weights are distributed.

## Government records

- The 14 filing links and four selected notices carry their own source URLs. The [filing register](https://www.cac.gov.cn/2024-04/02/c_1713729983803145.htm) documents a regulatory relationship. Release histories, posting dates and independent dated evidence are separate inputs.
- Shenzhen Bureau of Industry and Information Technology, [proposed awards](https://www.sz.gov.cn/cn/xxgk/zfxxgj/tzgg/content/post_12535377.html), December 5, 2025. The build extracts the four software projects from [worksheet 1](https://www.sz.gov.cn/attachment/1/1657/1657424/12535377.xls), rows 13–16, and converts amounts in ten thousands of yuan to yuan. A separate manual review records uncertainty about model links. These proposals do not establish payments.

## Optional source checks

The default run verifies frozen inputs. To compare external sources, run `python3 code/collect_usage.py --fetch NEW_DIRECTORY` or `python3 code/collect_edges.py --cards`. To repeat the Hub selection, `python3 code/collect_edges.py --fetch NEW_FILE.parquet` also needs DuckDB and about 2 GB of disk. Live sources may change. Third-party data retain their own terms.
