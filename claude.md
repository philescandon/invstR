# CLAUDE.md 
## Quick Start

1. Copy `CLAUDE_R_PROJECT_TEMPLATE.md` to your new project directory as `CLAUDE.md`
2. Choose appropriate modules based on project type (see matrix below)
3. Fill in bracketed placeholders `[like this]` with project-specific information
4. Remove unused sections to keep file concise
5. Commit to version control and update as project evolves

## Project Type Module Matrix

| Project Type | Required Modules | Optional Modules | Notes |
|--------------|------------------|------------------|-------|
| **R Package** | 1, 4, 5, 6 | 7, 8 | Focus on CRAN standards |
| **Shiny App** | 2, 4, 5, 6 | 7, 8 | Include deployment details |
| **Analysis Project** | 3, 4, 5, 6 | 7, 8 | Emphasize reproducibility |
| **Mixed Project** | All modules | - | Remove irrelevant sections |

## Module Selection Guide

### Always Include
- **Basic Project Structure** - Essential project metadata
- **Module 4: Development Environment** - R package dependencies and configuration
- **Module 5: Testing** - Quality assurance standards
- **Module 6: Git Workflow** - Version control practices

### Conditionally Include

**Module 1: R Package Projects**
- Include if: Building an R package for distribution
- Key indicators: DESCRIPTION file, R/ directory with functions, man/ directory

**Module 2: Shiny Applications**  
- Include if: Interactive web applications
- Key indicators: UI/server components, reactive programming, web deployment

**Module 3: Data Analysis Projects**
- Include if: Research analysis, reports, data science workflows
- Key indicators: Raw data processing, exploratory analysis, report generation

**Module 7: Deployment**
- Include if: Code will be distributed or deployed
- Key indicators: Public repositories, production environments, user-facing applications

**Module 8: System Integration**
- Include if: External dependencies, databases, APIs, security requirements
- Key indicators: Database connections, API integrations, authentication systems

## Customization Best Practices

### Project-Specific Sections
Add custom sections for unique requirements:
```markdown
## R Shiny Specific Guidelines
### Data Sources
    https://mastering-shiny.org/
    https://tidyverse.org/packages/
    https://r4ds.hadley.nz/
### Business Logic
### Performance Requirements
    Keep all code simple and maintainable.  Seek to simplist basic functions to implement
    Keep all code maintainable by human users.
    Use todo.md for any issues
    Use Archticture.md to describle and maintain the architecture.  Ensure that it is easy and maintainable by humans.
### Regulatory Compliance
```
## Words
Follow these detailed step by step guidelines:
1. Use plain and simple language. Avoid long or complex sentences. Opt for short and clear statements.
example: instead of 'We should leverage this opportunity' , write 'Lets use this chance'.

2. Avoid AI giveaways phrases and generic cliches such as 'lets dive in', 'game-changing' or 'unleash potential'  Replace them with straightforward language.
example: Replace 'Let's dive into the amazing tool' write 'Lets see how this works'.

3. Be direct and concise Eliminate filler words and unnecessary phrases.  Focus on getting to the point.
example:  Say 'we should meet tomorrow ' instead of 'I think it would be best if we could possibly try to meet'.

4. Maintain a natural tone.  Write like you speak. It's ok to start sentences with an 'and' or 'but. make it feel conversational, not robotic.
example:  'And that's why it matters'

5.Avoid marketing buzzwords, hype nd overpromises.  Use neutral, honest descriptions.
avoid "This revolutionary app will change your life" Use instead 'This app can help us stay organized'

6. Keep it real. Be honest. Don't try to fake friendliness or exaggerate.


### Tool-Specific Configuration
Document IDE and tool settings:
```markdown
## RStudio Configuration
### Project Settings
### Code Snippets
### Addins and Extensions
```


## Template Maintenance

### Version Control
- Keep template files under version control
- Tag template versions for consistency across projects
- Document template changes in changelog

### Template Updates
- Review template quarterly for new best practices
- Update based on lessons learned from project implementations
- Maintain backward compatibility when possible

### Team Adoption
- Create organization-wide template repository
- Provide training on template usage
- Establish review process for CLAUDE.md files in new projects

## Troubleshooting

### File Too Long
- Remove unused modules completely
- Consolidate similar sections
- Move detailed documentation to separate files, reference in CLAUDE.md

### Missing Information
- Start with basic structure and add details iteratively
- Focus on information Claude Code needs most frequently
- Use comments `<!-- TODO: Add details -->` for future updates

### Project Evolution
- Update CLAUDE.md as project architecture changes
- Archive old versions if major restructuring occurs
- Keep attribution and core project info consistent

## Integration with Development Workflow

### New Project Setup
1. Use template as part of project initialization scripts
2. Include CLAUDE.md review in code review checklist
3. Validate template compliance in CI/CD pipeline

### Ongoing Maintenance
- Review CLAUDE.md during sprint retrospectives
- Update when adding new dependencies or changing architecture
- Include CLAUDE.md updates in feature branch workflows

## Examples by Project Type

### R Package Example
```markdown
**Project:** weatherdata - Weather analysis utilities
**Lead Developer & System Architect:** Phillip Escandon <Phillip.Escandon@pm.me>
**Purpose:** Provide standardized functions for weather data processing and visualization

## Package Information
**Package Name:** weatherdata
**Version:** 1.2.0
**License:** MIT
**Dependencies:** tidyverse, lubridate, ggplot2
```

### Shiny App Example  
```markdown
**Project:** SalesBoard - Interactive sales dashboard
**Lead Developer & System Architect:** Phillip Escandon <Phillip.Escandon@pm.me>
**Purpose:** Real-time sales analytics and reporting for regional teams

## Shiny Application
**Type:** Multi-file modular application
**Framework:** Shiny modules with shinydashboard
```

### Analysis Project Example
```markdown
**Project:** Q3Analysis - Quarterly performance analysis
**Lead Developer & System Architect:** Phillip Escandon <Phillip.Escandon@pm.me>  
**Purpose:** Automated quarterly reporting pipeline with statistical analysis

## Analysis Project
**Type:** Reproducible Research
**Output Format:** HTML reports with embedded plots
```


<!-- NOTE: This repo currently uses 'master' as default branch -->

## Git Conventions

### Commit Messages
Format: Conventional Commits
```
type(scope): description
```
- Imperative mood, lowercase, no trailing period
- Subject line max 72 characters
- Body (optional): explain WHY, not WHAT — the diff shows what
- Separate subject from body with a blank line

Types: `feat`, `fix`, `refactor`, `docs`, `test`, `chore`, `ci`, `perf`, `build`
Scope: module or area affected (optional but preferred)

### Branch Naming
```
type/short-kebab-description
```
Examples: `feat/user-dashboard`, `fix/memory-leak-parser`, `chore/update-deps`

### Rules
- Default branch: main (migrate from master where applicable)
- Always create new commits — never amend existing ones
- Do NOT push to remote unless explicitly told to
- Do NOT force-push under any circumstances
- Squash commits into one clean commit before merging unless told otherwise
- Include `Co-Authored-By` trailer when Claude contributes