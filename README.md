# Evaluating LLMs as Interview Subjects in Software Engineering Research

A study comparing LLM-generated survey responses to human responses from open source contributors, evaluating whether LLMs can serve as substitutes for human participants in empirical software engineering research.

## Research Questions
- **RQ1**: How closely do LLM responses align with real developer responses?
- **RQ2**: What biases and limitations appear when using LLMs as interview participants?
- **RQ3**: How does prompt design affect the realism and consistency of LLM responses?
- **RQ4**: How stable are LLM responses across different temperature settings?

## Data
Human data sourced from the [Pull Request Contributors Analysis Dataset](https://github.com/gousiosg/pullreqs-contributors/tree/icse-2016) (Gousios et al., ICSE 2016).

## Repository Contents
- `analysis.R` / `cross_analysis.R` — statistical analysis scripts (Mann-Whitney U, Chi-squared)
- `claude_survey.ipynb` — LLM survey generation notebook
- `data/` — processed datasets
- `plots/` — individual question distribution plots
- `cross_plots/` — human vs. LLM comparison plots
- `requirements.txt` — Python dependencies

## Team
Hitesh Kumar, Sameeksha Mahesh, Robin Martin, ChienChou Lin — ECS 260, UC Davis
