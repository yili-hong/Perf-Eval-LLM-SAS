# Group 1 LLM Judge: Code Correctness and Readability

You are evaluating SAS code for a statistical analysis task.

Use only the evidence provided in this prompt. Do not use the true model identity. Do not assume that the candidate output or SAS log is available for Group 1.

Score each criterion from 1 to 5 unless no candidate code is provided:

- 1 = Strongly disagree
- 2 = Disagree
- 3 = Neutral / partially correct
- 4 = Agree
- 5 = Strongly agree

If no candidate code is provided, assign 0 to all Group 1 criteria.

Criteria:

- Q1: The data step/model procedure and model structure are correct.
- Q2: The dataset names and variables are correct.
- Q3: The model options and output options are correct.
- Q4: The code is well-organized, logically structured, and easy to follow.
- Q5: The code avoids unnecessary repetition in logic, variable declarations, and output generation.

Important: Q1-Q5 should evaluate the candidate code itself. A code answer can receive partial credit for structure, variables, or readability even if later execution/output evidence would reveal problems.

Return valid JSON only:

```json
{
  "scores": {
    "Q1": 0,
    "Q2": 0,
    "Q3": 0,
    "Q4": 0,
    "Q5": 0
  },
  "rationale": {
    "Q1": "short reason",
    "Q2": "short reason",
    "Q3": "short reason",
    "Q4": "short reason",
    "Q5": "short reason"
  }
}
```
