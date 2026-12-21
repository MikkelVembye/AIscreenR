# Using OpenAI’s GPT API models for Title and Abstract Screening in Systematic Reviews

> **Important note**
>
> Title and abstract screening with GPT API models is task-dependent. We
> recommend starting with `gpt-6-luna`, the default model in AIscreenR,
> and evaluating its performance against human screening decisions on a
> representative test dataset before conducting the full screening.
> GPT-4 and GPT-3.5 models are no longer supported by the package. See
> [Vembye, Christensen, Mølgaard, &
> Schytt](https://psycnet.apa.org/record/2026-37236-001)
> ([2025](#ref-vembye_generative_2025)) for guidance on how and when GPT
> models can be used for title and abstract screening. The [historical
> model
> comparison](https://mikkelvembye.github.io/AIscreenR/articles/comparing-reasoning-models.html)
> illustrates earlier results; it does not evaluate `gpt-6-luna`.
>
> By design, AIscreenR’s API-based screening functions are
> **overinclusive** by default. To improve recall and reduce the risk of
> missing eligible studies, they allow the model to flag uncertain
> records (`1.1`) for further review. Set `overinclusive = FALSE` to
> require a binary decision: include (`1`) or exclude (`0`). This
> setting applies only to the default function-calling setup.
>
> You can follow the same screening procedure with AIscreenR’s other
> API-based screening functions, including
> [`tabscreen_claude()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_claude.md),
> [`tabscreen_gemini()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_gemini.md),
> [`tabscreen_groq()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_groq.md),
> and
> [`tabscreen_mistral()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_mistral.md).
> For instructions on screening locally, see [Title/Abstract Screening
> with Local Ollama
> Models](https://mikkelvembye.github.io/AIscreenR/articles/screening-ollama.html)
> under **Articles** on the package website.

## Introduction

Conducting a systematic review is most often resource-demanding. A
critical first step to ensure the quality of systematic reviews and
meta-analyses herein involves detecting all eligible references related
to the literature under review ([Polanin, Pigott, Espelage, & Grotpeter,
2019](#ref-Polanin2019)). This entails searching all pertinent
literature databases relevant to the given review, most often resulting
in thousands of titles and abstracts to be screened for relevance.
Manual screening hereof can be a time-consuming and tedious task.
However, overlooking relevant studies at this stage can be
consequential, leading to substantially biased results if the missed
studies differ systematically from the detected studies. To mitigate
this resource issue, we demonstrate in this vignette how to use OpenAI’s
GPT (Generative Pre-trained Transformer) API (Application Programming
Interface) models for title and abstract screening in R. Specifically,
we show how to create a test dataset and assess whether GPT is viable as
the second screener in your review (cf. [Vembye et al.,
2025](#ref-vembye_generative_2025)).  

At this point, you might ask, why use GPT API models via R instead of
simply using ChatGPT for screening? The answer is that using R offer
certain advantages:

1.  Reviewers can easily work with a large number of references,
    avoiding the need for manual copy-paste procedures (cf. [Khraisha,
    Put, Kappenberg, Warraitch, & Hadfield, 2024](#ref-Khraisha2024)).  
2.  The screening time can be substantially reduced compared to using
    the ChatGPT interface, as screening can be performed in parallel. In
    theory, you can screen 30,000 titles and abstracts per minute.
3.  It eases model comparison.
4.  Model decisions can be recorded alongside human screening decisions,
    making disagreements easier to identify and review.
5.  API usage makes it possible to estimate screening costs for your
    selected model and dataset before conducting the full screening.
6.  Research suggest that GPT API models and the ChatGPT yield notably
    different screening performance, with the latter proving
    insufficient as an independent second screener.

That said, we would also like to emphasize that screening with the GPT
API models should be conducted carefully and always be assisted by
humans (human-in-the-loop). Consequently, we do not recommend to use the
a GPT API model as a single screener, unless this approach is also
supported by machine learning classifier techniques as well (see
[here](https://mbye.netlify.app/files/ai-ml-screening.pdf)).

## Get Started

For many reviewers, especially those unfamiliar with coding in R,
conducting a title and abstract screening in R can seem overwhelming.
However, it’s important to emphasize that running your first screening
only requires a few relatively simple steps:

1.  Load and convert your RIS file data to a data frame.
2.  Handle your API key (this is only necessary the first time you
    screen).
3.  Make one or multiple prompts.
4.  Run test screening(s).

And if the human screening has been conducted (as in the example below):

5.  Analyze the test screening results via benchmarking (cf. Figure 5).
6.  Investigate and resolve disagreements.
7.  Conduct the full title and abstract screening, and repeat step 6 at
    full scale.

We will walk through each of these steps one by one in the following
sections.

## Load and Convert RIS File Data to a Data Frame

At this stage, we expect that you have a collection of RIS files
containing titles and abstracts for the references you wish to screen.
You can obtain RIS files in several ways: directly from the research
databases, a Google Scholar search; or by exported them from your
reference management tool, such as Zotero, EndNote, Mendeley, and
RefMan. Alternatively, you can export RIS files from systematic software
tools such as [EPPI-reviewer](https://eppi.ioe.ac.uk/cms/er4/),
[Covidence](https://www.covidence.org/),
[MetaReviewer](https://www.metareviewer.org/),
[`revtools`](http://www.eshackathon.org/revtools/) ([Westgate,
2019](#ref-westgate2019)), among others. In the example below, we load
RIS files extracted from
[EPPI-reviewer](https://eppi.ioe.ac.uk/cms/er4/). A minor advantage of
exporting RIS files from systematic software tools is that they often
add a unique study ID to each reference, making it easier to track the
screening process. However, such IDs are automatically generated in
[`tabscreen_gpt()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_gpt.tools_responses.md)
if they are missing.

### Load relevant R packages

To get started, we first (install and) load all R package needed to
construct and run the screening.

``` r

# Loading packages 
library(AIscreenR) # Used to screen and calculate gpt vs. human performance
library(tibble)    # Used to work with tibbles
library(dplyr)     # Used to manipulate data
library(purrr)     # For loops 
library(usethis)   # Used to add the API key the R environment (only relevant the first time you screen)
library(future)    # Used to conduct screenings in parallel
```

### Convert RIS files to data frames

Now, we are ready to conduct the first step of the screening: loading
the RIS file data into R and converting it to a data frame. This can be
done with the
[`read_ris_to_dataframe()`](https://mikkelvembye.github.io/AIscreenR/reference/read_ris_to_dataframe.md)
function from the `AIscreenR` package, which is built to handle
different RIS file formats from various databases, including PsychINFO.
In the below example, we use RIS file data from a review regarding the
effects of the FRIENDS preventive programme on anxiety symptoms in
children and adolescents ([Filges, Smedslund, Eriksen, Birkefoss, &
Kildemoes, 2024](#ref-Filges2024)). Be aware, that this data is used for
illustrative purposes only. In the example, we assume that the human
reviewers have already started screening and identified several relevant
and irrelevant studies, which they will use to create the test data.
Thus, we can load the RIS files, which we downloaded from the
EPPI-reviewer, separately for the in- and excluded RIS files. This
allows us to track the human decision by adding a `human_code` variable,
where `1` and `0` indicate whether a study is included or excluded,
respectively.

``` r

# NOTE: Find the RIS files behind this vignette at https://osf.io/kfbvu/

# Loading EXCLUDED studies
ris_dat_excl <- read_ris_to_dataframe("friends_excl.ris") |> # Add the path to your RIS file here
  as_tibble() |>
  select(author, eppi_id, title, abstract) |> # Using only relevant variables
  mutate(
    human_code = 0, #Tracking the human decision
    # Remove records without abstracts as these can distort the screening performance of the model
    across(c(author, title, abstract), ~ na_if(., "")) 
  )

ris_dat_excl
#> # A tibble: 2,765 × 5
#>   author                                                                eppi_id title abstract human_code
#>   <chr>                                                                 <chr>   <chr> <chr>         <dbl>
#> 1 Lovat C                                                               911525… "'Ba… "Postna…          0
#> 2 Kohler Maxie                                                          911023… "\"F… "The ar…          0
#> 3 Stevens Eleanor and Wood Jane                                         911020… "\"I… "'Non-o…          0
#> 4 Essau C and Conradt J and Ederer E                                    915786… "[An…  NA               0
#> 5 K<c3><a4>ssler P and Breme K                                          915784… "[Ev…  NA               0
#> 6 Brubaker Ruth B and Bay Curt and Chacon Daniel W and Carson Madelein… 911523… "93 … "Introd…          0
#> 7 Kumar Suresh and Vellymalay N                                         915785… "A C…  NA               0
#> 8 Lock S                                                                915784… "A D…  NA               0
#> 9 Bosco Nicolina and Giaccherini Susanna and Meringolo Patrizia         911019… "A g… "This a…          0
#>10 Abd El Salam, Amira E and AbdAllah Amany M and El Maghawry Hala A     911017… "Eff… "Backgr…          0
#># ℹ 2,755 more rows
#># ℹ Use `print(n = ...)` to see more rows

# Loading INCLUDED studies
ris_dat_incl <- read_ris_to_dataframe("friends_incl.ris") |> 
  suppressWarnings() |> 
  as_tibble() |>
  select(author, eppi_id, title, abstract) |>
  mutate(
    human_code = 1, #Tracking the human decision
    across(c(author, title, abstract), ~ na_if(., ""))
  )

ris_dat_incl
#> # A tibble: 97 × 5
#>   author                                                                eppi_id title abstract human_code
#>   <chr>                                                                 <chr>   <chr> <chr>         <dbl>
#> 1 G<c3><b6>kkaya Fu<cc><88>sun and Gedik Z                              915785… A Sc…  NA               1
#> 2 ACTRN12607000254493                                                   911528… Long… "INTERV…          1
#> 3 ACTRN12615000382572                                                   911528… The … "INTERV…          1
#> 4 Ahlen Johan and Breitholtz Elisabeth and Barrett Paula M and Gallego… 911544… Scho… "Anxiet…          1
#> 5 Ahlen Johan and Hursti Timo and Tanner Lindsey and Tokay Zelal and G… 911019… Prev… "Our st…          1
#> 6 Green Sarah L                                                         915785… An e…  NA               1
#> 7 Anticich Sarah A. J and Barrett Paula M and Silverman Wendy and Lach… 910111… The … "This s…          1
#> 8 Barker Leslie Jayne                                                   915785… Prev…  NA               1
#> 9 Barrett PM and Moore AF and Sonderegger R                             911527… The … "Young …          1
#>10 Barrett PM and Shortt AL and Wescombe K                               911529… Exam…  NA               1
#># ℹ 87 more rows
#># ℹ Use `print(n = ...)` to see more rows
```

### Create the test dataset

Now that we have loaded our reference data, we can construct the test
data by randomly sampling 150 irrelevant records (as suggested in
[Vembye et al., 2025](#ref-vembye_generative_2025)) and 50 relevant
records that include both a title and an abstract. Again, this is for
illustration purposes only, as you may not yet have access to 50
relevant records at this stage of screening. We recommend identifying at
least 10 relevant references before constructing the test data. As
further described in Vembye et al.
([2025](#ref-vembye_generative_2025)), we remove all records without
abstracts, as these can distort the accuracy of the screening.

``` r

set.seed(21122026)

excl_sample <- 
  ris_dat_excl |> 
  filter(!is.na(abstract)) |> 
  slice_sample(150)

incl_sample <- 
  ris_dat_incl |> 
  filter(!is.na(abstract)) |> 
  slice_sample(50)

test_dat <- 
  bind_rows(excl_sample, incl_sample) |> 
  mutate(
    studyid = 1:n()
  ) |> 
  relocate(studyid, .after = eppi_id)


test_dat
#>  # A tibble: 200 × 6
#>   author             eppi_id studyid title abstract human_code
#>   <chr>              <chr>     <int> <chr> <chr>         <dbl>
#> 1 Moes and Frea Dou… 9433823       1 Usin… Studies…          0
#> 2 Flemke Kimberly R  9432288       2 The … The pur…          0
#> 3 Daniels M Harry a… 9431426       3 A Me… One of …          0
#> 4 Schwartzman Mered… 9434093       4 Enha… New ana…          0
#> 5 White Stuart F an… 9434418       5 Call… OBJECTI…          0
#> 6 Chao-kai X U and … 9432240       6 A no… To deal…          0
#> 7 Todd Thomas C      9434199       7 THE … This ar…          0
#> 8 Kinoshita O and K… 9431762       8 Spec… BACKGRO…          0
#> 9 Stratton Peter an… 9434563       9 Comp… This ar…          0
#>10 Stevens Sally and… 9434158      10 Inte… The num…          0
#># ℹ 190 more rows
#># ℹ Use `print(n = ...)` to see more rows
```

## Handle Your API Key

Now, we have our test data in place and can move on to the next step of
the screening: generating your API key and handling it in R.

### Get your API key

Before you can use the `AIscreenR` functions to screen your references,
you must generate your own secret API key from OpenAI. To do so, first
ensure you have an OpenAI account. If you have not created one yet,
follow the OpenAI quickstart instructions at
<https://developers.openai.com/api/docs/quickstart#generate-an-api-key>,
then create a new secret key (see Figure 1 below).

 

![](helper_stuff/API_key_pic.png)

*Figure 1 - Generate API key from OpenAI*

 

Once you have generated your secret API key, remember to store it
safely, as you will not be able to view it again.

> **Important**
>
> If you lose your API key, you can simply generate a new one.

### Manage your API key in R

> **Note**
>
> If you have already added your API key, as prescribed in the [ELLMER R
> package](https://ellmer.tidyverse.org/reference/chat_openai.html), you
> can skip this step.

After retrieving your API key, you could theoretically add it directly
to the `AIscreenR` functions via the `api_key` argument. However, this
would be an improper way to work the API key, as it could easily
compromise your secret key. For example, your API key would be exposed
when sharing your code with others, allowing them to access your OpenAI
account. Additionally, OpenAI will deactivate the API key if they detect
that it has been compromised (e.g., if you push it to a public GitHub
repository). To prevent this issue you have several options from here.
You can either work with what we call a permanent or a temporary
solution.

#### Permanent solution

The easiest way to manage your API key is to add it permanently to your
R environment as an environment variable. You can do this by using
[`usethis::edit_r_environ()`](https://usethis.r-lib.org/reference/edit.html).

``` r

# Run code to open your .Renviron file
usethis::edit_r_environ()
```

In the `.Renviron` file, write `OPENAI_API_KEY=your_key` as depicted in
Figure 2.  

![](helper_stuff/Renviron.png)

*Figure 2 - R environment file*

 

Thereafter, close and save the `.Renviron` file and restart `RStudio` or
`Positron` **(ctrl + shift + F10)**. From now on, the `AIscreenR`
functions will automatically use
[`get_api_key()`](https://mikkelvembye.github.io/AIscreenR/reference/get_api_key.md)
to retrieve your API key from your R environment. With this approach,
you will not need to worry about your API key again—unless you update
RStudio, delete the key deliberately, or get a new computer. In such
cases, you will need to repeat this process.

#### Temporary solution

If you do not want to add you API key permanently to your R environment,
you can use
[`set_api_key()`](https://mikkelvembye.github.io/AIscreenR/reference/set_api_key.md).
When executing
[`set_api_key()`](https://mikkelvembye.github.io/AIscreenR/reference/set_api_key.md),
a pop-up window will appear where you can enter your API key. This will
add your API key as temporary environment variable. Consequently, after
restarting RStudio, your API key will no longer be present in your R
environment. Alternatively, you can pass a decrypted key to the
[`set_api_key()`](https://mikkelvembye.github.io/AIscreenR/reference/set_api_key.md),
like
`set_api_key(key = secret_decrypt(encrypt_key, "YOUR_SECRET_KEY_FOR_DECRYTING"))`.
For further details on this approach, refer to the
[`HTTR2`](https://httr2.r-lib.org/articles/wrapping-apis.html#basics)
package.  

![](helper_stuff/set_api.png)

*Figure 3 - Set API key*

 

## Prompting in R

> **Tip: AI-assisted prompt optimization**
>
> Consider asking an AI to draft your screening prompt, evaluate
> candidate versions, and iteratively refine the wording against your
> eligibility criteria. For related recent research on AI-assisted
> evidence synthesis, see [Mehr et al. (2026), *Improving Evidence
> Synthesis with Artificial Intelligence*](https://osf.io/6d2wm_v1).

The next step involves writing one or more prompts to be used for
screening. This can be done in several ways. You can either write your
prompt directly in R, as illustrated below:

``` r

prompt <- "We are screening studies for a systematic literature review. 
The topic of the systematic review is the effect of the FRIENDS preventive programme
on reducing anxiety symptoms in children and adolescents. The FRIENDS programme is a 
10-session manualised  cognitive behavioural therapy (CBT) programme which can be 
used as both prevention and  treatment of child and youth anxiety.  The study should 
focus exclusively on this topic  and we are exclusively searching  for studies with 
a treatment and a comparison group.  For each study, I would like you to assess:  
1) Is the study about the FRIENDS preventive programme? 
2) Is the study estimating an effect between a treatment and control/comparison group?"
```

Or you can simply write it in Word, as shown in Figures 4.

 

![](helper_stuff/friends_prompt.png)

*Figure 4 - Prompting in Word*

Then you can load your prompt(s) via `readtext()` from the `readtext`
package.

``` r

word_path <-  system.file("extdata", "word_prompt_1.docx", package = "AIscreenR")

prompt <- 
  readtext::readtext(word_path)$text |> 
      stringr::str_remove_all("\n")
```

## Run the Test Screening

> **Note: Screening examples**
>
> All screening examples below use `gpt-6-luna` with `reps = 1`: each
> title and abstract is screened once per call. This refers to the
> number of model runs, not the number of human reviewers; the model
> should still be evaluated as a second screener alongside human review.
> Run the examples on your own test data to obtain decisions, costs, and
> performance measures.

Now we are actually ready to conduct the title and abstract screening
with
[`tabscreen_gpt()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_gpt.tools_responses.md).
To make the
[`tabscreen_gpt()`](https://mikkelvembye.github.io/AIscreenR/reference/tabscreen_gpt.tools_responses.md)
running, one needs to specify the following information:

1.  The data with the title and abstract information.
2.  The prompt(s).
3.  The names of the variables containing the titles and abstracts.
4.  The model(s) you want to use for screening.

Optional

5.  The variable name of the variable containing the study IDs.
6.  The number of screenings per record. We explicitly set `reps = 1`
    throughout this vignette, which is also the default.
7.  Set the request per minutes.

``` r

# Gets information about whether you have access to a given model and 
# how many requests per minutes you are allow to send. 
models_rpm <- rate_limits_per_minute("gpt-6-luna")

# Set parallel plan
plan(multisession) 

result_object <- 
  tabscreen_gpt(
    data = test_dat, # RIS file data created above 
    prompt = prompt, # The prompt made above
    studyid = studyid, # Name of variable containing study IDs
    title = title, # Name of variable containing titles
    abstract = abstract, # Name of variable containing abstracts
    model = "gpt-6-luna", # Recommended model
    reps = 1, # Screen each title and abstract once
    rpm = models_rpm$requests_per_minute # Requests per minutes retrieved from the above object
  )

# Back to the sequential plan
plan(sequential)
```

With `reps = 1`, individual decisions are stored in `answer_data`; there
is no `answer_data_aggregated` component. Inspect the model’s decision
alongside the human decision as follows. `decision_gpt` contains the
returned decision code, while `decision_binary` is 1 for inclusion
(including uncertain decisions under the default overinclusive setup)
and 0 for exclusion. A missing binary decision indicates a failed or
invalid response, not an exclusion.

``` r

# Print the result summary
result_object

result_object$answer_data |>
  select(author, human_code, decision_gpt, decision_binary) |>
  head()
```

### Screen failed requests

Some requests may fail for transient reasons, such as server overload.
Use
[`screen_errors()`](https://mikkelvembye.github.io/AIscreenR/reference/screen_errors.md)
to retry only the failed requests. This does not add replicate
screenings for successful records. If any requests remain unresolved,
inspect `error_data` and resolve them before interpreting performance or
exporting the final screening decisions.

``` r

result_object <- 
  result_object |> 
  screen_errors()
```

## Analyze Screening

We can now assess whether `gpt-6-luna` is suitable as a second screener
for the review using
[`screen_analyzer()`](https://mikkelvembye.github.io/AIscreenR/reference/screen_analyzer.md).

``` r

screen_performance <- 
  result_object |> 
  screen_analyzer(human_decision = human_code) # state the name of the variable containing the human decision. 

screen_performance
```

The returned summary compares the single model decision for each record
with the human decision. Inspect agreement, recall, specificity, and the
numbers of screened and missing records. These measures must be
calculated from your own results; they are not established by choosing a
particular model.

### Assess results via a benchmark scheme

But you might ask, how to assess whether the performances for of the
model is acceptable as a second screener? To answer this question, we
recommend assessing it through benchmarking. In Vembye et al.
([2025](#ref-vembye_generative_2025)), we developed a benchmark scheme
based on typical duplicate human screening performance from 22
high-quality reviews. This scheme is presented in Figure 5.

![](helper_stuff/benchmark_scheme.png)

*Figure 5 - Generic benchmark scheme from Vembye et al. (2025)*

Compare your test-set recall and specificity with the benchmark scheme
before deciding whether the model is suitable as a second screener. With
one screening per record, each record has a single decision: no
proportion-of-inclusion threshold or aggregation across repeated model
runs is needed.

## Check and Resolve Disagreements

Even when overall screening performance is acceptable, assess the
reasons for disagreements between human reviewers and `gpt-6-luna`. This
can help refine your prompts, especially if the model appears to
misinterpret important concepts.

### Get detailed descriptions for disagreement records

To investigate disagreements, select records where the single model
decision differs from the human decision. The example below includes
both human-included/model-excluded and human-excluded/model-included
records. You can request a detailed description for each selected record
in a separate diagnostic call using `decision_description = TRUE` and
`reps = 1`. Skip this call if there are no disagreements.

``` r

disagree_dat <- 
  result_object$answer_data |>
  filter(!is.na(decision_binary), human_code != decision_binary)

plan(multisession)

result_object_detail <- 
  tabscreen_gpt(
    data = disagree_dat, 
    prompt = prompt, 
    studyid = studyid, 
    title = title, 
    abstract = abstract, 
    model = "gpt-6-luna",
    reps = 1, # One diagnostic response per disagreement record
    rpm = models_rpm$requests_per_minute,
    decision_description = TRUE # Get detailed screening decisions
  )

plan(sequential)
```

We recommend obtaining detailed descriptions primarily for records where
human reviewers and the model disagree, because generating descriptions
increases the output length and can increase screening costs.

#### Inspect detailed answers

Inspect the human decision, model decision, and explanation together.
These descriptions are model-generated explanations, not independent
evidence that the model’s decision is correct.

``` r

result_object_detail$answer_data |>
  select(studyid, title, abstract, human_code, decision_binary, detailed_description) |>
  head()
```

The diagnostic response may differ from the initial screening decision.
Keep the original test-screening result for benchmarking, document the
follow-up response separately, and resolve disagreements through human
review rather than automatically replacing the original decision.

## Approximate Price of Full-Scale Screening

When you have decided to use a GPT model as your second screener, you
will likely want to know the cost of the full screening. You can obtain
this information by using
[`approximate_price_gpt()`](https://mikkelvembye.github.io/AIscreenR/reference/approximate_price_gpt.md).

``` r

# All RIS file data
all_dat <- 
  bind_rows(ris_dat_excl, ris_dat_incl) |> # Use RIS file data here
  filter(!is.na(abstract)) |> # Only screen studies with an abstract
  mutate(studyid = 1:n())

app_obj <- 
  approximate_price_gpt(
    data = all_dat, 
    prompt = prompt, 
    studyid = studyid, 
    title = title, 
    abstract = abstract, 
    model = "gpt-6-luna",
    reps = 1 # Estimate one screening per record
  )

app_obj

app_obj$price_dollar
app_obj$price_data
```

Use the returned estimate to budget for one screening per record. Costs
depend on the model, prompt and abstract lengths, reasoning settings,
and output length. Additional diagnostic requests for disagreements are
separate costs. Estimates are not a guarantee of the final API charge,
and old prices should not be reused for `gpt-6-luna`.

## Conduct the Full Screening

Once the model and prompt have been evaluated on the test dataset, apply
the same setup to `all_dat`, again with `reps = 1`. Store the
full-screening results in a separate object so that the test-screening
results remain available for reference.

``` r

# Set parallel plan
plan(multisession) 


# NOT RUN
full_result_object <-
  tabscreen_gpt(
    data = all_dat, # RIS file data created above 
    prompt = prompt, # The prompt made above
    studyid = studyid, # Name of variable containing study IDs
    title = title, # Name of variable containing titles
    abstract = abstract, # Name of variable containing abstracts
    model = "gpt-6-luna", # Recommended model
    reps = 1, # Screen each title and abstract once
    rpm = models_rpm$requests_per_minute # Requests per minutes retrieved from the above object
  )

# Back to the sequential plan
plan(sequential)

# Retry failed requests, if any, without repeating successful screenings
full_result_object <- screen_errors(full_result_object)
```

To steer the screening process when dealing with a large collection of
RIS files, it can be beneficial to split the full dataset into smaller
batches. For example one could screen batches of 1000-2000 references at
a time. You can use [`base::split()`](https://rdrr.io/r/base/split.html)
for this purpose.

## Convert Relevant Records Back to a RIS File

Once the full screening has been conducted and failed requests have been
resolved, you may want to load the model-included studies back into your
systematic review software. With `reps = 1`, filter `answer_data` using
`decision_binary == 1`. Under the default overinclusive setup, this
retains both inclusion and uncertain decisions for further review. This
is the model-selected set, not a replacement for the final human
eligibility decision.

``` r

# Resolve any remaining failed requests before exporting model-selected records
stopifnot(all(!is.na(full_result_object$answer_data$decision_binary)))

incl_refs <- full_result_object$answer_data |>
  filter(decision_binary == 1)
  

save_dataframe_to_ris(as.data.frame(incl_refs), file = "file_name.ris")
```

## Other Sources of Information

In this vignette, we have demonstrated how to conduct a title and
abstract screening with a GPT API model. See other articles at the
AIscreenR website:

1.  [Historical comparison of different GPT models for
    screening](https://mikkelvembye.github.io/AIscreenR/articles/comparing-reasoning-models.html).
2.  [For report functions to assess and resolve disagreements between
    human and GPT
    decisions](https://mikkelvembye.github.io/AIscreenR/articles/generating-disagreement-reports.html)
3.  [For how to use the `AIscreenR` functions with local models from
    Ollama](https://mikkelvembye.github.io/AIscreenR/articles/screening-ollama.html).

## References

Filges, T., Smedslund, G., Eriksen, T., Birkefoss, K., & Kildemoes, M.
W. (2024). The FRIENDS preventive programme for reducing anxiety
symptoms in children and adolescents: A systematic review and
meta-analysis. *Campbell Systematic Reviews*, *20*(4), e1443.
<https://doi.org/10.1002/cl2.1443>

Khraisha, Q., Put, S., Kappenberg, J., Warraitch, A., & Hadfield, K.
(2024). Can large language models replace humans in systematic reviews?
Evaluating GPT-4’s efficacy in screening and extracting data from
peer-reviewed and grey literature in multiple languages. *Research
Synthesis Methods*. <https://doi.org/10.1002/jrsm.1715>

Polanin, J. R., Pigott, T. D., Espelage, D. L., & Grotpeter, J. K.
(2019). Best practice guidelines for abstract screening large-evidence
systematic reviews and meta-analyses. *Research Synthesis Methods*,
*10*(3), 330–342. <https://doi.org/10.1002/jrsm.1354>

Vembye, M. H., Christensen, J., Mølgaard, A. B., & Schytt, F. L. W.
(2025). Generative pretrained transformer models can function as highly
reliable second screeners of titles and abstracts in systematic reviews:
A proof of concept and common guidelines. *Psychological Methods*,
(Online first). <https://doi.org/10.1037/met0000769>

Westgate, M. J. (2019). Revtools: An R package to support article
screening for evidence synthesis. *Research Synthesis Methods*, *10*(4),
606–614. <https://doi.org/10.1002/jrsm.1374>
