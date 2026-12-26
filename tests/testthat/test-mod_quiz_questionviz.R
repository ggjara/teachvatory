test_that("Multiple Choice renders response counts and grouped percentages", {
  quiz <- data.frame(
    Answer = c("A", "A", "B", "B", "B"),
    Group = c("Morning", "Evening", "Morning", "Evening", "Evening")
  )

  testServer(
    mod_quiz_multipleChoiceSingle_server,
    args = list(
      main_inputs = list(roster = reactiveVal(NULL)),
      quiz_processed = reactiveVal(quiz)
    ),
    {
      expect_true(inherits(session$ns, "function"))
      expect_true(grepl(id, session$ns("")))
      expect_true(grepl("test", session$ns("test")))

      session$setInputs(
        quizviz_question = "Answer",
        quizviz_correctanswer = "No correct answer",
        quizviz_show_percentage = FALSE,
        quizviz_arrange_by_frequency = FALSE,
        quizviz_show_title = FALSE,
        quizviz_use_sortable = FALSE,
        quizviz_flip_axis = FALSE,
        quizviz_enable_comparison = FALSE,
        quizviz_lock_plot = FALSE
      )

      expect_match(output$quizviz_graph, '"categories":["A","B"]', fixed = TRUE)
      expect_match(output$quizviz_graph, '"data":[2,3]', fixed = TRUE)
      expect_match(output$quizviz_graph, '"name":"Responses"', fixed = TRUE)

      session$setInputs(
        quizviz_enable_comparison = TRUE,
        quizviz_question2 = "Group",
        quizviz_show_percentage = TRUE
      )

      expect_match(output$quizviz_graph, '"text":"Proportion (%)"', fixed = TRUE)
      expect_match(output$quizviz_graph, '"name":"Morning"', fixed = TRUE)
      expect_match(output$quizviz_graph, '"name":"Evening"', fixed = TRUE)
    }
  )
})

test_that("module ui works", {
  ui <- mod_quiz_multipleChoiceSingle_ui(id = "test")
  golem::expect_shinytaglist(ui)
  # Check that formals have not been removed
  fmls <- formals(mod_quiz_multipleChoiceSingle_ui)
  for (i in c("id")){
    expect_true(i %in% names(fmls))
  }
})
