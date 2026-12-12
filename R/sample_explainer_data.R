sample_explainer_data = function(explainer, N) {
  if (!is.null(N) && N < nrow(explainer$data)) {
    rows = sample.int(nrow(explainer$data), N)
    explainer$data = explainer$data[rows, , drop = FALSE]
  }
  explainer
}
