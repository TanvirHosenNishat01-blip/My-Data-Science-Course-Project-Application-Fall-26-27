
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite", repos = "https://cloud.r-project.org")
}

library(jsonlite)

project_dir <- getwd()
input_file <- file.path(project_dir, "CovidET_anonymized-WITH_POSTS.json")

stopifnot(file.exists(input_file))
json_data <- fromJSON(input_file, simplifyVector = FALSE)

valid_text <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

rows <- list()
total_annotations <- 0L

for (post in json_data) {
  for (annotation in post[["Annotations"]]) {
    for (item in annotation) {
      total_annotations <- total_annotations + 1L
      review <- item[["Abstractive"]]
      label <- item[["Emotion"]]
      
      if (!valid_text(review) || !valid_text(label) || label == "NA") next
      
      rows[[length(rows) + 1L]] <- c(
        post_id = post[["Reddit ID"]],
        reviews = review,
        label = label
      )
    }
  }
}

stopifnot(length(rows) > 0L)

raw_dataset <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)

stopifnot(!anyNA(raw_dataset),
          all(nzchar(trimws(unlist(raw_dataset)))))

cat("Original posts:", length(json_data), "\n")
cat("Total annotations:", total_annotations, "\n")
cat("Excluded annotations:", total_annotations - nrow(raw_dataset), "\n")
cat("Valid reviews:", nrow(raw_dataset), "\n")
cat("Unique posts:", length(unique(raw_dataset$post_id)), "\n")
cat("Emotion classes:", length(unique(raw_dataset$label)), "\n")

print(table(raw_dataset$label))
print(head(raw_dataset, 3))



cat("\nPART 2 - EDA AND TEXT PREPROCESSING\n")

label_counts <- table(raw_dataset$label)

label_distribution <- data.frame(
  Emotion = names(label_counts),
  Count = as.integer(label_counts),
  Percent = round(100 * prop.table(as.numeric(label_counts)), 2)
)

print(label_distribution, row.names = FALSE)
cat("Class imbalance ratio:", round(max(label_counts) / min(label_counts), 2), "\n")

preprocess_review <- function(text) {
  text <- enc2utf8(text)
  text <- gsub("[\u2018\u2019\u02BC]", "'", text, perl = TRUE)
  text <- gsub("[\u201C\u201D]", '"', text, perl = TRUE)
  text <- gsub("\u00A0", " ", text, fixed = TRUE)
  
  replacements <- c(
    "([.!?])\\s*<sep>\\s*" = "\\1 ",
    "\\s*<sep>\\s*" = ". ",
    "\\bI'm\\b" = "I am",
    "\\bcan't\\b" = "cannot",
    "\\bwon't\\b" = "will not",
    "\\bshan't\\b" = "shall not",
    "\\b(do|does|did|is|are|was|were|have|has|had|could|would|should|must|need|might|dare)n't\\b" = "\\1 not",
    "\\b(you|we|they)'re\\b" = "\\1 are",
    "\\b(I|you|we|they)'ve\\b" = "\\1 have",
    "\\b(I|you|he|she|it|we|they|that|there|who|what)'ll\\b" = "\\1 will",
    "\\s+" = " "
  )
  
  for (pattern in names(replacements)) {
    text <- gsub(paste0("(*UCP)", pattern), replacements[[pattern]],
                 text, ignore.case = TRUE, perl = TRUE)
  }
  
  trimws(text)
}

tokenize_text <- function(text) {
  text <- tolower(enc2utf8(text))
  regmatches(text, gregexpr(
    "(*UCP)[\\p{L}\\p{N}]+(?:['-][\\p{L}\\p{N}]+)*",
    text, perl = TRUE
  ))
}

preprocessed_dataset <- raw_dataset
preprocessed_dataset$clean_reviews <- preprocess_review(raw_dataset$reviews)
review_tokens <- tokenize_text(preprocessed_dataset$clean_reviews)

clean_review_keys <- tolower(preprocessed_dataset$clean_reviews)
clean_groups <- split(raw_dataset$label, clean_review_keys)

conflict_keys <- names(Filter(function(x) length(unique(x)) > 1L,
                              clean_groups))

ambiguous_review <- clean_review_keys %in% conflict_keys

duplicate_review <- duplicated(data.frame(
  text = clean_review_keys, label = raw_dataset$label
))

classification_eligible <- !ambiguous_review & !duplicate_review &
  lengths(review_tokens) > 0L

model_dataset <- preprocessed_dataset[classification_eligible, , drop = FALSE]
model_tokens <- review_tokens[classification_eligible]
rownames(model_dataset) <- NULL

stopifnot(
  identical(preprocessed_dataset[names(raw_dataset)], raw_dataset),
  all(nzchar(preprocessed_dataset$clean_reviews)),
  length(model_tokens) == nrow(model_dataset),
  all(lengths(model_tokens) > 0L)
)

cat("Missing values:", sum(is.na(raw_dataset)), "\n")
cat("Duplicate review-label rows:", sum(duplicate_review), "\n")
cat("Conflicting-label rows:", sum(ambiguous_review), "\n")
cat("Excluded from classification:", sum(!classification_eligible), "\n")
cat("Classification-eligible reviews:", nrow(model_dataset), "\n")

print(summary(lengths(review_tokens)))
print(table(model_dataset$label))
print(head(preprocessed_dataset[c("reviews", "clean_reviews")], 3))



cat("\nPART 3 - LEAKAGE-AWARE TRAIN-TEST SPLIT\n")

set.seed(42)

review_keys <- vapply(model_tokens, paste, character(1), collapse = " ")
post_ids <- unique(model_dataset$post_id)
post_index <- match(model_dataset$post_id, post_ids)
parent <- seq_along(post_ids)

find_root <- function(i) {
  while (parent[i] != i) i <- parent[i]
  i
}

for (indices in split(post_index, review_keys)) {
  indices <- unique(indices)
  if (length(indices) > 1L) {
    root <- find_root(indices[1L])
    for (i in indices[-1L]) parent[find_root(i)] <- root
  }
}

row_group <- as.character(vapply(post_index, find_root, integer(1)))

audit_post_ids <- strsplit(paste(c(
  "o7fa6u o81ejk o8acpj o8diwt o9zzaw oaciif oadxvr oaog1p obu9qi obufss od4pk6 ogt4eq",
  "oh0kv3 ojfadg ojsq8w oky42s ol79n7 omdqsf omwdcc omyeru oo6zf1 oof960 oops8t oot8ng",
  "oovntf op7ifx opgh60 oq1jzi oq9sih oqnih4 os4v2j osnqyn otbow1 othfe3 ovuux4 owsg63",
  "oxfxot oylhzg oz7uer ozuids ozwxc4 ozycw3 p08csv p1p6qf p21w4a p2kml9 p3exd5 p4cejl",
  "p4e1vn p5020f p568zb p5ni3b p5o512 p6iayb p6x85n p7r2qt p7ra02 p7s80b p9n04a paaqn6",
  "pafrqx paocfv pbyl8i pcx0h6 pdql92 pejaxy pevbun pfuftf pghxz5 pgkb0h phh37p phmkq1",
  "pi805s pifsvx pikk0x pinhu5 pke0pz pku45u plk8rc pm4pgz pn28i0 pnb1kp poci3m pp3bxm",
  "pppmme pqv4th prjeal prmnx2 ps6hdg ps82fx pt9snt pupjqd pw2cqs pwg12j px1fof px5073",
  "px9pin pyjbob pyrsv3 r68muq r6io9y r6jtp6 r73thm r7d9m3 r7f142 r7o91q r8gu1d rcp050",
  "rcyl4m reb9in remg1b rfo5jn rfzm5w rfzy6q rg64rp rglki1 rgn7li rgrb7m rgyk7x rh22gv",
  "rh2zel rh6ezq ri014p ri8591 ria3id riiztb rinqos riu3od riwjhh rjg1z6 rkegln rkg2wi",
  "rkym3o rl0b0s rl3p9s rlhbfn rljbu6 rm7sr7 rmdw3o rml37s rnoy3u ronyfy roqpd9 rpdqcx",
  "rptir6 rqopzm rqtxms rqydx6 rr4m1n rrjfvf rrrks7 rs2i8h rsaplo rsi2l8 rsqp0q rt7k3k",
  "rtaj7g ru11iz ru1i4f rum9wn ruqo92 rv93ss rvnhjg rvoxxj rvzcei rw47lw rwyj6m rx05po",
  "rx4irz rxkr7x rxr6lt rxx014 ryf0lm ryfyvm ryh427 ryht9e rymw4h rys20j ryyray rz4u0y",
  "rzxnln s01s4b s07zpz s152vf s2b6qa s3481r s3irrn s4pvy4 s4sil8 s57vlp s5o3e4 s5s38r",
  "s6bj3s s7y1dm s7z8gb s8eag9 s9ia52 s9q5d1 sazk8n sbqd63"
), collapse = " "), " ", fixed = TRUE)[[1L]]

train_only_groups <- unique(row_group[model_dataset$post_id %in% audit_post_ids])

group_counts <- table(row_group, model_dataset$label)
group_sizes <- rowSums(group_counts)
class_totals <- colSums(group_counts)

test_pool <- setdiff(rownames(group_counts), train_only_groups)
target_test <- round(0.20 * nrow(model_dataset))

stopifnot(length(test_pool) > 1L,
          sum(group_sizes[test_pool]) >= target_test)

best_score <- Inf
best_test_groups <- NULL

for (iteration in seq_len(500L)) {
  shuffled <- sample(test_pool)
  k <- which.min(abs(cumsum(group_sizes[shuffled]) - target_test))
  candidate <- shuffled[seq_len(k)]
  counts <- colSums(group_counts[candidate, , drop = FALSE])
  if (any(counts == 0L | counts == class_totals)) next
  
  score <- 3 * abs(sum(counts) - target_test) / nrow(model_dataset) +
    mean(abs(counts / class_totals - 0.20))
  
  if (score < best_score) {
    best_score <- score
    best_test_groups <- candidate
  }
}

stopifnot(!is.null(best_test_groups))

test_index <- which(row_group %in% best_test_groups)
train_index <- which(!row_group %in% best_test_groups)

train_data <- model_dataset[train_index, , drop = FALSE]
test_data <- model_dataset[test_index, , drop = FALSE]
train_tokens <- model_tokens[train_index]
test_tokens <- model_tokens[test_index]

emotion_levels <- sort(unique(model_dataset$label))
train_labels <- factor(train_data$label, levels = emotion_levels)
test_labels <- factor(test_data$label, levels = emotion_levels)

post_overlap <- length(intersect(train_data$post_id, test_data$post_id))
review_overlap <- length(intersect(review_keys[train_index], review_keys[test_index]))
audit_overlap <- length(intersect(test_data$post_id, audit_post_ids))

stopifnot(
  nrow(train_data) + nrow(test_data) == nrow(model_dataset),
  length(intersect(train_index, test_index)) == 0L,
  post_overlap == 0L, review_overlap == 0L, audit_overlap == 0L,
  all(table(train_labels) > 0L), all(table(test_labels) > 0L),
  abs(nrow(test_data) / nrow(model_dataset) - 0.20) <= 0.01
)

split_summary <- data.frame(
  Dataset = c("Train", "Test"),
  Rows = c(nrow(train_data), nrow(test_data)),
  Percent = round(100 * c(nrow(train_data), nrow(test_data)) /
                    nrow(model_dataset), 2),
  Unique_Posts = c(length(unique(train_data$post_id)),
                   length(unique(test_data$post_id)))
)

print(split_summary, row.names = FALSE)
print(cbind(Train = table(train_labels), Test = table(test_labels)))
cat("Post overlap:", post_overlap, "\n")
cat("Tokenized review overlap:", review_overlap, "\n")
cat("Previously audited posts in test:", audit_overlap, "\n")
cat("Train-test split checks passed.\n")




cat("\nPART 4 - FEATURE REPRESENTATION\n")

if (!requireNamespace("Matrix", quietly = TRUE)) {
  install.packages("Matrix", repos = "https://cloud.r-project.org")
}

make_ngrams <- function(tokens, n) {
  if (n == 1L) return(tokens)
  
  lapply(tokens, function(words) {
    k <- length(words)
    if (k < 2L) return(character(0))
    paste(words[-k], words[-1L], sep = "_")
  })
}

fit_vocabulary <- function(terms, min_df = 2L, max_features = 3000L) {
  df <- table(unlist(lapply(terms, unique), use.names = FALSE))
  df <- df[df >= min_df]
  stopifnot(length(df) > 0L)
  
  ranked <- order(-as.integer(df), names(df), method = "radix")
  vocabulary <- head(names(df)[ranked], max_features)
  idf <- log((1 + length(terms)) /
               (1 + as.numeric(df[vocabulary]))) + 1
  
  list(vocabulary = vocabulary, idf = idf)
}

make_count_matrix <- function(terms, vocabulary) {
  i <- rep(seq_along(terms), lengths(terms))
  j <- match(unlist(terms, use.names = FALSE), vocabulary)
  keep <- !is.na(j)
  
  Matrix::sparseMatrix(
    i = as.integer(i[keep]), j = as.integer(j[keep]),
    x = rep(1, sum(keep)),
    dims = c(length(terms), length(vocabulary)),
    dimnames = list(NULL, vocabulary)
  )
}

make_tfidf <- function(counts, idf) {
  weighted <- counts %*% Matrix::Diagonal(x = idf)
  norms <- sqrt(Matrix::rowSums(weighted ^ 2))
  
  inverse_norm <- numeric(length(norms))
  inverse_norm[norms > 0] <- 1 / norms[norms > 0]
  
  result <- Matrix::Diagonal(x = inverse_norm) %*% weighted
  dimnames(result) <- dimnames(counts)
  
  Matrix::drop0(result)
}

feature_sets <- list()
feature_models <- list()

for (n in 1:2) {
  gram <- c("Unigram", "Bigram")[n]
  
  terms <- list(
    train = make_ngrams(train_tokens, n),
    test = make_ngrams(test_tokens, n)
  )
  
  fitted <- fit_vocabulary(terms$train)
  feature_models[[gram]] <- fitted
  
  bow <- lapply(terms, make_count_matrix, vocabulary = fitted$vocabulary)
  
  feature_sets[[paste0("TFIDF_", gram)]] <-
    lapply(bow, make_tfidf, idf = fitted$idf)
  
  feature_sets[[paste0("BoW_", gram)]] <- bow
}

feature_summary <- do.call(rbind, lapply(names(feature_sets), function(name) {
  x <- feature_sets[[name]]
  
  stopifnot(
    nrow(x$train) == length(train_labels),
    nrow(x$test) == length(test_labels),
    identical(colnames(x$train), colnames(x$test)),
    all(is.finite(x$train@x)),
    all(is.finite(x$test@x))
  )
  
  data.frame(
    Representation = name,
    Train_Rows = nrow(x$train),
    Test_Rows = nrow(x$test),
    Features = ncol(x$train),
    Train_Zero_Vectors = sum(Matrix::rowSums(x$train != 0) == 0),
    Test_Zero_Vectors = sum(Matrix::rowSums(x$test != 0) == 0),
    Sparsity_Percent = round(
      100 * (1 - Matrix::nnzero(x$train) / prod(dim(x$train))), 2
    )
  )
}))

stopifnot(length(feature_sets) == 4L)

rownames(feature_summary) <- NULL
print(feature_summary, row.names = FALSE)

cat("Vocabulary and IDF fitted using training data only.\n")
cat("Feature representation checks passed.\n")




cat("\nPART 5 - MODEL TRAINING\n")

packages <- c("rpart", "ranger", "xgboost")
missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

algorithms <- c("Decision Tree", "Random Forest", "XGBoost")
num_classes <- length(emotion_levels)

predict_xgboost <- function(model, test_matrix) {
  probabilities <- predict(
    model, xgboost::xgb.DMatrix(test_matrix, missing = NA_real_)
  )
  
  n <- nrow(test_matrix)
  
  if (is.null(dim(probabilities))) {
    probabilities <- matrix(probabilities, nrow = n,
                            ncol = num_classes, byrow = TRUE)
  } else if (identical(dim(probabilities), c(num_classes, n))) {
    probabilities <- t(probabilities)
  }
  
  stopifnot(
    nrow(probabilities) == n,
    ncol(probabilities) == num_classes,
    all(is.finite(probabilities)),
    all(abs(rowSums(probabilities) - 1) < 1e-4)
  )
  
  emotion_levels[max.col(probabilities, ties.method = "first")]
}

model_runs <- list()

for (representation in names(feature_sets)) {
  train_matrix <- as.matrix(feature_sets[[representation]]$train)
  test_matrix <- as.matrix(feature_sets[[representation]]$test)
  
  colnames(train_matrix) <- colnames(test_matrix) <-
    paste0("V", seq_len(ncol(train_matrix)))
  
  train_x <- as.data.frame(train_matrix)
  test_x <- as.data.frame(test_matrix)
  train_frame <- train_x
  train_frame$Emotion <- train_labels
  
  for (algorithm in algorithms) {
    set.seed(42)
    cat("\nTraining:", representation, "-", algorithm, "\n")
    start_time <- proc.time()[["elapsed"]]
    
    model <- switch(
      algorithm,
      
      "Decision Tree" = rpart::rpart(
        Emotion ~ ., data = train_frame, method = "class",
        control = rpart::rpart.control(
          cp = 0.001, minsplit = 20, maxdepth = 20, xval = 0
        )
      ),
      
      "Random Forest" = ranger::ranger(
        x = train_x, y = train_labels,
        num.trees = 300,
        mtry = max(1L, floor(sqrt(ncol(train_x)))),
        min.node.size = 1, num.threads = 2, seed = 42
      ),
      
      "XGBoost" = xgboost::xgb.train(
        params = list(
          objective = "multi:softprob",
          num_class = num_classes,
          eval_metric = "mlogloss",
          tree_method = "hist",
          max_depth = 6, eta = 0.1,
          subsample = 0.8, colsample_bytree = 0.8,
          nthread = 2, seed = 42
        ),
        data = xgboost::xgb.DMatrix(
          train_matrix,
          label = as.integer(train_labels) - 1L,
          missing = NA_real_
        ),
        nrounds = 200, verbose = 0
      )
    )
    
    train_time <- proc.time()[["elapsed"]] - start_time
    
    predictions <- switch(
      algorithm,
      "Decision Tree" = predict(model, test_x, type = "class"),
      "Random Forest" = predict(model, data = test_x)$predictions,
      "XGBoost" = predict_xgboost(model, test_matrix)
    )
    
    predictions <- factor(predictions, levels = emotion_levels)
    stopifnot(length(predictions) == length(test_labels),
              !anyNA(predictions))
    
    key <- paste(representation, algorithm, sep = "__")
    
    model_runs[[key]] <- list(
      Representation = representation,
      Algorithm = algorithm,
      Predictions = predictions,
      Train_Seconds = round(train_time, 2)
    )
    
    rm(model)
    gc(verbose = FALSE)
  }
  
  rm(train_matrix, test_matrix, train_x, test_x, train_frame)
  gc(verbose = FALSE)
}

training_summary <- do.call(rbind, lapply(model_runs, function(x) {
  data.frame(
    Representation = x$Representation,
    Algorithm = x$Algorithm,
    Test_Predictions = length(x$Predictions),
    Train_Seconds = x$Train_Seconds
  )
}))

rownames(training_summary) <- NULL
stopifnot(nrow(training_summary) == 12L)

print(training_summary, row.names = FALSE)

cat("Completed experiments:", length(model_runs), "\n")
cat("Predictions per experiment:", length(test_labels), "\n")
cat("Model training checks passed.\n")



cat("\nPART 6 - MODEL EVALUATION\n")

evaluate_predictions <- function(actual, predicted) {
  actual <- factor(actual, levels = emotion_levels)
  predicted <- factor(predicted, levels = emotion_levels)
  
  cm <- table(Actual = actual, Predicted = predicted)
  
  tp <- diag(cm)
  support <- rowSums(cm)
  predicted_count <- colSums(cm)
  
  precision <- tp / pmax(predicted_count, 1)
  recall <- tp / pmax(support, 1)
  f1 <- 2 * tp / pmax(support + predicted_count, 1)
  accuracy <- sum(tp) / sum(cm)
  
  stopifnot(sum(cm) == length(actual),
            isTRUE(all.equal(accuracy, mean(actual == predicted))))
  
  list(
    Accuracy = accuracy,
    F1_Score = mean(f1),
    Recall = mean(recall),
    Precision = mean(precision),
    Confusion_Matrix = cm,
    Class_Metrics = data.frame(
      Emotion = emotion_levels,
      Support = as.integer(support),
      Precision = precision,
      Recall = recall,
      F1_Score = f1
    )
  )
}

evaluation_details <- lapply(model_runs, function(x) {
  evaluate_predictions(test_labels, x$Predictions)
})

representation_names <- c(
  TFIDF_Unigram = "TF-IDF (Unigram)",
  TFIDF_Bigram = "TF-IDF (Bigram)",
  BoW_Unigram = "BoW (Unigram)",
  BoW_Bigram = "BoW (Bigram)"
)

evaluation_results <- do.call(rbind, lapply(names(model_runs), function(key) {
  run <- model_runs[[key]]
  metrics <- evaluation_details[[key]]
  
  data.frame(
    Model_Key = key,
    Representation = unname(representation_names[run$Representation]),
    Algorithm = run$Algorithm,
    Accuracy = metrics$Accuracy,
    F1_Score = metrics$F1_Score,
    Recall = metrics$Recall,
    Precision = metrics$Precision
  )
}))

evaluation_results <- evaluation_results[order(
  match(evaluation_results$Representation, unname(representation_names)),
  match(evaluation_results$Algorithm, algorithms)
), ]

rownames(evaluation_results) <- NULL

comparison_table <- evaluation_results[
  c("Representation", "Algorithm", "Accuracy", "F1_Score", "Recall")
]

comparison_table[3:5] <- lapply(comparison_table[3:5], round, digits = 4)

names(comparison_table) <- c(
  "Word Representation Techniques", "Algorithms",
  "Accuracy", "F1-Score", "Recall"
)

precision_table <- evaluation_results[c("Representation", "Algorithm", "Precision")]
precision_table$Precision <- round(precision_table$Precision, 4)
names(precision_table)[3] <- "Macro_Precision"

confusion_matrices <- lapply(evaluation_details, "[[", "Confusion_Matrix")
class_metrics <- lapply(evaluation_details, "[[", "Class_Metrics")

highest_f1 <- evaluation_results[
  which.max(evaluation_results$F1_Score), , drop = FALSE
]

highest_f1_key <- highest_f1$Model_Key

cat("\nFINAL MODEL COMPARISON\n")
print(comparison_table, row.names = FALSE)

cat("\nMACRO PRECISION\n")
print(precision_table, row.names = FALSE)

cat("\nHIGHEST OBSERVED MACRO F1 MODEL\n")
print(highest_f1, row.names = FALSE)

cat("\nCONFUSION MATRIX\n")
print(confusion_matrices[[highest_f1_key]])

stopifnot(
  nrow(comparison_table) == 12L,
  !anyNA(evaluation_results),
  length(confusion_matrices) == 12L
)

cat("Evaluated experiments:", nrow(comparison_table), "\n")
cat("Test samples per experiment:", length(test_labels), "\n")
cat("Model evaluation checks passed.\n")



cat("\nPART 7 - EMOTION-CAUSE IDENTIFICATION AND EXTRACTION\n")

affect_terms <- paste0(
  "afraid|scared|frightened|terrified|anxious|worried|concerned|",
  "angry|mad|furious|frustrated|annoyed|upset|disgusted|",
  "sad|depressed|heartbroken|devastated|lonely|disappointed|",
  "happy|glad|relieved|grateful|excited|hopeful|confident|",
  "curious|uncertain|stressed|overwhelmed|tired|exhausted|sick|",
  "isolated|left out|awful|mentally unwell|helpless|",
  "dissatisfied|saddened"
)

cause_rules <- data.frame(
  Type = c(
    "Explicit Cause", "Affect Complement", "Reverse Affect",
    "Emotion Noun", "Emotion Predicate", "Information Seeking",
    "Expectation", "Contextual Cause", "Grief Predicate",
    "Reverse Emotion Verb", "Additional Affect Complement"
  ),
  
  Pattern = c(
    "\\b(?:because of|because|due to|owing to|as a result of|on account of|thanks to|given that|now that)\\b",
    
    paste0("\\b(?:", affect_terms,
           ")\\s+(?:because of|because|that|about|of|over|at|by|with|for|from|since|when|to)\\b"),
    
    paste0("\\b(?:makes?|made|making|leaves?|left)\\s+",
           "(?:me|us|him|her|them|people)\\s+(?:feel\\s+)?",
           "(?:(?:very|really|so|more)\\s+)*(?:", affect_terms, ")\\b"),
    
    "\\b(?:fear|anxiety|anger|sadness|stress|worry|concern|relief|joy|disgust|frustration)\\s+(?:about|of|over|from|that)\\b",
    
    "\\b(?:i|we|he|she|they)\\s+(?:(?:really|still|just|deeply)\\s+)*(?:hate|love|resent|regret|fear|dread|miss|grieve|mourn)\\b(?:\\s+(?:that|about|over|for))?",
    
    "\\b(?:want to know|need to know|trying to understand|looking for|seeking|asking for|wondering about)\\b",
    
    "\\b(?:i|we|he|she|they)\\s+(?:hope|expect|anticipate|trust|believe|wonder|suspect)\\b(?:\\s+(?:that|whether|if))?",
    
    "\\b(?:since|when|after|following|in light of)\\b",
    
    "\\b(?:grieving|mourning)\\s+(?:(?:over|for)\\s+)?",
    
    "\\b(?:frightens?|scares?|worries|upsets?|angers?|disgusts?|terrifies|frustrates?)\\s+(?:me|us|him|her|them)\\b",
    
    paste0("\\b(?:", affect_terms, ")\\s+(?:like|after|due to)\\b")
  ),
  
  Direction = c(
    "right", "right", "left", "right", "right", "right",
    "right", "right", "right", "left", "right"
  ),
  
  Priority = c(40, 43, 42, 35, 35, 24, 25, 15, 45, 42, 35),
  stringsAsFactors = FALSE
)

event_terms <- paste0(
  "\\b(?:covid|pandemic|virus|infection|infected|positive|",
  "symptoms?|vaccin\\w*|lockdowns?|restrictions?|mask\\w*|",
  "death|died|lost|loss|family|friends?|isolation|",
  "health|hospital|work|workplace|job|school|risk|",
  "side effects|protocols?|quarantine|loneliness|",
  "testing|unemployment|financial|mental health)\\b"
)

event_predicates <- paste0(
  "\\b(?:is|are|was|were|has|have|had|will|",
  "cannot|could|lost|died|tested|infected|",
  "missed|cancelled|received|caught|refused|",
  "seems?|ease|continue|struggle|refuse|lack|",
  "suffer|remain|prevent|avoid|spread)\\b"
)

trim_reason <- function(text) {
  gsub("^[\\s,;:.!?-]+|[\\s,;:.!?-]+$", "", text, perl = TRUE)
}

initial_cleanup <- c(
  paste0("^(?:(?:my|our|his|her|their|me)\\s+)?",
         "(?:being|feeling)\\s+(?:", affect_terms, ")",
         "\\s+(?:about|over|of|from|at|by|that)\\s+"),
  
  "^(?:the fact that|the thought of|the possibility of|that|about|of)\\s+",
  
  "\\s*[,;]?\\s*\\b(?:but|however|nevertheless|although)\\b.*$"
)

additional_cleanup <- c(
  "^(?:at the very least|unfortunately|fortunately|in addition)[,:]?\\s+",
  ",\\s*(?:who|which|whom)\\b.*$",
  "\\s+(?:even though|even if|whereas)\\b.*$",
  "\\s+(?:so much|very much|a lot)$",
  "\\s+and\\s+(?:it is|it's|that is|that's)\\s+(?:(?:somewhat|very|really|quite)\\s+)?(?:relieving|upsetting|frustrating|scary|reassuring)$"
)

remove_patterns <- function(text, patterns) {
  for (pattern in patterns) {
    text <- sub(pattern, "", text, ignore.case = TRUE, perl = TRUE)
  }
  trim_reason(text)
}

has_pattern <- function(pattern, text) {
  grepl(pattern, text, ignore.case = TRUE, perl = TRUE)
}

clean_reason <- function(text) {
  text <- trim_reason(text)
  text <- remove_patterns(text, initial_cleanup)
  text <- remove_patterns(text, additional_cleanup)
  
  word_count <- length(tokenize_text(text)[[1]])
  
  if (word_count == 0L || word_count > 24L) return("")
  
  if (grepl(
    "^(?:this|that|it|everything|something|the situation|all of this)$",
    text, ignore.case = TRUE
  )) return("")
  
  if (grepl(
    "\\b(?:and|or|but|the|a|to|of|because|with|from|which|who)$",
    text, ignore.case = TRUE, perl = TRUE
  )) return("")
  
  if (word_count == 1L && !has_pattern(event_terms, text)) return("")
  
  text
}

extract_cause <- function(review) {
  sentences <- strsplit(review, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
  
  cues <- character()
  best_reason <- ""
  best_rule <- "Unresolved"
  best_priority <- -Inf
  
  for (sentence in sentences) {
    for (i in seq_len(nrow(cause_rules))) {
      matches <- gregexpr(
        cause_rules$Pattern[i], sentence,
        ignore.case = TRUE, perl = TRUE
      )[[1]]
      
      if (matches[1] == -1L) next
      
      match_lengths <- attr(matches, "match.length")
      
      for (j in seq_along(matches)) {
        start <- matches[j]
        end <- start + match_lengths[j] - 1L
        
        cues <- c(cues, substr(sentence, start, end))
        left_text <- substr(sentence, 1L, start - 1L)
        
        if (cause_rules$Direction[i] == "left") {
          candidate <- left_text
        } else {
          candidate <- substr(sentence, end + 1L, nchar(sentence))
          
          if (!nzchar(trim_reason(left_text))) {
            candidate <- sub(",.*$", "", candidate)
          }
        }
        
        candidate <- clean_reason(candidate)
        if (!nzchar(candidate)) next
        
        has_event <- has_pattern(event_terms, candidate)
        
        if (cause_rules$Type[i] == "Contextual Cause" && !has_event) next
        
        priority <- cause_rules$Priority[i] + 6 * has_event
        
        if (priority > best_priority) {
          best_reason <- candidate
          best_rule <- cause_rules$Type[i]
          best_priority <- priority
        }
      }
    }
  }
  
  if (!nzchar(best_reason)) {
    for (sentence in sentences) {
      candidate <- clean_reason(sentence)
      
      if (nzchar(candidate) &&
          has_pattern(event_terms, candidate) &&
          has_pattern(event_predicates, candidate)) {
        
        best_reason <- candidate
        best_rule <- "Implicit Cause"
        break
      }
    }
  }
  
  c(
    cause_terms = paste(unique(tolower(cues)), collapse = "; "),
    reason = best_reason,
    rule = best_rule
  )
}

cause_results <- as.data.frame(
  do.call(rbind, lapply(preprocessed_dataset$clean_reviews, extract_cause)),
  stringsAsFactors = FALSE
)

reason_present <- nzchar(cause_results$reason)

source_match <- vapply(seq_len(nrow(cause_results)), function(i) {
  !reason_present[i] ||
    grepl(cause_results$reason[i],
          preprocessed_dataset$clean_reviews[i], fixed = TRUE)
}, logical(1))

stopifnot(
  nrow(cause_results) == nrow(raw_dataset),
  all(source_match),
  !anyNA(cause_results)
)

cat("Total reviews:", nrow(raw_dataset), "\n")
cat("Reviews with identified cause terms:",
    sum(nzchar(cause_results$cause_terms)), "\n")
cat("Extracted reasons:", sum(reason_present), "\n")
cat("Unresolved reasons:", sum(!reason_present), "\n")
cat("Extraction coverage:", round(100 * mean(reason_present), 2), "%\n")

print(table(cause_results$rule))

print(head(data.frame(
  reviews = raw_dataset$reviews,
  cause_terms = cause_results$cause_terms,
  reason = cause_results$reason,
  label = raw_dataset$label
), 10))

cat("Cause extraction checks passed.\n")




cat("\nPART 8 - FINAL DATASET PREPARATION\n")

final_dataset <- raw_dataset
final_dataset$reason <- cause_results$reason
final_dataset <- final_dataset[c("post_id", "reviews", "reason", "label")]

stopifnot(
  identical(final_dataset[names(raw_dataset)], raw_dataset),
  !anyNA(final_dataset)
)

output_file <- file.path(project_dir, "CovidET_final_dataset_rebuilt.csv")

write.csv(final_dataset, output_file, row.names = FALSE,
          fileEncoding = "UTF-8", na = "")

saved_dataset <- read.csv(
  output_file, colClasses = "character",
  na.strings = character(0), fileEncoding = "UTF-8"
)

stopifnot(
  identical(names(saved_dataset), names(final_dataset)),
  identical(dim(saved_dataset), dim(final_dataset)),
  all(saved_dataset == final_dataset)
)

cat("Total rows:", nrow(final_dataset), "\n")
cat("Total columns:", ncol(final_dataset), "\n")
cat("Extracted reasons:", sum(nzchar(final_dataset$reason)), "\n")
cat("Unresolved reasons:", sum(!nzchar(final_dataset$reason)), "\n")

print(table(final_dataset$label))
print(head(final_dataset, 5))

cat("Final CSV saved:", output_file, "\n")
cat("CSV validation passed.\n")




cat("\nPART 9.1 - FINAL EMOTION-CAUSE ANALYSIS\n")

resolved <- nzchar(final_dataset$reason)
cause_docs <- final_dataset[resolved, , drop = FALSE]

emotion_counts <- function(labels) {
  as.integer(table(factor(labels, levels = emotion_levels)))
}

cause_coverage_summary <- data.frame(
  Emotion = emotion_levels,
  Total_Reviews = emotion_counts(final_dataset$label),
  Extracted_Reasons = emotion_counts(cause_docs$label)
)

cause_coverage_summary <- within(cause_coverage_summary, {
  Unresolved_Reasons <- Total_Reviews - Extracted_Reasons
  Coverage_Percent <- round(100 * Extracted_Reasons / Total_Reviews, 2)
})

cause_coverage_summary <- cause_coverage_summary[c(
  "Emotion", "Total_Reviews", "Extracted_Reasons",
  "Unresolved_Reasons", "Coverage_Percent"
)]

stop_words <- unique(strsplit(paste(
  "a an the and or but if then that this these those as at by for from in into of on to",
  "i me my mine we us our you your he him his she her it its they them their",
  "am is are was were be been being do does did have has had",
  "can could may might must shall should will would",
  "what which who whom where when why how about over under with",
  "very really just so too also still more most some any all",
  "there here now then other another much many person org",
  "because since due owing"
), "\\s+")[[1]])

reason_tokens <- tokenize_text(cause_docs$reason)

is_content_word <- function(words) {
  !words %in% stop_words & grepl("[\\p{L}]", words, perl = TRUE)
}

cause_unigrams <- lapply(reason_tokens, function(words) {
  words[is_content_word(words)]
})

cause_bigrams <- lapply(reason_tokens, function(words) {
  n <- length(words)
  if (n < 2L) return(character(0))
  
  left <- words[-n]
  right <- words[-1L]
  keep <- is_content_word(left) & is_content_word(right)
  
  if (!any(keep)) return(character(0))
  
  paste(left[keep], right[keep])
})

frequent_terms <- function(documents, emotion, n = 10L) {
  counts <- table(unlist(lapply(documents, unique), use.names = FALSE))
  counts <- head(sort(counts, decreasing = TRUE), n)
  
  data.frame(
    Emotion = rep(emotion, length(counts)),
    Term = names(counts),
    Frequency = as.integer(counts),
    Percent = round(100 * as.numeric(counts) / length(documents), 2)
  )
}

emotion_wise_terms <- function(documents) {
  do.call(rbind, lapply(emotion_levels, function(e) {
    frequent_terms(documents[cause_docs$label == e], e)
  }))
}

top_cause_unigrams <- emotion_wise_terms(cause_unigrams)
top_cause_bigrams <- emotion_wise_terms(cause_bigrams)

overall_cause_unigrams <- frequent_terms(cause_unigrams, "All Emotions", 15L)
overall_cause_bigrams <- frequent_terms(cause_bigrams, "All Emotions", 15L)

format_terms <- function(data, emotion) {
  selected <- head(data[data$Emotion == emotion, ], 5)
  paste(paste0(selected$Term, " (", selected$Frequency, ")"),
        collapse = "; ")
}

cat("\nEMOTION-WISE CAUSE COVERAGE\n")
print(cause_coverage_summary, row.names = FALSE)

cat("\nEMOTION-WISE FREQUENT CAUSE TERMS\n")

for (e in emotion_levels) {
  cat("\nEmotion:", e, "\n")
  cat("Words:", format_terms(top_cause_unigrams, e), "\n")
  cat("Phrases:", format_terms(top_cause_bigrams, e), "\n")
}

cat("\nOVERALL FREQUENT CAUSE WORDS\n")
print(overall_cause_unigrams, row.names = FALSE)

cat("\nOVERALL FREQUENT CAUSE PHRASES\n")
print(overall_cause_bigrams, row.names = FALSE)

stopifnot(
  sum(cause_coverage_summary$Total_Reviews) == nrow(final_dataset),
  sum(cause_coverage_summary$Extracted_Reasons) == sum(resolved),
  sum(cause_coverage_summary$Unresolved_Reasons) == sum(!resolved)
)

cat("Resolved reasons analyzed:", nrow(cause_docs), "\n")
cat("Final cause analysis checks passed.\n")



cat("\nPART 9.2 - INTEGRATED EMOTION-CAUSE OUTPUT\n")

test_raw_index <- which(classification_eligible)[test_index]

predicted_emotions <- as.character(
  model_runs[[highest_f1_key]]$Predictions
)

stopifnot(
  length(test_raw_index) == length(predicted_emotions),
  identical(final_dataset$post_id[test_raw_index], test_data$post_id),
  identical(final_dataset$reviews[test_raw_index], test_data$reviews),
  identical(final_dataset$label[test_raw_index], as.character(test_labels))
)

integrated_results <- data.frame(
  post_id = test_data$post_id,
  reviews = test_data$reviews,
  predicted_emotion = predicted_emotions,
  reason = final_dataset$reason[test_raw_index],
  actual_label = as.character(test_labels),
  stringsAsFactors = FALSE
)

integrated_accuracy <- mean(
  integrated_results$predicted_emotion == integrated_results$actual_label
)

integrated_coverage <- mean(nzchar(integrated_results$reason))

stopifnot(
  nrow(integrated_results) == nrow(test_data),
  !anyNA(integrated_results),
  isTRUE(all.equal(integrated_accuracy, highest_f1$Accuracy))
)

cat("Integrated test samples:", nrow(integrated_results), "\n")
cat("Correct emotion predictions:",
    sum(integrated_results$predicted_emotion ==
          integrated_results$actual_label), "\n")

cat("Emotion classification accuracy:",
    round(100 * integrated_accuracy, 2), "%\n")

cat("Test cause extraction coverage:",
    round(100 * integrated_coverage, 2), "%\n")

cat("\nSAMPLE INTEGRATED EMOTION-CAUSE OUTPUT\n")
print(head(integrated_results, 10), row.names = FALSE)

cat("\nIntegrated emotion-cause output checks passed.\n")



cat("\nPART 10 - VISUALIZATION AND RESULT INTERPRETATION\n")

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2", repos = "https://cloud.r-project.org")
}

library(ggplot2)

figure_dir <- file.path(project_dir, "Project_Figures_Rebuilt")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

plot_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

create_bar_plot <- function(data, x, y, title, x_label, y_label = NULL) {
  ggplot(data, aes(x = {{x}}, y = reorder({{y}}, {{x}}))) +
    geom_col(fill = "steelblue") +
    geom_text(aes(label = {{x}}), hjust = -0.15) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = title, x = x_label, y = y_label) +
    plot_theme
}

emotion_plot <- create_bar_plot(
  cause_coverage_summary, Total_Reviews, Emotion,
  "Emotion Distribution", "Number of Reviews", "Emotion"
)

coverage_plot <- ggplot(
  cause_coverage_summary,
  aes(x = Coverage_Percent, y = reorder(Emotion, Coverage_Percent))
) +
  geom_col(fill = "#009E73") +
  geom_text(aes(label = paste0(Coverage_Percent, "%")), hjust = -0.1) +
  scale_x_continuous(limits = c(0, 110), breaks = seq(0, 100, 20)) +
  labs(title = "Emotion-wise Cause Extraction Coverage",
       x = "Coverage (%)", y = "Emotion") +
  plot_theme

metric_names <- c(
  Accuracy = "Accuracy",
  F1_Score = "Macro F1-Score",
  Recall = "Macro Recall"
)

metric_data <- do.call(rbind, lapply(names(metric_names), function(metric) {
  data.frame(
    Representation = evaluation_results$Representation,
    Algorithm = evaluation_results$Algorithm,
    Metric = unname(metric_names[metric]),
    Score = 100 * evaluation_results[[metric]]
  )
}))

metric_data$Metric <- factor(metric_data$Metric, levels = unname(metric_names))

performance_plot <- ggplot(
  metric_data, aes(x = Representation, y = Score, fill = Algorithm)
) +
  geom_col(position = "dodge") +
  facet_wrap(~Metric, ncol = 1) +
  scale_fill_manual(values = c(
    "Decision Tree" = "#0072B2",
    "Random Forest" = "#E69F00",
    "XGBoost" = "#009E73"
  )) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "Model Performance Comparison",
       x = NULL, y = "Performance (%)") +
  plot_theme

cm_data <- as.data.frame(confusion_matrices[[highest_f1_key]])
names(cm_data) <- c("Actual", "Predicted", "Count")

cm_data$Row_Percent <- 100 * cm_data$Count /
  ave(cm_data$Count, cm_data$Actual, FUN = sum)

cm_data$Actual <- factor(cm_data$Actual, levels = rev(emotion_levels))

confusion_plot <- ggplot(
  cm_data, aes(x = Predicted, y = Actual, fill = Row_Percent)
) +
  geom_tile(color = "white") +
  geom_text(aes(label = Count, color = Row_Percent >= 50)) +
  scale_color_manual(
    values = c("FALSE" = "black", "TRUE" = "white"), guide = "none"
  ) +
  scale_fill_gradient(low = "#F2F6FC", high = "#004A80",
                      limits = c(0, 100)) +
  coord_equal() +
  labs(
    title = "Confusion Matrix",
    subtitle = paste(highest_f1$Representation, highest_f1$Algorithm, sep = " + "),
    x = "Predicted Emotion", y = "Actual Emotion", fill = "Row %"
  ) +
  plot_theme +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

emotion_phrases <- do.call(rbind, lapply(emotion_levels, function(e) {
  head(top_cause_bigrams[top_cause_bigrams$Emotion == e, ], 5)
}))

emotion_phrases <- emotion_phrases[order(
  emotion_phrases$Emotion, emotion_phrases$Frequency
), ]

phrase_keys <- paste(emotion_phrases$Emotion, emotion_phrases$Term, sep = "___")
emotion_phrases$Phrase_Key <- factor(phrase_keys, levels = unique(phrase_keys))

emotion_cause_plot <- ggplot(
  emotion_phrases, aes(x = Percent, y = Phrase_Key)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = Frequency), hjust = -0.1) +
  facet_wrap(~Emotion, scales = "free_y", ncol = 2) +
  scale_y_discrete(labels = function(x) sub("^[^_]+___", "", x)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Frequent Extracted Cause Phrases by Emotion",
       x = "Percentage of Resolved Reasons", y = NULL) +
  plot_theme

overall_cause_plot <- create_bar_plot(
  head(overall_cause_bigrams, 10), Frequency, Term,
  "Overall Frequent Extracted Cause Phrases", "Document Frequency"
)

project_plots <- list(
  Emotion_Distribution = emotion_plot,
  Cause_Extraction_Coverage = coverage_plot,
  Model_Performance_Comparison = performance_plot,
  Confusion_Matrix = confusion_plot,
  Emotion_Wise_Causes = emotion_cause_plot,
  Overall_Cause_Phrases = overall_cause_plot
)

widths <- c(8, 8, 10, 8, 11, 8)
heights <- c(5, 5, 10, 6, 10, 5)

figure_paths <- file.path(figure_dir, paste0(names(project_plots), ".png"))

for (i in seq_along(project_plots)) {
  print(project_plots[[i]])
  
  ggsave(
    filename = figure_paths[i], plot = project_plots[[i]],
    width = widths[i], height = heights[i],
    units = "in", dpi = 300, bg = "white"
  )
}

stopifnot(all(file.exists(figure_paths)),
          all(file.info(figure_paths)$size > 0))

cat("\nFINAL RESULT INTERPRETATION\n")

train_class_counts <- table(train_labels)
majority_label <- names(train_class_counts)[which.max(train_class_counts)]
majority_accuracy <- mean(test_labels == majority_label)

best_class_metrics <- class_metrics[[highest_f1_key]]

cat("Highest performing configuration:",
    highest_f1$Representation, "+", highest_f1$Algorithm, "\n")

cat("Accuracy:", round(100 * highest_f1$Accuracy, 2), "%\n")
cat("Macro F1:", round(100 * highest_f1$F1_Score, 2), "%\n")
cat("Macro Recall:", round(100 * highest_f1$Recall, 2), "%\n")
cat("Macro Precision:", round(100 * highest_f1$Precision, 2), "%\n")
cat("Majority class baseline:", round(100 * majority_accuracy, 2), "%\n")

cat("Highest recall emotion:",
    best_class_metrics$Emotion[which.max(best_class_metrics$Recall)], "\n")

cat("Lowest recall emotion:",
    best_class_metrics$Emotion[which.min(best_class_metrics$Recall)], "\n")

cat("Overall cause extraction coverage:",
    round(100 * mean(resolved), 2), "%\n")

cat("Figures saved:", figure_dir, "\n")
cat("Total figures saved:", length(project_plots), "\n")
cat("All project parts completed successfully.\n")