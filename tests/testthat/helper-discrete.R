# iris with every feature discretized into 3 equal-width intervals (integer codes 1..3).
# Measures such as the Gini index only make sense on discrete features: on the original
# continuous iris almost every value is unique and the index tends to 1.
irisDiscrete <- discretizeFeatures(iris, "Species", bins = 3)
