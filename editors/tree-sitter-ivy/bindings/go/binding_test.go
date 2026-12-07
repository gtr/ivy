package tree_sitter_ivy_test

import (
	"testing"

	tree_sitter "github.com/tree-sitter/go-tree-sitter"
	tree_sitter_ivy "github.com/gtr/ivy/bindings/go"
)

func TestCanLoadGrammar(t *testing.T) {
	language := tree_sitter.NewLanguage(tree_sitter_ivy.Language())
	if language == nil {
		t.Errorf("Error loading ivy grammar")
	}
}
