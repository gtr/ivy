import XCTest
import SwiftTreeSitter
import TreeSitterIvy

final class TreeSitterIvyTests: XCTestCase {
    func testCanLoadGrammar() throws {
        let parser = Parser()
        let language = Language(language: tree_sitter_ivy())
        XCTAssertNoThrow(try parser.setLanguage(language),
                         "Error loading ivy grammar")
    }
}
