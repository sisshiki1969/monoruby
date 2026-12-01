require "test_helper"

class CommentTest < ActiveSupport::TestCase
  test "body is required" do
    assert_not posts(:one).comments.build(body: "").valid?
    assert posts(:one).comments.build(body: "hi").valid?
  end
end
