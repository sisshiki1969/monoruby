require "test_helper"

class PostTest < ActiveSupport::TestCase
  test "title is required" do
    assert_not Post.new(body: "no title").valid?
    assert Post.new(title: "a title").valid?
  end

  test "destroying a post destroys its comments" do
    post = posts(:one)
    assert_difference("Comment.count", -post.comments.count) do
      post.destroy
    end
  end
end
